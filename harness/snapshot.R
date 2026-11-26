#!/usr/bin/env Rscript
# Results-equivalence snapshots for a package tree (modeltime, or fcflow after
# the rename).
#
#   Rscript snapshot.R [--rename=FILE] [--map=FILE] <tree> <outdir> [scenario-regex]
#
# Runs every scenario of scenarios.R and matrices.R whose name matches the
# regex (default: all), each in its own R process, with <tree> loaded by
# pkgload::load_all(). The package name is read from <tree>/DESCRIPTION. Each
# scenario writes <outdir>/<scenario>.rds; scenarios that measure fitted
# objects also write <outdir>/sizes-<scenario>.rds. Per-scenario logs go to
# <outdir>/_logs/, run times and versions to <outdir>/_run-info.rds/.txt.
#
# The scenario files call the package's functions by name and say which
# package they are written for (SCENARIO_PACKAGE in scenarios.R). When the
# tree is another package (fcflow while the scenarios are still written for
# modeltime), the scenario files are converted with the rename script first:
# rename.R --pass=content on a copy in <outdir>/_scenarios/ (log in
# _logs/_scenarios-rename.log). --rename and --map (or HARNESS_RENAME and
# HARNESS_MAP) name the script and map; the defaults are rename.R and
# rename-map.tsv in the folder above this one.
#
# Parallel scenarios start workers that load the INSTALLED package, so R_LIBS
# must hold a library built from the same tree (make-worker-lib.sh). A
# parallel scenario checks this and fails with an error result when the
# installed package differs from <tree>.
#
# Exit status: 0 when every selected scenario ran to the end (steps inside a
# scenario may record errors, that is part of the snapshot), 1 otherwise,
# 2 for usage errors.
#
# Internal modes (used by the driver itself):
#   Rscript snapshot.R --run-one <tree> <outdir> <scenario> <scenario-dir>
#   Rscript snapshot.R --hash-installed <out.rds> <package>

harness_file <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
harness_dir  <- dirname(harness_file)
args         <- commandArgs(trailingOnly = TRUE)

# Scenario files, sourced in this order into one environment
SCENARIO_FILES <- c("scenarios.R", "matrices.R")

# ---------------------------------------------------------------------------
# Helpers shared by the driver and the scenario processes
# ---------------------------------------------------------------------------

package_of <- function(tree) {
    p <- tryCatch(unname(read.dcf(file.path(tree, "DESCRIPTION"), fields = "Package")[1, 1]),
                  error = function(e) NA_character_)
    if (is.na(p) || !nzchar(p)) stop("No Package field in ", file.path(tree, "DESCRIPTION"), call. = FALSE)
    p
}

# The package a scenario file is written for: the string in its
# SCENARIO_PACKAGE <- "..." line.
scenario_package <- function(file) {
    l <- grep("^SCENARIO_PACKAGE[[:space:]]*<-", readLines(file, warn = FALSE), value = TRUE)
    if (length(l) != 1) stop("No single SCENARIO_PACKAGE line in ", file, call. = FALSE)
    sub("^SCENARIO_PACKAGE[[:space:]]*<-[[:space:]]*[\"']([^\"']+)[\"'].*$", "\\1", l)
}

# Deparsed text of every function in a namespace: used to check that the
# worker library holds the same code as the tree. deparse() without
# "useSource" ignores srcrefs, which load_all() keeps and R CMD INSTALL drops.
ns_function_text <- function(ns) {
    nms <- sort(ls(ns, all.names = TRUE))
    nms <- nms[!startsWith(nms, ".__")]
    nms <- nms[vapply(nms, function(n) is.function(get(n, envir = ns)), logical(1))]
    vapply(nms, function(n) {
        paste(deparse(get(n, envir = ns),
                      control = c("keepNA", "keepInteger", "niceNames", "showAttributes")),
              collapse = "\n")
    }, character(1))
}

# Condition as text: classes and message. Colours are off in the scenario
# processes; strip them anyway, and blank out elapsed times and the paths of
# the tree and the output folder (they differ between a baseline and a branch).
cond_text <- function(cnd) {
    paste0("<", paste(class(cnd), collapse = "/"), "> ", clean_text(conditionMessage(cnd)))
}

clean_text <- function(x) {
    if (!length(x)) return(character())
    x <- gsub("\033\\[[0-9;]*m", "", x)
    # "1.234 secs", "0.5 seconds", "2 mins": elapsed times differ between runs
    x <- gsub("[0-9]+(\\.[0-9]+)?(e-?[0-9]+)? ?(secs|seconds|sec|mins|minutes|hours|hrs|ms)\\b",
              "<time>", x)
    for (p in c("tree", "outdir")) {
        v <- .H$paths[[p]]
        if (!is.null(v) && nzchar(v)) x <- gsub(v, paste0("<", p, ">"), x, fixed = TRUE)
    }
    x
}

# Make a saved value comparable across processes and trees:
# - a data frame column named `.model` (fitted or unfitted model objects) becomes
#   a character column with each model's classes;
# - environments, functions (deparsed), external pointers become text;
# - the "time_elapsed" attribute (wall-clock time) becomes "<time_elapsed>".
# Everything else, including classes and attributes, is kept. The object is
# only rebuilt where something was replaced.
normalize <- function(x, path = "value") {
    if (is.null(x)) return(x)
    if (is.environment(x)) {
        .H$normalized <- c(.H$normalized, path)
        return("<environment>")
    }
    if (is.function(x)) {
        .H$normalized <- c(.H$normalized, path)
        return(paste(c("<function>", deparse(x, control = c("keepNA", "keepInteger", "niceNames", "showAttributes"))),
                     collapse = "\n"))
    }
    ty <- typeof(x)
    if (ty %in% c("externalptr", "weakref", "bytecode", "promise")) {
        .H$normalized <- c(.H$normalized, path)
        return(paste0("<", ty, ">"))
    }
    if (isS4(x)) return(x)

    y       <- x
    changed <- FALSE
    cls     <- oldClass(x)

    if (ty == "list") {
        is_df <- is.data.frame(x)
        nms   <- names(x)
        for (i in seq_along(x)) {
            el <- .subset2(x, i)
            nm <- if (!is.null(nms) && nzchar(nms[i])) nms[i] else as.character(i)
            if (is_df && identical(nm, ".model") && is.list(el)) {
                new <- vapply(el, function(m) paste0("<model: ", paste(class(m), collapse = "/"), ">"), character(1))
            } else {
                new <- normalize(el, paste0(path, "$", nm))
            }
            if (!identical(el, new)) {
                if (!changed) {
                    oldClass(y) <- NULL
                    changed <- TRUE
                }
                y[i] <- list(new)
            }
        }
    }

    at <- attributes(x)
    for (nm in setdiff(names(at), c("names", "row.names", "class", "dim", "dimnames", "levels", "tzone", "units"))) {
        v   <- at[[nm]]
        new <- if (identical(nm, "time_elapsed") && !is.null(v)) "<time_elapsed>" else normalize(v, paste0(path, "@", nm))
        if (!identical(v, new)) {
            if (!changed) {
                oldClass(y) <- NULL
                changed <- TRUE
            }
            attr(y, nm) <- new
        }
    }

    if (changed) oldClass(y) <- cls
    y
}

# ---------------------------------------------------------------------------
# Recording, used by the scenarios
# ---------------------------------------------------------------------------

.H <- new.env()
.H$steps      <- list()
.H$sizes      <- NULL
.H$normalized <- character()
.H$paths      <- list()

# Evaluate `expr`, capture its warnings, messages and error, and record
# keep(value) under `name`. keep = NULL records only the conditions (used for
# model fits). Returns the value (NULL after an error) for later steps.
rec <- function(name, expr, keep = identity) {
    if (name %in% names(.H$steps)) stop("Duplicate step name: ", name)
    warns <- character()
    msgs  <- character()
    err   <- NULL
    value <- withCallingHandlers(
        tryCatch(expr, error = function(e) {
            err <<- cond_text(e)
            NULL
        }),
        warning = function(w) {
            warns <<- c(warns, cond_text(w))
            tryInvokeRestart("muffleWarning")
        },
        message = function(m) {
            msgs <<- c(msgs, cond_text(m))
            tryInvokeRestart("muffleMessage")
        }
    )
    .H$normalized <- character()
    saved <- NULL
    if (is.null(err) && !is.null(keep)) {
        saved <- tryCatch(normalize(keep(value)),
                          error = function(e) paste0("<keep() failed: ", conditionMessage(e), ">"))
    }
    .H$steps[[name]] <- list(
        value      = saved,
        warnings   = warns,
        messages   = msgs,
        error      = err,
        normalized = .H$normalized
    )
    invisible(value)
}

# Size of an object, written to sizes-<scenario>.rds (reported, not compared)
rec_size <- function(name, object) {
    row <- data.frame(
        object          = name,
        object_size     = tryCatch(as.numeric(utils::object.size(object)), error = function(e) NA_real_),
        serialized_size = tryCatch(length(serialize(object, NULL)), error = function(e) NA_real_),
        stringsAsFactors = FALSE
    )
    .H$sizes <- rbind(.H$sizes, row)
    invisible(object)
}

# Fail a parallel scenario when the installed package (what the workers
# load) is not the code of the tree.
check_worker_lib <- function(tree) {
    pkg <- .H$pkg
    out <- file.path(.H$tmpdir, "installed-hash.rds")
    status <- system2(file.path(R.home("bin"), "Rscript"),
                      c(shQuote(harness_file), "--hash-installed", shQuote(out), pkg),
                      stdout = FALSE, stderr = FALSE)
    if (!identical(status, 0L) || !file.exists(out)) {
        stop("Parallel scenario: ", pkg, " is not installed in R_LIBS (", Sys.getenv("R_LIBS"),
             "), so the workers cannot load it. Run make-worker-lib.sh <tree> <lib> and set R_LIBS=<lib>.")
    }
    installed <- readRDS(out)
    loaded    <- ns_function_text(asNamespace(pkg))
    only_inst <- setdiff(names(installed), names(loaded))
    only_tree <- setdiff(names(loaded), names(installed))
    common    <- intersect(names(installed), names(loaded))
    changed   <- common[installed[common] != loaded[common]]
    bad       <- c(only_inst, only_tree, changed)
    if (length(bad)) {
        stop("Parallel scenario: the ", pkg, " installed in R_LIBS (", Sys.getenv("R_LIBS"),
             ") is not the code of ", tree, ": ", length(bad), " functions differ (",
             paste(utils::head(bad, 5), collapse = ", "), "). Rebuild it with make-worker-lib.sh.")
    }
    invisible(TRUE)
}

# ---------------------------------------------------------------------------
# Modes
# ---------------------------------------------------------------------------

run_hash_installed <- function(out, pkg) {
    suppressPackageStartupMessages(loadNamespace(pkg))
    saveRDS(ns_function_text(asNamespace(pkg)), out)
}

run_one <- function(tree, outdir, scenario, scen_dir) {
    options(
        width = 80, cli.width = 80, cli.unicode = FALSE, cli.num_colors = 1,
        cli.dynamic = FALSE, crayon.enabled = FALSE,
        # Progress bars appear after a delay and show an ETA, so what they
        # print depends on timing. Never show them.
        cli.progress_show_after = 1e9,
        # Show throttled ("once per session") warnings and messages every time,
        # so a step's conditions do not depend on what ran before it
        rlib_warning_verbosity = "verbose", rlib_message_verbosity = "verbose",
        warn = 1, digits = 7, scipen = 0, OutDec = ".", stringsAsFactors = FALSE,
        future.rng.onMisuse = "ignore"
    )

    .H$pkg    <- package_of(tree)
    .H$paths  <- list(tree = tree, outdir = outdir)
    .H$tmpdir <- file.path(outdir, "_tmp", scenario)
    unlink(.H$tmpdir, recursive = TRUE)
    dir.create(.H$tmpdir, recursive = TRUE, showWarnings = FALSE)

    suppressPackageStartupMessages({
        library(tidymodels)
        library(timetk)
    })
    suppressPackageStartupMessages(pkgload::load_all(tree, quiet = TRUE))

    for (f in SCENARIO_FILES) source(file.path(scen_dir, f), local = globalenv())
    if (!identical(SCENARIO_PACKAGE, .H$pkg)) {
        stop("The scenarios in ", scen_dir, " are written for ", SCENARIO_PACKAGE, ", the tree is ", .H$pkg)
    }
    sc <- SCENARIOS[[scenario]]
    if (is.null(sc)) stop("Unknown scenario: ", scenario)

    RNGkind("Mersenne-Twister", "Inversion", "Rejection")
    set.seed(20240101)

    scenario_error <- NULL
    other_warnings <- character()
    other_messages <- character()
    withCallingHandlers(
        tryCatch({
            if (isTRUE(sc$parallel)) check_worker_lib(tree)
            sc$fun()
        }, error = function(e) {
            scenario_error <<- cond_text(e)
        }),
        warning = function(w) {
            other_warnings <<- c(other_warnings, cond_text(w))
            tryInvokeRestart("muffleWarning")
        },
        message = function(m) {
            other_messages <<- c(other_messages, cond_text(m))
            tryInvokeRestart("muffleMessage")
        }
    )

    res <- list(
        scenario       = scenario,
        steps          = .H$steps,
        scenario_error = scenario_error,
        other_warnings = other_warnings,
        other_messages = other_messages
    )
    saveRDS(res, file.path(outdir, paste0(scenario, ".rds")), version = 3)
    if (!is.null(.H$sizes)) {
        saveRDS(.H$sizes, file.path(outdir, paste0("sizes-", scenario, ".rds")), version = 3)
    }
    unlink(.H$tmpdir, recursive = TRUE)
    invisible(NULL)
}

git_info <- function(tree) {
    top <- tryCatch(suppressWarnings(system2("git", c("-C", shQuote(tree), "rev-parse", "--show-toplevel"),
                                             stdout = TRUE, stderr = FALSE)), error = function(e) character())
    if (!length(top) || !identical(normalizePath(top[1], mustWork = FALSE), tree)) return("not a git tree")
    head <- tryCatch(suppressWarnings(system2("git", c("-C", shQuote(tree), "rev-parse", "-q", "--verify", "HEAD"),
                                              stdout = TRUE, stderr = FALSE)), error = function(e) character())
    if (!length(head) || !is.null(attr(head, "status"))) head <- "git tree without commits"
    dirty <- suppressWarnings(system2("git", c("--no-optional-locks", "-C", shQuote(tree), "status", "--porcelain", "--", "R", "DESCRIPTION", "NAMESPACE"),
                                      stdout = TRUE, stderr = FALSE))
    paste0(head, if (length(dirty)) " (with uncommitted changes in R/, DESCRIPTION or NAMESPACE)" else "")
}

sha256_of <- function(files) {
    out <- suppressWarnings(system2("sha256sum", shQuote(files), stdout = TRUE, stderr = FALSE))
    stats::setNames(substr(out, 1, 16), basename(files))
}

# Copy the scenario files into <outdir>/_scenarios/pkg/R and convert them to
# the tree's package with the rename script. Returns the folder that holds
# the converted files.
convert_scenarios <- function(from_pkg, to_pkg, outdir, rename, map) {
    if (!file.exists(rename)) stop("Rename script not found: ", rename, " (use --rename=FILE)", call. = FALSE)
    if (!file.exists(map)) stop("Rename map not found: ", map, " (use --map=FILE)", call. = FALSE)
    base <- file.path(outdir, "_scenarios")
    root <- file.path(base, "pkg")
    unlink(base, recursive = TRUE)
    dir.create(file.path(root, "R"), recursive = TRUE)
    writeLines(c(paste0("Package: ", from_pkg), "Version: 0.0.0.9000",
                 "Title: Harness scenarios", "Description: Converted by snapshot.R."),
               file.path(root, "DESCRIPTION"))
    ok <- file.copy(file.path(harness_dir, SCENARIO_FILES), file.path(root, "R"))
    if (!all(ok)) stop("Could not copy the scenario files to ", root, call. = FALSE)
    log <- file.path(outdir, "_logs", "_scenarios-rename.log")
    status <- system2(file.path(R.home("bin"), "Rscript"),
                      c(shQuote(rename), paste0("--map=", shQuote(map)), "--pass=content", "--no-git", shQuote(root)),
                      stdout = log, stderr = log)
    if (!identical(status, 0L)) {
        stop("The rename script failed on the scenario files (status ", status, "); see ", log, call. = FALSE)
    }
    got <- scenario_package(file.path(root, "R", "scenarios.R"))
    if (!identical(got, to_pkg)) {
        stop("The converted scenarios are written for ", got, ", not for ", to_pkg,
             ". The map ", map, " does not rename ", from_pkg, " to ", to_pkg, ".", call. = FALSE)
    }
    file.path(root, "R")
}

run_driver <- function(args) {
    opt_of <- function(name, env) {
        hit <- grep(paste0("^--", name, "="), args, value = TRUE)
        if (length(hit)) return(sub(paste0("^--", name, "="), "", hit[length(hit)]))
        if (nzchar(Sys.getenv(env))) return(Sys.getenv(env))
        NULL
    }
    rename <- opt_of("rename", "HARNESS_RENAME") %||% file.path(dirname(harness_dir), "rename.R")
    map    <- opt_of("map", "HARNESS_MAP") %||% file.path(dirname(harness_dir), "rename-map.tsv")
    bad    <- args[startsWith(args, "--") & !grepl("^--(rename|map)=", args)]
    args   <- args[!startsWith(args, "--")]
    if (length(bad) || length(args) < 2) {
        cat("Usage: Rscript snapshot.R [--rename=FILE] [--map=FILE] <tree> <outdir> [scenario-regex]\n")
        quit(status = 2)
    }
    tree    <- normalizePath(args[[1]], mustWork = TRUE)
    outdir  <- args[[2]]
    pattern <- if (length(args) >= 3) args[[3]] else "."
    pkg     <- package_of(tree)
    dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
    outdir  <- normalizePath(outdir)

    # Never mix trees in one directory (protects the main baseline). Use a
    # new directory, or delete the old one, for another tree.
    info_file <- file.path(outdir, "_run-info.rds")
    previous  <- if (file.exists(info_file)) readRDS(info_file) else NULL
    if (!is.null(previous) && !identical(previous$tree, tree)) {
        cat("Refusing to write: ", outdir, " holds a snapshot of ", previous$tree,
            ". Use another output directory for ", tree, ".\n", sep = "")
        quit(status = 2)
    }

    logdir  <- file.path(outdir, "_logs")
    dir.create(logdir, showWarnings = FALSE)

    # Scenario files: as written, or converted to the tree's package
    src_files <- file.path(harness_dir, SCENARIO_FILES)
    src_pkg   <- scenario_package(src_files[1])
    scen_dir  <- harness_dir
    converted <- FALSE
    if (!identical(src_pkg, pkg)) {
        cat("Scenarios are written for ", src_pkg, " and the tree is ", pkg,
            ": converting them with ", rename, " and ", map, "\n", sep = "")
        scen_dir  <- tryCatch(convert_scenarios(src_pkg, pkg, outdir, rename, map), error = function(e) {
            cat("Error: ", conditionMessage(e), "\n", sep = "")
            quit(status = 2)
        })
        converted <- TRUE
    }

    sc_env <- new.env()
    sc_env$.H <- new.env()
    for (f in SCENARIO_FILES) sys.source(file.path(scen_dir, f), envir = sc_env)
    all_names <- names(sc_env$SCENARIOS)
    selected  <- grep(pattern, all_names, value = TRUE)
    if (!length(selected)) {
        cat("No scenario matches '", pattern, "'. Scenarios: ", paste(all_names, collapse = ", "), "\n", sep = "")
        quit(status = 2)
    }
    is_par <- vapply(sc_env$SCENARIOS[selected], function(s) isTRUE(s$parallel), logical(1))
    if (any(is_par) && !nzchar(Sys.getenv("R_LIBS"))) {
        cat("WARNING: R_LIBS is not set; the parallel scenarios (", paste(selected[is_par], collapse = ", "),
            ") will fail. Build a worker library with make-worker-lib.sh and set R_LIBS.\n", sep = "")
    }

    # Settings inherited by the scenario processes and their workers. Their
    # temporary files go to <outdir>/_tmp, removed at the end.
    tmp <- file.path(outdir, "_tmp")
    dir.create(tmp, showWarnings = FALSE)
    Sys.setenv(LC_ALL = "C.UTF-8", TZ = "UTC", OMP_THREAD_LIMIT = "1", R_TESTS = "", TMPDIR = tmp)

    rscript <- file.path(R.home("bin"), "Rscript")
    cat("Tree:      ", tree, " [", git_info(tree), "], package ", pkg, "\n", sep = "")
    cat("Output:    ", outdir, "\n", sep = "")
    cat("Scenarios: ", if (converted) paste0(scen_dir, " (converted from ", src_pkg, ")") else scen_dir, "\n", sep = "")
    cat("R_LIBS:    ", Sys.getenv("R_LIBS"), "\n\n", sep = "")

    info <- data.frame(scenario = selected, seconds = NA_real_, status = NA_character_,
                       steps = NA_integer_, step_errors = NA_integer_, stringsAsFactors = FALSE)
    t_all <- Sys.time()
    for (i in seq_along(selected)) {
        nm  <- selected[[i]]
        out <- file.path(outdir, paste0(nm, ".rds"))
        unlink(c(out, file.path(outdir, paste0("sizes-", nm, ".rds"))))
        log <- file.path(logdir, paste0(nm, ".log"))
        t0  <- Sys.time()
        status <- system2(rscript, c(shQuote(harness_file), "--run-one", shQuote(tree), shQuote(outdir), nm, shQuote(scen_dir)),
                          stdout = log, stderr = log)
        secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
        if (!file.exists(out)) {
            saveRDS(list(
                scenario       = nm,
                steps          = list(),
                scenario_error = paste0("The scenario process exited with status ", status,
                                        " without saving a result. See _logs/", nm, ".log.")
            ), out, version = 3)
            st <- "CRASHED"
            n_steps <- 0L
            n_err   <- 0L
        } else {
            r       <- readRDS(out)
            st      <- if (is.null(r$scenario_error)) "ok" else "SCENARIO ERROR"
            n_steps <- length(r$steps)
            n_err   <- sum(vapply(r$steps, function(s) !is.null(s$error), logical(1)))
        }
        info$seconds[i]     <- round(secs, 1)
        info$status[i]      <- st
        info$steps[i]       <- n_steps
        info$step_errors[i] <- n_err
        cat(sprintf("%-26s %7.1fs  %-14s %4d steps, %3d recorded step errors\n", nm, secs, st, n_steps, n_err))
        if (st != "ok") {
            r <- readRDS(out)
            cat("    ", gsub("\n", "\n    ", r$scenario_error), "\n", sep = "")
        }
    }
    total <- as.numeric(difftime(Sys.time(), t_all, units = "secs"))
    cat(sprintf("\nTotal: %.1fs\n", total))
    unlink(file.path(outdir, "_tmp"), recursive = TRUE)

    pkgs <- c(pkg, "parsnip", "workflows", "recipes", "hardhat", "tune", "dials", "yardstick",
              "timetk", "vctrs", "dplyr", "tidyr", "tibble", "rlang", "prophet", "forecast", "smooth",
              "greybox", "xgboost", "workflowsets", "future", "doFuture")
    ok_now <- all(info$status == "ok")

    # A partial run keeps the rows of the scenarios it did not run
    if (!is.null(previous)) {
        keep <- previous$scenarios[!previous$scenarios$scenario %in% info$scenario, , drop = FALSE]
        info <- rbind(keep, info)
        info <- info[order(match(info$scenario, all_names)), , drop = FALSE]
    }
    run_info <- list(
        tree      = tree,
        package   = pkg,
        git       = git_info(tree),
        tree_version = tryCatch(unname(read.dcf(file.path(tree, "DESCRIPTION"), "Version")[1, 1]), error = function(e) NA_character_),
        r_libs    = Sys.getenv("R_LIBS"),
        r_version = R.version.string,
        packages  = vapply(pkgs, function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) NA_character_), character(1)),
        scenario_package = src_pkg,
        scenario_files   = sha256_of(src_files),
        scenarios_converted = if (converted) list(rename = rename, map = map,
                                                  files = sha256_of(file.path(scen_dir, SCENARIO_FILES))),
        started   = format(t_all),
        total_seconds = round(total, 1),
        scenarios = info
    )
    saveRDS(run_info, file.path(outdir, "_run-info.rds"), version = 3)
    writeLines(c(
        paste("tree:", tree, "[", run_info$git, "]"),
        paste("package:", pkg, " version:", run_info$tree_version),
        paste("R_LIBS:", run_info$r_libs, " (", pkg, "there:", run_info$packages[[pkg]], ")"),
        paste("R:", run_info$r_version),
        paste("scenario files (written for ", src_pkg, "): ",
              paste(names(run_info$scenario_files), run_info$scenario_files, collapse = ", "), sep = ""),
        if (converted) paste("converted with", rename, "and", map, "into", scen_dir),
        paste("started:", run_info$started, " total seconds:", run_info$total_seconds),
        "",
        utils::capture.output(print(info, row.names = FALSE)),
        "",
        utils::capture.output(print(run_info$packages))
    ), file.path(outdir, "_run-info.txt"))

    quit(status = if (ok_now) 0 else 1)
}

`%||%` <- function(a, b) if (is.null(a)) b else a

if (length(args) >= 1 && identical(args[[1]], "--run-one")) {
    run_one(normalizePath(args[[2]]), normalizePath(args[[3]]), args[[4]], normalizePath(args[[5]]))
} else if (length(args) >= 1 && identical(args[[1]], "--hash-installed")) {
    run_hash_installed(args[[2]], args[[3]])
} else {
    run_driver(args)
}
