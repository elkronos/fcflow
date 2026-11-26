# Test runner for a package tree (modeltime now, fcflow after the rename).
#
# Usage: LC_ALL=C.UTF-8 [R_LIBS=<worker-lib>] [TEST_WORKDIR=<dir>] \
#          Rscript run-tests.R [options] [filter-regex]
#
# Loads the tree with pkgload::load_all() (no install, no writes to the tree)
# and runs a fresh copy of tests/testthat placed in TEST_WORKDIR, so files the
# tests write (Rplots.pdf and others) land there. The package name comes from
# the tree's DESCRIPTION; the packages to attach come from tests/testthat.R.
# Tests that start parallel workers need R_LIBS=<lib> from make-worker-lib.sh.
#
# Options:
#   --tree=DIR       the package tree (default: TEST_TREE, else the repo line
#                    below, which callers may rewrite with sed)
#   --shard=K/N      run only shard K of N (TEST_SHARD). Files that start
#                    workers go to shard 1; the others, longest first, to the
#                    shard with the least time so far
#   --times=TSV      per-file times used to balance the shards (TEST_TIMES;
#                    default: test-times-main.tsv next to this script, else
#                    file sizes). Columns: file, seconds
#   --times-out=TSV  write this run's per-file times there (TEST_TIMES_OUT)
#   --list           print the selected files with their weights and stop
#   --quick          set FCFLOW_QUICK_TESTS=true for the tests, so that tests
#                    guarded by skip_if_quick() are skipped. Without the flag
#                    the variable is passed on as the caller set it
#   --status         exit with status 1 when a test fails or errors
#
# Output: the testthat summary, then the COUNTS line that gate.sh parses, the
# failing and skipped tests, the time per file and the slowest tests. The
# data frame of results stays in `df` (gate.sh appends code that reads it).

args <- commandArgs(trailingOnly = TRUE)
opt_value <- function(name, env = "") {
    hit <- grep(paste0("^--", name, "="), args, value = TRUE)
    if (length(hit)) return(sub(paste0("^--", name, "="), "", hit[length(hit)]))
    if (nzchar(env) && nzchar(Sys.getenv(env))) return(Sys.getenv(env))
    NULL
}
flag <- function(name) paste0("--", name) %in% args
positional <- args[!startsWith(args, "--")]
filter <- if (length(positional)) positional[[1]] else NULL

repo <- "/home/user/forecast"
tree <- opt_value("tree", "TEST_TREE")
if (!is.null(tree)) repo <- tree
repo <- normalizePath(repo, mustWork = TRUE)
pkg  <- unname(read.dcf(file.path(repo, "DESCRIPTION"), fields = "Package")[1, 1])

script_dir <- local({
    f <- grep("^--file=", commandArgs(FALSE), value = TRUE)
    if (length(f)) dirname(normalizePath(sub("^--file=", "", f[[1]]))) else getwd()
})

# ---- test files, filter and shard ---------------------------------------------

test_src   <- file.path(repo, "tests", "testthat")
test_files <- sort(list.files(test_src, pattern = "^test.*\\.[rR]$"))
test_names <- sub("^test[-_]?", "", sub("\\.[rR]$", "", test_files))
sel <- if (is.null(filter)) rep(TRUE, length(test_files)) else grepl(filter, test_names)
test_files <- test_files[sel]
test_names <- test_names[sel]

shard <- opt_value("shard", "TEST_SHARD")
weights <- NULL
if (!is.null(shard) || flag("list")) {
    times_file <- opt_value("times", "TEST_TIMES")
    if (is.null(times_file) && file.exists(file.path(script_dir, "test-times-main.tsv"))) {
        times_file <- file.path(script_dir, "test-times-main.tsv")
    }
    known <- NULL
    if (!is.null(times_file)) {
        tt <- utils::read.delim(times_file, header = FALSE, colClasses = c("character", "numeric"),
                                col.names = c("file", "seconds"), comment.char = "#")
        known <- stats::setNames(tt$seconds, sub("^test[-_]?", "", sub("\\.[rR]$", "", basename(tt$file))))
    }
    if (!is.null(known)) {
        fill <- if (length(known)) stats::median(known) else 10
        weights <- ifelse(test_names %in% names(known), known[test_names], fill)
        weight_source <- paste("times from", times_file)
    } else {
        weights <- file.size(file.path(test_src, test_files)) / 1000
        weight_source <- "file sizes in kB (no times file)"
    }
    names(weights) <- test_names
}

# Files that start worker processes: allow_par set to TRUE or to an
# expression (test-p2-forecast-core.R uses allow_par = cores > 1), or a
# cluster or plan
par_pattern <- "allow_par *= *(TRUE|[a-z.(])|parallel_start\\(|makeCluster|makePSOCKcluster|registerDo|plan\\(|multisession"
starts_workers <- vapply(test_files, function(f) {
    any(grepl(par_pattern, readLines(file.path(test_src, f), warn = FALSE)))
}, logical(1))

if (!is.null(shard)) {
    if (!grepl("^[0-9]+/[0-9]+$", shard)) stop("--shard must look like K/N, for example 1/2", call. = FALSE)
    kn <- as.integer(strsplit(shard, "/", fixed = TRUE)[[1]])
    if (kn[2] < 1 || kn[1] < 1 || kn[1] > kn[2]) stop("--shard: K must be between 1 and N", call. = FALSE)
    assign_to <- integer(length(test_names))
    load <- numeric(kn[2])
    assign_to[starts_workers] <- 1L
    load[1] <- sum(weights[starts_workers])
    rest <- which(!starts_workers)
    rest <- rest[order(-weights[rest], test_names[rest])]
    for (i in rest) {
        k <- which.min(load)
        assign_to[i] <- k
        load[k] <- load[k] + weights[i]
    }
    cat(sprintf("Shard %d of %d: %d of %d files, weight %.0f of %.0f; per shard: %s (weights: %s)\n",
                kn[1], kn[2], sum(assign_to == kn[1]), length(test_names),
                load[kn[1]], sum(load), paste(sprintf("%.0f", load), collapse = ", "), weight_source))
    keep <- assign_to == kn[1]
    test_files <- test_files[keep]; test_names <- test_names[keep]
    starts_workers <- starts_workers[keep]
}

if (flag("list")) {
    w <- if (is.null(weights)) rep(NA_real_, length(test_names)) else weights[test_names]
    print(data.frame(file = test_files, weight = round(w, 1), starts_workers = unname(starts_workers)),
          row.names = FALSE, right = FALSE)
    quit(status = 0)
}
if (!length(test_files)) {
    cat("No test file selected (filter: ", if (is.null(filter)) "none" else filter,
        ", shard: ", if (is.null(shard)) "none" else shard, ")\n", sep = "")
    df <- data.frame(file = character(), test = character(), failed = integer(), error = logical(),
                     warning = integer(), skipped = logical(), passed = integer(), real = numeric())
    quit(status = if (flag("status")) 1 else 0)
}
# Exact names, so the run takes the selected files and nothing else
run_filter <- paste0("^(", paste(gsub("([][.\\\\|()\\{}^$*+?])", "\\\\\\1", test_names, perl = TRUE),
                                collapse = "|"), ")$")

# ---- environment ----------------------------------------------------------------

if (flag("quick")) Sys.setenv(FCFLOW_QUICK_TESTS = "true")
quick <- tolower(Sys.getenv("FCFLOW_QUICK_TESTS")) %in% c("true", "1", "yes")
uses_quick <- any(vapply(list.files(test_src, pattern = "\\.[rR]$", full.names = TRUE), function(f) {
    any(grepl("FCFLOW_QUICK_TESTS|skip_if_quick", readLines(f, warn = FALSE)))
}, logical(1)))

work <- Sys.getenv("TEST_WORKDIR", file.path(tempdir(), "testrun"))
unlink(work, recursive = TRUE); dir.create(work, recursive = TRUE)
invisible(file.copy(test_src, work, recursive = TRUE))
Sys.setenv(NOT_CRAN = "true")

cat("Tree:    ", repo, " (package ", pkg, ")\n", sep = "")
cat("Files:   ", length(test_files), if (!is.null(filter)) paste0(" matching '", filter, "'"),
    if (!is.null(shard)) paste0(", shard ", shard), "\n", sep = "")
cat("Mode:    ", if (quick) "quick (FCFLOW_QUICK_TESTS=true)" else "full", "\n", sep = "")
if (quick && !uses_quick) {
    cat("Note:    no test file in this tree reads FCFLOW_QUICK_TESTS or calls skip_if_quick(), so quick mode skips nothing\n")
}
cat("R_LIBS:  ", Sys.getenv("R_LIBS"), "\n", sep = "")

# Packages that a file attaches with library() or require(), in order
attached_by <- function(f) {
    found <- character()
    walk <- function(e) {
        if (is.call(e)) {
            fn <- e[[1]]
            if ((identical(fn, as.name("library")) || identical(fn, as.name("require"))) && length(e) >= 2) {
                p <- e[[2]]
                if (is.name(p) || is.character(p)) found <<- c(found, as.character(p))
            }
            rest <- as.list(e)[-1]
            for (i in seq_along(rest)) if (is.call(rest[[i]])) walk(rest[[i]])
        }
    }
    ex <- tryCatch(parse(f, keep.source = FALSE), error = function(e) expression())
    for (e in ex) walk(e)
    found
}

# Attach what tests/testthat.R attaches, in its order, except the package itself
attach_pkgs <- local({
    f <- file.path(repo, "tests", "testthat.R")
    found <- if (file.exists(f)) attached_by(f) else character()
    if (!length(found)) {
        found <- c("testthat", "xgboost", "randomForest", "thief", "smooth", "greybox", "stats",
                   "tidymodels", "parsnip", "workflows", "rsample", "recipes", "tune", "dials",
                   "yardstick", "slider", "timetk")
    }
    unique(setdiff(found, pkg))
})
suppressPackageStartupMessages({
    library(testthat)
    for (p in attach_pkgs) {
        if (requireNamespace(p, quietly = TRUE)) library(p, character.only = TRUE)
        else cat("Not installed, not attached: ", p, "\n", sep = "")
    }
})
pkgload::load_all(repo, quiet = TRUE)

# A subset run (filter or shard) skips test files that, in a full run, attach
# packages for the files after them (test-algo-arima_boost-Arima.R attaches
# lubridate, and later files call month() and wday()). Attach what the
# unselected files before the last selected one attach, as a full run would
# have by then.
all_files <- sort(list.files(test_src, pattern = "^test.*\\.[rR]$"))
if (length(test_files) < length(all_files)) {
    before <- all_files[seq_len(max(match(test_files, all_files)))]
    skipped_before <- setdiff(before, test_files)
    extra <- unique(unlist(lapply(file.path(test_src, skipped_before), attached_by)))
    extra <- setdiff(extra, c(pkg, attach_pkgs, "testthat", (.packages())))
    if (length(extra)) {
        suppressPackageStartupMessages(for (p in extra) {
            if (requireNamespace(p, quietly = TRUE)) library(p, character.only = TRUE)
        })
        cat("Attached for this subset, as earlier test files would in a full run: ",
            paste(extra, collapse = ", "), "\n", sep = "")
    }
}

# ---- run ------------------------------------------------------------------------

t_start <- Sys.time()
res <- testthat::test_dir(file.path(work, "testthat"), filter = run_filter, reporter = "summary",
                          stop_on_failure = FALSE, stop_on_warning = FALSE,
                          package = pkg, load_package = "none")
wall <- as.numeric(difftime(Sys.time(), t_start, units = "secs"))
df <- as.data.frame(res)
cat("\n==== COUNTS (expectations) ====\n")
cat(sprintf("[ FAIL %d | ERROR(tests) %d | WARN %d | SKIP %d | PASS %d ]  tests=%d\n",
            sum(df$failed), sum(df$error), sum(df$warning), sum(df$skipped), sum(df$passed), nrow(df)))
bad <- df[df$failed > 0 | df$error, c("file", "test", "failed", "error")]
cat("\n==== FAILING/ERRORING TESTS ====\n"); print(bad, row.names = FALSE, right = FALSE)
sk <- df[df$skipped, c("file", "test")]
cat("\n==== SKIPPED TESTS ====\n"); print(sk, row.names = FALSE, right = FALSE)

# ---- times ------------------------------------------------------------------------

per_file <- if (nrow(df)) stats::aggregate(list(seconds = df$real), list(file = df$file), sum) else
    data.frame(file = character(), seconds = numeric())
per_file <- per_file[order(-per_file$seconds, per_file$file), , drop = FALSE]
per_file$tests <- as.integer(table(df$file)[per_file$file])
cat(sprintf("\n==== TIME PER FILE (seconds; %d files, %.0f s in tests, %.0f s wall) ====\n",
            nrow(per_file), sum(per_file$seconds), wall))
print(transform(per_file, seconds = round(seconds, 1)), row.names = FALSE, right = FALSE)
options(width = 200)
slow <- utils::head(df[order(-df$real), c("file", "test", "real")], 15)
cat("\n==== SLOWEST TESTS (seconds) ====\n")
print(transform(slow, real = round(real, 1)), row.names = FALSE, right = FALSE)
times_out <- opt_value("times-out", "TEST_TIMES_OUT")
if (!is.null(times_out)) {
    utils::write.table(per_file[c("file", "seconds")], times_out, sep = "\t", quote = FALSE,
                       row.names = FALSE, col.names = FALSE)
    utils::write.table(transform(df[c("file", "test", "real")], real = round(real, 3)),
                       sub("(\\.tsv)?$", "-tests.tsv", times_out),
                       sep = "\t", quote = FALSE, row.names = FALSE)
    cat("\nTimes written to ", times_out, "\n", sep = "")
}
if (flag("status") && (sum(df$failed) > 0 || any(df$error))) quit(status = 1)
