#!/usr/bin/env Rscript
# Compare two snapshot directories made by snapshot.R.
#
#   Rscript compare.R <dirA> <dirB> [--map=TSV] [--allow=FILE] [--strict-allow]
#                     [--rewrap | --exact-text] [--common] [--max-diffs=N]
#
# For every <scenario>.rds in either directory it reports whether it is missing
# on one side, identical(), or else the waldo::compare() output of each
# differing step and whether all.equal(tolerance = 1e-12) holds.
# sizes-<scenario>.rds files (object sizes) are reported but never count as a
# difference. Run times from _run-info.rds are shown for information.
#
# --map=TSV rewrites the old names in A (the baseline) before comparing, the
#   way the rename script rewrites the sources: class attributes, attribute
#   names, names (columns, list elements, steps), character values, factor
#   levels and condition text. The TSV is the rename map (columns old, new and
#   scope; rename-map.tsv): "word" rows and the paths of "file" rows are
#   matched as tokens (an old name between non-word characters, longest first),
#   "prose" rows only in text, "rstring" rows only as a whole string; "keep"
#   rows are protected and a text line that matches a "keepline" row is left
#   alone. A map without a scope column is read as word rows.
#   With --map, condition text (warnings, messages, errors) is compared with
#   every run of white space made one space, on both sides: cli wraps
#   condition messages at 80 columns, so names of another length move the
#   line breaks. --exact-text turns this off; --rewrap turns it on without a map.
# --allow=FILE lists expected differences, one per line, tab separated, with a
#   header line "scenario step part reason":
#     scenario  regex for the scenario name (matched in full)
#     step      regex for the step name (matched in full); "-" for the
#               scenario-level parts and for a scenario file missing on one side
#     part      comma list of value, warnings, messages, error, normalized,
#               missing (a step or file on one side only), scenario_error,
#               other_warnings, other_messages; or "*" for all
#     reason    why the difference is expected (required)
#   Lines starting with "#" are comments. A difference that every one of its
#   parts matches is reported as ALLOWED, with its details, and does not count.
#   Entries that match no difference are listed as unused.
# --strict-allow makes an unused entry (one whose scenario was compared) count
#   as a failure: the expected change did not happen.
# --common compares only the scenarios present in both directories (for a run
#   of a few scenarios against a full snapshot); the others are listed as skipped.
#
# Exit status: 0 when every compared result file is identical or its
# differences are allowed (and, with --strict-allow, every entry was used);
# 1 otherwise; 2 for usage errors.

args <- commandArgs(trailingOnly = TRUE)
`%||%` <- function(a, b) if (is.null(a)) b else a
opt_value <- function(name) {
    hit <- grep(paste0("^--", name, "="), args, value = TRUE)
    if (length(hit)) sub(paste0("^--", name, "="), "", hit[length(hit)]) else NULL
}
max_diffs    <- as.numeric(opt_value("max-diffs") %||% 20)
map_file     <- opt_value("map")
allow_file   <- opt_value("allow")
common_only  <- "--common" %in% args
strict_allow <- "--strict-allow" %in% args
rewrap       <- ("--rewrap" %in% args || !is.null(map_file)) && !"--exact-text" %in% args
known <- grepl("^--(max-diffs|map|allow)=", args) | args %in% c("--common", "--strict-allow", "--rewrap", "--exact-text")
bad   <- args[startsWith(args, "--") & !known]
args  <- args[!startsWith(args, "--")]
usage <- "Usage: Rscript compare.R <dirA> <dirB> [--map=TSV] [--allow=FILE] [--strict-allow] [--rewrap | --exact-text] [--common] [--max-diffs=N]\n"
if (length(args) != 2 || length(bad)) {
    if (length(bad)) cat("Unknown option: ", paste(bad, collapse = " "), "\n", sep = "")
    cat(usage)
    quit(status = 2)
}
dir_a <- normalizePath(args[[1]], mustWork = TRUE)
dir_b <- normalizePath(args[[2]], mustWork = TRUE)

suppressPackageStartupMessages({
    # Attach the packages the results were made with, so that print and
    # comparison methods of their classes are available
    for (p in c("tibble", "dplyr", "parsnip", "workflows", "recipes", "hardhat", "rsample", "yardstick", "timetk")) {
        if (requireNamespace(p, quietly = TRUE)) loadNamespace(p)
    }
})

options(width = 120)

# ---------------------------------------------------------------------------
# --map: rewrite old names in A
# ---------------------------------------------------------------------------

mapper <- NULL
if (!is.null(map_file)) {
    map <- utils::read.delim(map_file, sep = "\t", quote = "", comment.char = "",
                             colClasses = "character", na.strings = character(), check.names = FALSE)
    if (!all(c("old", "new") %in% names(map))) {
        cat("The map ", map_file, " needs the columns old and new\n", sep = "")
        quit(status = 2)
    }
    if (!"scope" %in% names(map)) map$scope <- "word"
    map$scope <- trimws(map$scope)

    # As rename.R: the paths of moved files are tokens too
    file_rows <- map[map$scope == "file", c("old", "new")]
    path_old <- character(); path_new <- character()
    add_path <- function(o, n) if (!identical(o, n)) { path_old <<- c(path_old, o); path_new <<- c(path_new, n) }
    for (i in seq_len(nrow(file_rows))) {
        o <- file_rows$old[i]; n <- file_rows$new[i]
        add_path(o, n); add_path(basename(o), basename(n))
        if (grepl("^vignettes/.*\\.Rmd$", o)) {
            so <- sub("\\.Rmd$", "", basename(o)); sn <- sub("\\.Rmd$", "", basename(n))
            add_path(paste0(so, ".html"), paste0(sn, ".html")); add_path(so, sn)
        }
    }
    keep_path <- !duplicated(path_old)
    word  <- rbind(map[map$scope == "word", c("old", "new")],
                   data.frame(old = path_old[keep_path], new = path_new[keep_path], stringsAsFactors = FALSE))
    prose <- map[map$scope == "prose", c("old", "new")]
    rstr  <- map[map$scope == "rstring", c("old", "new")]
    keep_res     <- map$old[map$scope == "keep"]
    keepline_res <- map$old[map$scope == "keepline"]

    esc <- function(x) gsub("([][.\\\\|()\\{}^$*+?])", "\\\\\\1", x, perl = TRUE)
    LB <- "(?:(?<![A-Za-z0-9_])|(?<=(?<![A-Za-z0-9_])_)|(?<=(?<![A-Za-z0-9_])__))"
    RB <- "(?:(?![A-Za-z0-9_])|(?=__?(?![A-Za-z0-9_])))"
    build_re <- function(tokens) {
        tokens <- unique(tokens)
        tokens <- tokens[order(-nchar(tokens), tokens)]
        paste0(LB, "(?:", paste(esc(tokens), collapse = "|"), ")", RB)
    }
    mapper <- new.env()
    mapper$sym_lookup  <- stats::setNames(word$new, word$old)
    mapper$txt_lookup  <- c(mapper$sym_lookup, stats::setNames(prose$new, prose$old))
    mapper$rstr_lookup <- stats::setNames(rstr$new, rstr$old)
    mapper$sym_re  <- if (nrow(word)) build_re(word$old) else NULL
    mapper$txt_re  <- if (nrow(word) + nrow(prose)) build_re(c(word$old, prose$old)) else NULL
    mapper$keep_re <- if (length(keep_res)) paste0("(?:", paste(keep_res, collapse = ")|(?:"), ")") else NULL
    mapper$keepline_re <- if (length(keepline_res)) paste0("(?:", paste(keepline_res, collapse = ")|(?:"), ")") else NULL
    mapper$changed <- 0L
    mapper$examples <- character()
}

# Rewrite the tokens of one line; keep matches are masked first.
map_line <- function(s, re, lookup) {
    if (is.null(re) || is.na(s) || !grepl(re, s, perl = TRUE)) return(s)
    if (!is.null(mapper$keepline_re) && grepl(mapper$keepline_re, s, perl = TRUE)) return(s)
    saved <- character()
    if (!is.null(mapper$keep_re) && grepl(mapper$keep_re, s, perl = TRUE)) {
        m <- gregexpr(mapper$keep_re, s, perl = TRUE)
        saved <- regmatches(s, m)[[1]]
        regmatches(s, m) <- list(paste0("\001", seq_along(saved), "\002"))
    }
    m <- gregexpr(re, s, perl = TRUE)
    hits <- regmatches(s, m)[[1]]
    if (length(hits)) regmatches(s, m) <- list(unname(lookup[hits]))
    for (i in rev(seq_along(saved))) s <- sub(paste0("\001", i, "\002"), saved[[i]], s, fixed = TRUE)
    s
}

# Rewrite a character vector (attributes are handled by the caller).
# kind "sym": identifiers (classes, names); "txt": text and values.
map_chr <- function(x, kind) {
    if (!length(x)) return(x)
    re <- if (kind == "sym") mapper$sym_re else mapper$txt_re
    lookup <- if (kind == "sym") mapper$sym_lookup else mapper$txt_lookup
    out <- x
    if (kind == "txt" && length(mapper$rstr_lookup)) {
        ex <- !is.na(x) & x %in% names(mapper$rstr_lookup)
        out[ex] <- unname(mapper$rstr_lookup[x[ex]])
    } else {
        ex <- rep(FALSE, length(x))
    }
    if (!is.null(re)) {
        cand <- which(!ex & !is.na(x) & grepl(re, x, perl = TRUE))
        for (i in cand) {
            lines <- strsplit(x[i], "\n", fixed = TRUE)[[1]]
            new <- paste(vapply(lines, map_line, character(1), re = re, lookup = lookup, USE.NAMES = FALSE),
                         collapse = "\n")
            if (endsWith(x[i], "\n")) new <- paste0(new, "\n")
            out[i] <- new
        }
    }
    diff <- which(!is.na(x) & out != x)
    if (length(diff)) {
        mapper$changed <- mapper$changed + length(diff)
        if (length(mapper$examples) < 12) {
            ex_txt <- paste0(substr(x[diff], 1, 70), " -> ", substr(out[diff], 1, 70))
            mapper$examples <- unique(c(mapper$examples, utils::head(ex_txt, 12 - length(mapper$examples))))
        }
    }
    out
}

# Rewrite a saved value: character data, list elements, names, classes,
# attribute names and attribute values, recursively.
map_value <- function(x, depth = 0L) {
    if (is.null(x) || depth > 100L || isS4(x) || is.environment(x) || is.function(x) || is.language(x)) return(x)
    a <- attributes(x)
    if (!is.null(a)) attributes(x) <- NULL
    if (is.character(x)) {
        x <- map_chr(x, "txt")
    } else if (is.list(x)) {
        x <- lapply(x, map_value, depth = depth + 1L)
    }
    if (!is.null(a)) {
        for (k in names(a)) {
            a[[k]] <- switch(k,
                names = map_chr(a[[k]], "sym"),
                class = map_chr(a[[k]], "sym"),
                row.names = , dim = , tzone = , units = a[[k]],
                map_value(a[[k]], depth + 1L)
            )
        }
        names(a) <- map_chr(names(a), "sym")
        attributes(x) <- a
    }
    x
}

map_result <- function(r) {
    if (is.null(mapper) || !is.list(r) || !"steps" %in% names(r)) return(r)
    steps <- lapply(r$steps, function(s) {
        for (p in intersect(names(s), c("value", "warnings", "messages", "error", "normalized"))) {
            if (!is.null(s[[p]])) s[[p]] <- map_value(s[[p]])
        }
        s
    })
    names(steps) <- map_chr(names(r$steps), "txt")
    r$steps <- steps
    for (p in c("scenario_error", "other_warnings", "other_messages")) {
        if (!is.null(r[[p]])) r[[p]] <- map_chr(r[[p]], "txt")
    }
    r
}

# Condition text with every run of white space made one space (--rewrap)
squash_conditions <- function(r) {
    if (!rewrap || !is.list(r) || !"steps" %in% names(r)) return(r)
    sq <- function(x) if (is.character(x)) trimws(gsub("[[:space:]]+", " ", x)) else x
    r$steps <- lapply(r$steps, function(s) {
        for (p in intersect(names(s), c("warnings", "messages", "error"))) if (!is.null(s[[p]])) s[[p]] <- sq(s[[p]])
        s
    })
    for (p in c("scenario_error", "other_warnings", "other_messages")) if (!is.null(r[[p]])) r[[p]] <- sq(r[[p]])
    r
}

# ---------------------------------------------------------------------------
# --allow: expected differences
# ---------------------------------------------------------------------------

ALL_PARTS <- c("value", "warnings", "messages", "error", "normalized", "missing",
               "scenario_error", "other_warnings", "other_messages")
allow <- NULL
if (!is.null(allow_file)) {
    lines <- readLines(allow_file, warn = FALSE)
    keep  <- which(nzchar(trimws(lines)) & !startsWith(trimws(lines), "#"))
    if (!length(keep)) {
        allow <- data.frame(line = integer(), scenario = character(), step = character(),
                            part = character(), reason = character(), stringsAsFactors = FALSE)
    } else {
        fields <- strsplit(lines[keep], "\t", fixed = TRUE)
        header <- trimws(fields[[1]])
        if (!identical(header[1:4], c("scenario", "step", "part", "reason"))) {
            cat("The allow file ", allow_file, " must start with the header line: scenario<TAB>step<TAB>part<TAB>reason\n", sep = "")
            quit(status = 2)
        }
        rows <- fields[-1]
        bad_rows <- which(lengths(rows) < 4)
        rows <- lapply(rows, function(f) c(f[1:3], paste(f[-(1:3)], collapse = "\t")))
        allow <- data.frame(
            line     = keep[-1],
            scenario = vapply(rows, `[`, "", 1),
            step     = vapply(rows, `[`, "", 2),
            part     = vapply(rows, `[`, "", 3),
            reason   = trimws(vapply(rows, `[`, "", 4)),
            stringsAsFactors = FALSE
        )
        allow[] <- lapply(allow, function(v) if (is.character(v)) trimws(v) else v)
        parts <- strsplit(allow$part, ",", fixed = TRUE)
        bad_part <- vapply(parts, function(p) !all(trimws(p) %in% c(ALL_PARTS, "*")), logical(1))
        bad_rx <- vapply(seq_len(nrow(allow)), function(i) {
            bad_regex <- function(rx) inherits(try(suppressWarnings(grepl(rx, "", perl = TRUE)), silent = TRUE), "try-error")
            bad_regex(allow$scenario[i]) || (allow$step[i] != "-" && bad_regex(allow$step[i]))
        }, logical(1))
        problems <- c(
            if (length(bad_rows)) paste0("line ", allow$line[bad_rows], ": fewer than 4 fields"),
            if (any(!nzchar(allow$reason) | is.na(allow$reason))) paste0("line ", allow$line[!nzchar(allow$reason) | is.na(allow$reason)], ": no reason"),
            if (any(bad_part)) paste0("line ", allow$line[bad_part], ": unknown part in '", allow$part[bad_part], "'"),
            if (any(bad_rx)) paste0("line ", allow$line[bad_rx], ": invalid regex")
        )
        if (length(problems)) {
            cat("The allow file ", allow_file, " has problems:\n", paste0("  ", problems, collapse = "\n"), "\n", sep = "")
            quit(status = 2)
        }
    }
    allow$used <- rep(FALSE, nrow(allow))
    allow$scenario_seen <- rep(FALSE, nrow(allow))
}

full_match <- function(rx, x) grepl(paste0("^(?:", rx, ")$"), x, perl = TRUE)

# Entries that allow `part` of `step` (NULL step: scenario level) in `scen`
allowed_by <- function(scen, step, part) {
    if (is.null(allow) || !nrow(allow)) return(integer())
    which(vapply(seq_len(nrow(allow)), function(i) {
        e <- allow[i, ]
        if (!full_match(e$scenario, scen)) return(FALSE)
        ok_step <- if (is.null(step)) e$step %in% c("-", ".*", ".+") else e$step != "-" && full_match(e$step, step)
        ps <- trimws(strsplit(e$part, ",", fixed = TRUE)[[1]])
        ok_step && ("*" %in% ps || part %in% ps)
    }, logical(1)))
}
use_allow <- function(idx) if (length(idx)) allow$used[idx] <<- TRUE
mark_seen <- function(scen) {
    if (!is.null(allow) && nrow(allow)) {
        allow$scenario_seen <<- allow$scenario_seen | vapply(allow$scenario, full_match, logical(1), x = scen)
    }
}
reasons_of <- function(idx) paste(unique(sprintf("line %d: %s", allow$line[idx], allow$reason[idx])), collapse = "; ")

# ---------------------------------------------------------------------------
# Comparison
# ---------------------------------------------------------------------------

rds_files <- function(d) list.files(d, pattern = "\\.rds$")
files <- sort(union(rds_files(dir_a), rds_files(dir_b)))
files <- files[!startsWith(files, "_")]
size_files   <- files[startsWith(files, "sizes-")]
result_files <- setdiff(files, size_files)

cat("A: ", dir_a, if (!is.null(mapper)) paste0("  (old names rewritten with ", map_file, ")"), "\nB: ", dir_b, "\n", sep = "")
if (rewrap) cat("Condition text: compared with white space runs made one space (", if (!is.null(map_file)) "--map; --exact-text turns this off" else "--rewrap", ")\n", sep = "")
if (!is.null(allow)) cat("Allowed differences: ", allow_file, " (", nrow(allow), " entries)\n", sep = "")
ia <- file.path(dir_a, "_run-info.rds")
ib <- file.path(dir_b, "_run-info.rds")
info_a <- if (file.exists(ia)) readRDS(ia) else NULL
info_b <- if (file.exists(ib)) readRDS(ib) else NULL
pkg_of <- function(info) if (is.null(info)) NA_character_ else (info$package %||% "modeltime")
cat("Packages: A ", pkg_of(info_a), ", B ", pkg_of(info_b), "\n", sep = "")
if (!is.null(info_a$scenario_files) && !is.null(info_b$scenario_files) &&
    !identical(info_a$scenario_files, info_b$scenario_files)) {
    cat("NOTE: the scenario files differ between A and B (", paste(names(info_a$scenario_files), info_a$scenario_files, collapse = ", "),
        " vs ", paste(names(info_b$scenario_files), info_b$scenario_files, collapse = ", "),
        "); rebuild the baseline when the harness changes\n", sep = "")
}
if (is.null(mapper) && !is.na(pkg_of(info_a)) && !is.na(pkg_of(info_b)) && pkg_of(info_a) != pkg_of(info_b)) {
    cat("NOTE: A and B are different packages and no --map was given\n")
}
cat("\n")

all_eq_text <- function(a, b) {
    ae <- tryCatch(all.equal(a, b, tolerance = 1e-12), error = function(e) paste("all.equal() failed:", conditionMessage(e)))
    if (isTRUE(ae)) "TRUE" else paste(c("FALSE:", utils::head(ae, 10), if (length(ae) > 10) "..."), collapse = "\n      ")
}

waldo_text <- function(a, b) {
    out <- tryCatch(
        waldo::compare(a, b, x_arg = "A", y_arg = "B", max_diffs = max_diffs),
        error = function(e) paste("waldo::compare() failed:", conditionMessage(e))
    )
    txt <- if (length(out)) paste(format(out), collapse = "\n") else
        "waldo::compare() finds no differences (identical() differs in representation, e.g. compact row names, NA vs NaN or attribute storage)"
    gsub("\n", "\n      ", txt)
}

is_result <- function(x) is.list(x) && all(c("steps", "scenario_error") %in% names(x))

n_identical <- 0
n_allowed   <- 0
n_different <- 0
n_missing   <- 0
n_skipped   <- 0
summary_rows <- character()

for (f in result_files) {
    scen <- sub("\\.rds$", "", f)
    in_a <- file.exists(file.path(dir_a, f))
    in_b <- file.exists(file.path(dir_b, f))
    if (!in_a || !in_b) {
        if (common_only) {
            n_skipped <- n_skipped + 1
            line <- sprintf("SKIPPED    %-26s only in %s (--common)", scen, if (in_a) "A" else "B")
            cat(line, "\n")
            summary_rows <- c(summary_rows, line)
            next
        }
        mark_seen(scen)
        idx <- allowed_by(scen, NULL, "missing")
        if (length(idx)) {
            use_allow(idx)
            n_allowed <- n_allowed + 1
            line <- sprintf("ALLOWED    %-26s only in %s [%s]", scen, if (in_a) "A" else "B", reasons_of(idx))
        } else {
            n_missing <- n_missing + 1
            line <- sprintf("MISSING    %-26s only in %s", scen, if (in_a) "A" else "B")
        }
        cat(line, "\n")
        summary_rows <- c(summary_rows, line)
        next
    }
    mark_seen(scen)
    a <- squash_conditions(map_result(readRDS(file.path(dir_a, f))))
    b <- squash_conditions(readRDS(file.path(dir_b, f)))

    if (identical(a, b)) {
        n_identical <- n_identical + 1
        n_steps <- if (is_result(a)) length(a$steps) else NA
        line <- sprintf("IDENTICAL  %-26s (%s steps)", scen, n_steps)
        cat(line, "\n")
        summary_rows <- c(summary_rows, line)
        next
    }

    if (!is_result(a) || !is_result(b)) {
        n_different <- n_different + 1
        cat(sprintf("DIFFERENT  %-26s\n", scen))
        cat("  waldo::compare():\n      ", waldo_text(a, b), "\n", sep = "")
        cat("  all.equal(tolerance = 1e-12): ", all_eq_text(a, b), "\n", sep = "")
        summary_rows <- c(summary_rows, sprintf("DIFFERENT  %-26s", scen))
        next
    }

    out <- character()      # details, printed after the scenario line
    n_bad <- 0; n_ok <- 0
    bad_steps <- character(); ok_steps <- character()
    bad_fields <- character(); ok_fields <- character()
    for (field in c("scenario_error", "other_warnings", "other_messages")) {
        if (!identical(a[[field]], b[[field]])) {
            idx <- allowed_by(scen, NULL, field)
            use_allow(idx)
            tag <- if (length(idx)) paste0("ALLOWED [", reasons_of(idx), "]") else "DIFFERENT"
            if (length(idx)) ok_fields <- c(ok_fields, field) else bad_fields <- c(bad_fields, field)
            out <- c(out, paste0("  ", field, ": ", tag),
                     paste0("      ", waldo_text(a[[field]], b[[field]])))
        }
    }

    steps <- union(names(a$steps), names(b$steps))
    for (s in steps) {
        sa <- a$steps[[s]]
        sb <- b$steps[[s]]
        if (is.null(sa) || is.null(sb)) {
            idx <- allowed_by(scen, s, "missing")
            use_allow(idx)
            if (length(idx)) { n_ok <- n_ok + 1; ok_steps <- c(ok_steps, s) } else { n_bad <- n_bad + 1; bad_steps <- c(bad_steps, s) }
            out <- c(out, sprintf("  step %-40s MISSING in %s%s", s, if (is.null(sa)) "A" else "B",
                                  if (length(idx)) paste0("  ALLOWED [", reasons_of(idx), "]") else ""))
            next
        }
        if (identical(sa, sb)) next
        parts <- c("value", "warnings", "messages", "error", "normalized")
        differing <- parts[!vapply(parts, function(p) identical(sa[[p]], sb[[p]]), logical(1))]
        if (!length(differing)) differing <- "representation"
        idx_by_part <- lapply(differing, function(p) allowed_by(scen, s, p))
        all_ok <- all(lengths(idx_by_part) > 0)
        if (all_ok) {
            use_allow(unlist(idx_by_part))
            n_ok <- n_ok + 1; ok_steps <- c(ok_steps, s)
        } else {
            n_bad <- n_bad + 1; bad_steps <- c(bad_steps, s)
        }
        out <- c(out, sprintf("  step %-40s differs in: %s%s", s, paste(differing, collapse = ", "),
                              if (all_ok) paste0("  ALLOWED [", reasons_of(unlist(idx_by_part)), "]") else ""))
        for (p in setdiff(differing, "representation")) {
            out <- c(out,
                     paste0("    [", p, "] waldo::compare():\n      ", waldo_text(sa[[p]], sb[[p]])),
                     paste0("    [", p, "] all.equal(tolerance = 1e-12): ", all_eq_text(sa[[p]], sb[[p]])))
        }
    }
    if (!identical(names(a$steps), names(b$steps)) && setequal(names(a$steps), names(b$steps))) {
        bad_fields <- c(bad_fields, "step order")
        out <- c(out, "  steps are in a different order")
    }
    fields_txt <- function(f) if (length(f)) paste0("; ", paste(f, collapse = ", "), " differ") else ""
    if (n_bad == 0 && !length(bad_fields)) {
        n_allowed <- n_allowed + 1
        line <- sprintf("ALLOWED    %-26s %d of %d steps differ%s, all allowed: %s", scen, n_ok, length(steps),
                        fields_txt(ok_fields), paste(utils::head(ok_steps, 8), collapse = ", "))
    } else {
        n_different <- n_different + 1
        line <- sprintf("DIFFERENT  %-26s %d of %d steps differ%s%s: %s", scen, n_bad + n_ok, length(steps),
                        if (n_ok) sprintf(" (%d allowed)", n_ok) else "", fields_txt(c(bad_fields, ok_fields)),
                        paste(utils::head(bad_steps, 8), collapse = ", "))
    }
    cat(line, "\n", sep = "")
    cat(out, sep = "\n")
    summary_rows <- c(summary_rows, line)
}

# Sizes: information only
if (length(size_files)) {
    cat("\nObject sizes (bytes; information only, not counted as differences):\n")
    for (f in size_files) {
        pa <- file.path(dir_a, f)
        pb <- file.path(dir_b, f)
        empty <- data.frame(object = character(), object_size = numeric(), serialized_size = numeric())
        sa <- if (file.exists(pa)) readRDS(pa) else empty
        sb <- if (file.exists(pb)) readRDS(pb) else empty
        cat("  ", sub("\\.rds$", "", f), if (!file.exists(pa)) " (missing in A)" else "",
            if (!file.exists(pb)) " (missing in B)" else "", "\n", sep = "")
        objs <- unique(c(sa$object, sb$object))
        tab <- data.frame(
            object       = objs,
            A_object     = sa$object_size[match(objs, sa$object)],
            B_object     = sb$object_size[match(objs, sb$object)],
            A_serialized = sa$serialized_size[match(objs, sa$object)],
            B_serialized = sb$serialized_size[match(objs, sb$object)]
        )
        tab$B_over_A_serialized <- round(tab$B_serialized / tab$A_serialized, 3)
        print(tab, row.names = FALSE)
    }
}

# Run times: information only
if (!is.null(info_a) && !is.null(info_b)) {
    ra <- info_a$scenarios
    rb <- info_b$scenarios
    sc <- union(ra$scenario, rb$scenario)
    cat("\nRun time per scenario process in seconds (information only; includes about 5 s of start-up):\n")
    print(data.frame(
        scenario = sc,
        A = ra$seconds[match(sc, ra$scenario)],
        B = rb$seconds[match(sc, rb$scenario)]
    ), row.names = FALSE)
}

if (!is.null(mapper)) {
    cat("\nMap: ", mapper$changed, " strings in A rewritten", if (mapper$changed) ", for example:" else "", "\n", sep = "")
    if (length(mapper$examples)) cat(paste0("  ", gsub("\n", " ", mapper$examples)), sep = "\n")
}

unused <- integer()
if (!is.null(allow) && nrow(allow)) {
    unused <- which(!allow$used & allow$scenario_seen)
    if (length(unused)) {
        cat("\nUnused allow entries (their scenario was compared, but no difference matched):\n")
        cat(sprintf("  line %d: %s | %s | %s | %s", allow$line[unused], allow$scenario[unused], allow$step[unused],
                    allow$part[unused], allow$reason[unused]), sep = "\n")
    }
}

cat("\nSummary:\n")
cat(paste0("  ", summary_rows), sep = "\n")
cat(sprintf("\n%d identical, %d allowed, %d different, %d missing on one side, %d skipped (of %d result files)%s\n",
            n_identical, n_allowed, n_different, n_missing, n_skipped, length(result_files),
            if (length(unused)) sprintf("; %d unused allow entries%s", length(unused), if (strict_allow) " (--strict-allow: counts as a failure)" else "") else ""))

quit(status = if (n_different == 0 && n_missing == 0 && !(strict_allow && length(unused))) 0 else 1)
