#!/usr/bin/env Rscript
# rename.R: rewrite the modeltime names of a package tree to fcflow names,
# using the map in rename-map.tsv. Safe to run more than once: a second run
# changes nothing.
#
# Usage:
#   Rscript rename.R [options] <package-root>
#
# Options:
#   --map=FILE        map file (default: rename-map.tsv next to this script)
#   --pass=PASS       files | content | rewrite | scan | all | data (default all:
#                     files, then content, then scan; rewrite: files, then content,
#                     no scan; data runs only when asked)
#   --check           print what would change and write nothing
#   --keep-news-dev   also leave the unreleased NEWS.md section alone
#   --no-git          move files with file.rename() instead of git mv
#   --report=FILE     write the change counts per file and token as TSV
#   --scan-out=FILE   write the leftover scan as TSV
#   --scan-all        also scan the files that the content pass does not rewrite
#                     (other text files, such as pkgdown/extra.css; binary files
#                     are skipped)
#   --final           the scan after B step 5: the aliases that step 5 deletes
#                     (status drop-proposal in the map, pull_modeltime_model and
#                     update_modeltime_description) count as missed, so the scan
#                     fails while any is left. The B gate runs the scan with it.
#
# Passes:
#   files    git mv for the "file" rows of the map, plus every man/*.Rd file
#            whose name holds an old token. Moves already done are skipped.
#   content  R files: rewrites the terminal tokens that getParseData() finds
#            (symbols, function calls, argument names, the package before ::
#            and :::, strings, comments) and checks that the file still parses
#            to the same token types. Rd, Rmd, md, yml, DESCRIPTION, NAMESPACE,
#            .Rbuildignore, .gitignore and .Rproj: the same token regex, line
#            by line. Tokens are matched longest first, in one pass.
#   data     B step 6: data/*.rda objects. Character values and attribute
#            names that equal an old token exactly (classes such as
#            mdl_time_tbl and modeltime_bridge, spec$method$libs "modeltime")
#            get the new name. Free text is not touched. Saved with the same
#            compression and format version.
#   scan     lists every remaining old name in the files that the content pass
#            rewrites, wherever they are in the tree (R/, tests/, man/,
#            vignettes/, README.Rmd, README.md, NEWS.md, DESCRIPTION, NAMESPACE,
#            _pkgdown.yml, .github/, inst/, .Rbuildignore, .gitignore, *.Rproj),
#            and in the names of all files, and classifies each as intended
#            (upstream package names, attribution, NEWS history, kept lines,
#            aliases that B step 5 deletes) or missed. Exit status 1 if any is
#            missed. With --final the aliases are missed too.
#            It also lists, as missed, every R string under R/ that holds the
#            new package name before a capitalised word ("fcflow Calibration"):
#            messages and print headers drop the package name (decision 4).
#            Text that keeps old names on purpose goes between a line holding
#            "rename:off" and one holding "rename:on" (in markdown:
#            <!-- rename:off --> and <!-- rename:on -->), or carries a
#            rename:keep marker. B's old-to-new name table in the NEWS.md
#            development section is such text.
#
# A branch started before B: convert-branch.sh (next to this script) runs the
# rewrite on the branch's base and on each of its commits and rebases the result
# onto the renamed main. Running this script on the branch and merging it
# conflicts on every renamed line the branch touched.
#
# Left alone: the keep rows of the map (modeltime.resample, modeltime.ensemble
# and the functions they qualify, upstream URLs), lines that match a keepline
# row, lines between "rename:off" and "rename:on", NEWS.md from the first
# "# modeltime <version>" header to the end, LICENSE, LICENSE.md and data/.


# ---- arguments ----------------------------------------------------------------

script_dir <- local({
  f <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(f)) dirname(normalizePath(sub("^--file=", "", f[[1]]))) else getwd()
})

opt <- list(map = file.path(script_dir, "rename-map.tsv"), pass = "all",
            check = FALSE, keep_news_dev = FALSE, git = TRUE, report = NULL,
            scan_out = NULL, scan_all = FALSE, final = FALSE)
root <- NULL
for (a in commandArgs(trailingOnly = TRUE)) {
  if (startsWith(a, "--map=")) opt$map <- sub("^--map=", "", a)
  else if (startsWith(a, "--pass=")) opt$pass <- sub("^--pass=", "", a)
  else if (a == "--check") opt$check <- TRUE
  else if (a == "--keep-news-dev") opt$keep_news_dev <- TRUE
  else if (a == "--no-git") opt$git <- FALSE
  else if (startsWith(a, "--report=")) opt$report <- sub("^--report=", "", a)
  else if (startsWith(a, "--scan-out=")) opt$scan_out <- sub("^--scan-out=", "", a)
  else if (a == "--scan-all") opt$scan_all <- TRUE
  else if (a == "--final") opt$final <- TRUE
  else if (startsWith(a, "--")) stop("unknown option: ", a, call. = FALSE)
  else if (is.null(root)) root <- a
  else stop("more than one package root given", call. = FALSE)
}
if (is.null(root)) stop("usage: Rscript rename.R [options] <package-root>", call. = FALSE)
if (!opt$pass %in% c("files", "content", "rewrite", "scan", "all", "data")) {
  stop("--pass must be files, content, rewrite, scan, all or data", call. = FALSE)
}
root <- normalizePath(root, mustWork = TRUE)
if (!file.exists(file.path(root, "DESCRIPTION"))) {
  stop("no DESCRIPTION in ", root, call. = FALSE)
}

say <- function(...) cat(..., "\n", sep = "")

# ---- map ----------------------------------------------------------------------

map <- utils::read.delim(opt$map, sep = "\t", quote = "", comment.char = "",
                         colClasses = "character", na.strings = character(),
                         check.names = FALSE)
need <- c("old", "new", "kind", "scope", "status", "note")
if (!all(need %in% names(map))) {
  stop("map needs the columns ", paste(need, collapse = ", "), call. = FALSE)
}
map$scope <- trimws(map$scope)
bad_scope <- setdiff(map$scope, c("word", "prose", "rstring", "collision", "keep",
                                   "keepline", "file", "none"))
if (length(bad_scope)) stop("unknown scope in map: ", paste(bad_scope, collapse = ", "), call. = FALSE)

file_rows <- map[map$scope == "file", c("old", "new", "kind")]

# Paths of moved files are tokens too, so references such as
# "% Please edit documentation in R/modeltime-refit.R" or
# "articles/modeltime-spark.html" follow the move.
path_tokens <- local({
  old <- character(); new <- character()
  add <- function(o, n) { if (!identical(o, n)) { old <<- c(old, o); new <<- c(new, n) } }
  for (i in seq_len(nrow(file_rows))) {
    o <- file_rows$old[i]; n <- file_rows$new[i]
    add(o, n)
    add(basename(o), basename(n))
    if (grepl("^vignettes/.*\\.Rmd$", o)) {
      so <- sub("\\.Rmd$", "", basename(o)); sn <- sub("\\.Rmd$", "", basename(n))
      add(paste0(so, ".html"), paste0(sn, ".html"))
      add(so, sn)
    }
  }
  keep <- !duplicated(old)
  data.frame(old = old[keep], new = new[keep], stringsAsFactors = FALSE)
})

word_map  <- rbind(map[map$scope == "word", c("old", "new")], path_tokens)
prose_map <- map[map$scope == "prose", c("old", "new")]
rstr_map  <- map[map$scope == "rstring", c("old", "new")]
coll_map  <- map[map$scope == "collision", c("old", "new")]
keep_res  <- map$old[map$scope == "keep"]
keepline_res <- map$old[map$scope == "keepline"]
drop_tokens <- map$old[map$status %in% c("drop", "drop-proposal")]

dups <- c(word_map$old, prose_map$old)[duplicated(c(word_map$old, prose_map$old))]
if (length(dups)) stop("duplicate old tokens in map: ", paste(dups, collapse = ", "), call. = FALSE)

# ---- token regex ----------------------------------------------------------------

esc <- function(x) gsub("([][.\\\\|()\\{}^$*+?])", "\\\\\\1", x, perl = TRUE)

# A token starts where no word character precedes it, or after one or two
# underscores that themselves follow a non-word character (markdown emphasis,
# as in "__Modeltime models__"). "." counts as a boundary, so S3 methods such
# as print.mdl_time_tbl and qualified calls such as modeltime::f are covered;
# the keep rows protect modeltime.resample and modeltime.ensemble.
LB <- "(?:(?<![A-Za-z0-9_])|(?<=(?<![A-Za-z0-9_])_)|(?<=(?<![A-Za-z0-9_])__))"
RB <- "(?:(?![A-Za-z0-9_])|(?=__?(?![A-Za-z0-9_])))"

build_re <- function(tokens) {
  tokens <- unique(tokens)
  tokens <- tokens[order(-nchar(tokens), tokens)]
  paste0(LB, "(?:", paste(esc(tokens), collapse = "|"), ")", RB)
}

sym_lookup <- stats::setNames(word_map$new, word_map$old)
txt_lookup <- c(sym_lookup, stats::setNames(prose_map$new, prose_map$old))
sym_re <- build_re(word_map$old)
txt_re <- build_re(c(word_map$old, prose_map$old))
rstr_lookup <- stats::setNames(rstr_map$new, rstr_map$old)
coll_lookup <- stats::setNames(coll_map$new, coll_map$old)
keep_re_all <- if (length(keep_res)) paste0("(?:", paste(keep_res, collapse = ")|(?:"), ")") else NULL
keepline_re <- if (length(keepline_res)) paste0("(?:", paste(keepline_res, collapse = ")|(?:"), ")") else NULL

# A second run must change nothing: no new name may contain an old token.
local({
  news <- c(word_map$new, prose_map$new, rstr_map$new, coll_map$new)
  hit <- news[grepl(txt_re, news, perl = TRUE)]
  if (length(hit)) stop("new names that hold an old token (not idempotent): ",
                        paste(hit, collapse = ", "), call. = FALSE)
  hit <- intersect(c(rstr_map$new, coll_map$new), c(rstr_map$old, coll_map$old))
  if (length(hit)) stop("rstring or collision names that map onto each other: ",
                        paste(hit, collapse = ", "), call. = FALSE)
})

# ---- counters -----------------------------------------------------------------

counts <- new.env(parent = emptyenv())
counts$rows <- list()
note_change <- function(file, where, old, new) {
  if (!length(old)) return(invisible())
  counts$rows[[length(counts$rows) + 1L]] <-
    data.frame(file = file, where = where, old = old, new = new, stringsAsFactors = FALSE)
  invisible()
}

# ---- text rewriting -------------------------------------------------------------

# Replace the keep matches with placeholders, rewrite, then put them back.
# The placeholders hold only control characters and digits, so they act as
# word boundaries and never match a token.
mask <- function(s) {
  saved <- character()
  if (is.null(keep_re_all) || !grepl(keep_re_all, s, perl = TRUE)) return(list(s = s, saved = saved))
  m <- gregexpr(keep_re_all, s, perl = TRUE)
  hits <- regmatches(s, m)[[1]]
  saved <- hits
  regmatches(s, m) <- list(paste0("\001", seq_along(hits), "\002"))
  list(s = s, saved = saved)
}
unmask <- function(s, saved) {
  for (i in rev(seq_along(saved))) {
    s <- sub(paste0("\001", i, "\002"), saved[[i]], s, fixed = TRUE)
  }
  s
}

# Rewrite one string with a token regex; returns the new string and the
# replaced tokens.
rewrite_string <- function(s, re, lookup) {
  if (!grepl(re, s, perl = TRUE)) return(list(s = s, old = character(), new = character()))
  mk <- mask(s)
  m <- gregexpr(re, mk$s, perl = TRUE)
  hits <- regmatches(mk$s, m)[[1]]
  if (!length(hits)) return(list(s = s, old = character(), new = character()))
  repl <- unname(lookup[hits])
  if (anyNA(repl)) stop("internal: no replacement for ", paste(hits[is.na(repl)], collapse = ", "))
  out <- mk$s
  regmatches(out, m) <- list(repl)
  list(s = unmask(out, mk$saved), old = hits, new = repl)
}

# Lines that must stay as they are: keepline rows and rename:off/on blocks.
kept_lines <- function(lines) {
  keep <- rep(FALSE, length(lines))
  if (!is.null(keepline_re)) keep <- keep | grepl(keepline_re, lines, perl = TRUE)
  off <- FALSE
  for (i in seq_along(lines)) {
    if (grepl("rename:off", lines[i], fixed = TRUE)) off <- TRUE
    if (off) keep[i] <- TRUE
    if (grepl("rename:on", lines[i], fixed = TRUE)) off <- FALSE
  }
  keep
}

news_history_start <- function(lines) {
  i <- grep("^#{1,2}\\s*modeltime\\s+v?[0-9]", lines, perl = TRUE)
  if (length(i)) i[[1]] else NA_integer_
}

read_file <- function(path) {
  raw <- readBin(path, "raw", file.size(path))
  txt <- rawToChar(raw)
  Encoding(txt) <- "UTF-8"
  eol <- if (grepl("\r\n", txt, fixed = TRUE)) "\r\n" else "\n"
  ends_nl <- grepl("\n$", txt)
  lines <- strsplit(txt, eol, fixed = TRUE)[[1]]
  if (!length(lines)) lines <- character()
  list(lines = lines, eol = eol, ends_nl = ends_nl)
}

write_file <- function(path, f, lines) {
  txt <- paste(lines, collapse = f$eol)
  if (f$ends_nl) txt <- paste0(txt, f$eol)
  writeBin(charToRaw(enc2utf8(txt)), path)
}

rewrite_text_file <- function(rel, path) {
  f <- read_file(path)
  lines <- f$lines
  keep <- kept_lines(lines)
  if (basename(rel) == "NEWS.md" && dirname(rel) == ".") {
    if (opt$keep_news_dev) return(FALSE)
    h <- news_history_start(lines)
    if (!is.na(h)) keep[h:length(lines)] <- TRUE
  }
  changed <- FALSE
  for (i in which(!keep)) {
    r <- rewrite_string(lines[i], txt_re, txt_lookup)
    if (length(r$old)) {
      note_change(rel, "text", r$old, r$new)
      lines[i] <- r$s
      changed <- TRUE
    }
  }
  # roxygen2 writes NAMESPACE sorted in the C locale; keep that order, so
  # the file equals what roxygen2 would write for the renamed sources.
  if (changed && rel == "NAMESPACE" && length(lines) > 1 &&
      grepl("^# Generated .. roxygen2", lines[1])) {
    lines <- c(lines[1], sort(lines[-1], method = "radix"))
  }
  if (changed && !opt$check) {
    write_file(path, f, lines)
    if (grepl("\\.Rd$", rel)) {
      ok <- tryCatch({ suppressWarnings(tools::parse_Rd(path)); TRUE },
                     error = function(e) conditionMessage(e))
      if (!isTRUE(ok)) stop("Rd file no longer parses after the rewrite: ", rel, ": ", ok, call. = FALSE)
    }
  }
  changed
}

# ---- R files ----------------------------------------------------------------------

sym_types <- c("SYMBOL", "SYMBOL_FUNCTION_CALL", "SYMBOL_SUB", "SYMBOL_FORMALS",
               "SYMBOL_PACKAGE", "SLOT")
txt_types <- c("STR_CONST", "COMMENT")

parse_terminals <- function(lines, rel) {
  ex <- tryCatch(parse(text = lines, keep.source = TRUE, encoding = "UTF-8"),
                 error = function(e) stop("cannot parse ", rel, ": ", conditionMessage(e), call. = FALSE))
  pd <- utils::getParseData(ex, includeText = TRUE)
  if (is.null(pd) || !nrow(pd)) return(NULL)
  pd <- pd[pd$terminal, c("line1", "col1", "line2", "col2", "token", "text")]
  pd[order(pd$line1, pd$col1), ]
}

token_source <- function(lines, r) {
  if (r$line1 == r$line2) return(substring(lines[r$line1], r$col1, r$col2))
  mid <- if (r$line2 - r$line1 > 1) lines[(r$line1 + 1):(r$line2 - 1)] else character()
  paste(c(substring(lines[r$line1], r$col1), mid, substring(lines[r$line2], 1, r$col2)),
        collapse = "\n")
}

token_replace <- function(lines, r, new) {
  first <- substring(lines[r$line1], 1, r$col1 - 1)
  last  <- substring(lines[r$line2], r$col2 + 1)
  parts <- strsplit(paste0(first, new, last), "\n", fixed = TRUE)[[1]]
  if (length(parts) != r$line2 - r$line1 + 1) stop("internal: a replacement changed the line count")
  lines[r$line1:r$line2] <- parts
  lines
}

# New text for one token, or NULL when it does not change.
rewrite_token <- function(r, src, use_collisions) {
  tok <- r$token
  if (tok %in% sym_types) {
    if (use_collisions && tok %in% c("SYMBOL", "SYMBOL_SUB") && src %in% names(coll_lookup)) {
      return(list(s = unname(coll_lookup[src]), old = src, new = unname(coll_lookup[src]), kind = "collision"))
    }
    out <- rewrite_string(src, sym_re, sym_lookup)
  } else if (tok == "STR_CONST") {
    q <- substr(src, 1, 1)
    inner <- if (q %in% c("\"", "'") && nchar(src) >= 2) substr(src, 2, nchar(src) - 1) else NA
    if (!is.na(inner) && inner %in% names(rstr_lookup)) {
      new <- unname(rstr_lookup[inner])
      return(list(s = paste0(q, new, q), old = inner, new = new, kind = "rstring"))
    }
    out <- rewrite_string(src, txt_re, txt_lookup)
  } else if (tok == "COMMENT") {
    out <- rewrite_string(src, txt_re, txt_lookup)
  } else {
    return(NULL)
  }
  if (!length(out$old)) return(NULL)
  out$kind <- tok
  out
}

pkg_uses <- new.env(parent = emptyenv())
pkg_uses$n <- list()

rewrite_r_file <- function(rel, path) {
  f <- read_file(path)
  lines <- f$lines
  pd <- parse_terminals(lines, rel)
  if (is.null(pd)) return(FALSE)
  keep <- kept_lines(lines)
  types_before <- pd$token

  # A symbol after modeltime.resample:: (or another kept package) keeps its name.
  after_kept_pkg <- rep(FALSE, nrow(pd))
  for (i in seq_len(nrow(pd))) {
    if (i >= 3 && pd$token[i - 1] %in% c("NS_GET", "NS_GET_INT") &&
        pd$token[i - 2] == "SYMBOL_PACKAGE" && !is.null(keep_re_all) &&
        grepl(paste0("^(?:", keep_re_all, ")$"), pd$text[i - 2], perl = TRUE)) {
      after_kept_pkg[i] <- TRUE
    }
  }

  # Only tokens that can change are looked at one by one.
  quoted_rstr <- c(paste0("\"", names(rstr_lookup), "\""), paste0("'", names(rstr_lookup), "'"))
  cand <- which(pd$token %in% c(sym_types, txt_types) & !after_kept_pkg &
                  (grepl(txt_re, pd$text, perl = TRUE) | pd$text %in% quoted_rstr |
                     pd$text %in% names(coll_lookup) | grepl("^\\[[0-9]+ chars quoted with", pd$text)))
  plan <- vector("list", nrow(pd))
  for (pass_coll in c(FALSE, TRUE)) {
    plan <- vector("list", nrow(pd))
    for (i in cand) {
      r <- pd[i, ]
      if (any(keep[r$line1:r$line2])) next
      src <- token_source(lines, r)
      if (!identical(src, r$text) && !grepl("^\\[[0-9]+ chars quoted with", r$text)) {
        stop("parse data and source differ in ", rel, " line ", r$line1,
             " (tabs?): ", r$text, " vs ", src, call. = FALSE)
      }
      plan[[i]] <- rewrite_token(r, src, use_collisions = pass_coll)
    }
    if (pass_coll || !length(coll_lookup)) break
    # Collision rows apply only to files that still hold old names.
    if (!any(!vapply(plan, is.null, logical(1)))) break
    clash <- pd$token == "SYMBOL_FUNCTION_CALL" & pd$text %in% names(coll_lookup)
    if (any(clash)) {
      stop(rel, " holds old names and calls ", paste(unique(pd$text[clash]), collapse = ", "),
           ", a collision name: the file is half converted. Convert it by hand.", call. = FALSE)
    }
  }

  idx <- which(!vapply(plan, is.null, logical(1)))
  if (!length(idx)) return(FALSE)
  for (i in rev(idx)) {
    lines <- token_replace(lines, pd[i, ], plan[[i]]$s)
    note_change(rel, plan[[i]]$kind, plan[[i]]$old, plan[[i]]$new)
  }
  n_pkg <- sum(vapply(idx, function(i) pd$token[i] == "SYMBOL_PACKAGE", logical(1)))
  pkg_uses$n[[rel]] <- n_pkg

  # The rewritten file must parse to the same sequence of token types.
  pd2 <- parse_terminals(lines, rel)
  if (!identical(pd2$token, types_before)) {
    stop("the rewrite changed the token structure of ", rel, call. = FALSE)
  }
  if (!opt$check) write_file(path, f, lines)
  TRUE
}

# Identifiers that already use a new name in a file that still holds old
# names: the rename would make them collide.
# Checked only while DESCRIPTION still says modeltime: once the package is
# renamed, the new names exist by design.
collision_report <- function(rel, path) {
  f <- read_file(path)
  pd <- tryCatch(parse_terminals(f$lines, rel), error = function(e) NULL)
  if (is.null(pd)) return(NULL)
  ids <- pd$text[pd$token %in% setdiff(sym_types, "SYMBOL_PACKAGE")]
  news <- setdiff(unique(c(word_map$new)), names(coll_lookup))
  hit <- intersect(ids, news)
  if (length(hit)) data.frame(file = rel, identifier = hit, stringsAsFactors = FALSE) else NULL
}

# ---- file list ------------------------------------------------------------------

list_tree <- function() {
  is_git <- opt$git && nzchar(Sys.which("git")) &&
    identical(suppressWarnings(system2("git", c("-C", shQuote(root), "rev-parse", "--show-toplevel"),
                                        stdout = TRUE, stderr = FALSE)), root)
  files <- if (is_git) {
    system2("git", c("-C", shQuote(root), "ls-files", "-co", "--exclude-standard"), stdout = TRUE)
  } else {
    list.files(root, recursive = TRUE, all.files = TRUE, no.. = TRUE)
  }
  files <- files[file.exists(file.path(root, files))]
  skip <- grepl("^(\\.git/|data/|docs/|renv/|\\.Rproj\\.user/)|\\.Rcheck/|^LICENSE(\\.md)?$", files)
  sort(files[!skip])
}

is_r_file <- function(rel) grepl("\\.[Rr]$", rel)
is_text_file <- function(rel) {
  grepl("\\.(Rd|Rmd|md|yml|yaml|Rproj)$", rel) ||
    basename(rel) %in% c("DESCRIPTION", "NAMESPACE", ".Rbuildignore", ".gitignore")
}

# ---- passes -----------------------------------------------------------------------

move_file <- function(old, new) {
  if (opt$check) { say("  would move ", old, " -> ", new); return(invisible()) }
  dir.create(dirname(file.path(root, new)), recursive = TRUE, showWarnings = FALSE)
  if (opt$git) {
    st <- system2("git", c("-C", shQuote(root), "mv", shQuote(old), shQuote(new)))
    if (st != 0) stop("git mv failed: ", old, " -> ", new, call. = FALSE)
  } else {
    if (!file.rename(file.path(root, old), file.path(root, new))) {
      stop("rename failed: ", old, " -> ", new, call. = FALSE)
    }
  }
  say("  moved ", old, " -> ", new)
}

pass_files <- function() {
  say("== files pass")
  moved <- 0L
  todo <- file_rows
  man <- list.files(file.path(root, "man"), "\\.Rd$")
  for (m in man) {
    stem <- sub("\\.Rd$", "", m)
    r <- rewrite_string(stem, sym_re, sym_lookup)
    if (length(r$old)) todo <- rbind(todo, data.frame(old = file.path("man", m),
                                                       new = file.path("man", paste0(r$s, ".Rd")),
                                                       kind = "help file (derived)"))
  }
  for (i in seq_len(nrow(todo))) {
    o <- todo$old[i]; n <- todo$new[i]
    has_o <- file.exists(file.path(root, o)); has_n <- file.exists(file.path(root, n))
    if (has_o && has_n) stop("both ", o, " and ", n, " exist", call. = FALSE)
    if (!has_o) next
    move_file(o, n)
    moved <- moved + 1L
  }
  if (!opt$check) {
    left <- list_tree()
    left <- left[grepl("modeltime|mdl_time|mdl_forecast|mdl_nested", left)]
    if (length(left)) say("  warning: paths that still hold an old name and have no file row: ",
                          paste(left, collapse = ", "))
  }
  say("  ", moved, if (opt$check) " files to move" else " files moved")
  moved
}

pass_content <- function() {
  say("== content pass")
  files <- list_tree()
  desc <- read.dcf(file.path(root, "DESCRIPTION"), fields = "Package")[1, 1]
  coll <- if (identical(desc, "modeltime")) {
    do.call(rbind, lapply(files[vapply(files, is_r_file, logical(1))], function(rel) {
      collision_report(rel, file.path(root, rel))
    }))
  }
  # modeltime:: and modeltime::: in R/ and tests/, in code, comments and strings.
  ns_count <- function(dir) {
    fs <- files[startsWith(files, dir) & vapply(files, is_r_file, logical(1))]
    sum(vapply(fs, function(rel) {
      x <- read_file(file.path(root, rel))$lines
      sum(lengths(regmatches(x, gregexpr("(?<![A-Za-z0-9_.])modeltime:::?", x, perl = TRUE))))
    }, numeric(1)))
  }
  say("  modeltime:: and modeltime::: before the rewrite (code, comments, strings): R/ ",
      ns_count("R/"), ", tests/ ", ns_count("tests/"))
  if (!is.null(coll) && nrow(coll)) {
    say("  warning: identifiers that already carry a new name (add a collision row): ")
    for (i in seq_len(nrow(coll))) say("    ", coll$file[i], ": ", coll$identifier[i])
  }
  changed <- character()
  for (rel in files) {
    path <- file.path(root, rel)
    ch <- if (is_r_file(rel)) rewrite_r_file(rel, path)
          else if (is_text_file(rel)) rewrite_text_file(rel, path)
          else FALSE
    if (isTRUE(ch)) changed <- c(changed, rel)
  }
  top <- ifelse(grepl("/", changed), sub("/.*", "/", changed), changed)
  say("  files changed: ", length(changed))
  if (length(changed)) {
    tab <- table(top)
    say("  by place: ", paste(sprintf("%s %d", names(tab), as.integer(tab)), collapse = ", "))
  }
  rows <- if (length(counts$rows)) do.call(rbind, counts$rows) else NULL
  if (!is.null(rows)) {
    say("  tokens replaced: ", nrow(rows))
    pk <- unlist(pkg_uses$n)
    if (length(pk)) {
      in_r <- sum(pk[startsWith(names(pk), "R/")])
      in_t <- sum(pk[startsWith(names(pk), "tests/")])
      say("  modeltime:: and modeltime::: rewritten in code (SYMBOL_PACKAGE tokens): R/ ", in_r, ", tests/ ", in_t)
    }
    say("  test files changed: ", sum(grepl("^tests/testthat/test-.*\\.R$", changed)))
    if (!is.null(opt$report)) {
      agg <- stats::aggregate(list(n = rep(1L, nrow(rows))), rows[c("file", "where", "old", "new")], length)
      agg <- agg[order(agg$file, agg$old), ]
      utils::write.table(agg, opt$report, sep = "\t", quote = FALSE, row.names = FALSE)
      say("  report: ", opt$report)
    }
  }
  invisible(changed)
}

scan_pattern <- "(?i:modeltime)|Model Time|(?<![A-Za-z0-9_])model_time(?![A-Za-z0-9_])|mdl_time|mdl_forecast|mdl_nested"

# A file without a NUL byte in its first 8000 bytes counts as text (--scan-all).
is_plain_text <- function(path) {
  n <- min(file.size(path), 8000)
  !is.na(n) && !any(readBin(path, "raw", n) == as.raw(0))
}

pass_scan <- function() {
  say("== leftover scan", if (opt$final) " (--final: the aliases of B step 5 count as missed)")
  files <- list_tree()
  bad_paths <- files[grepl(scan_pattern, files, perl = TRUE)]
  # Every file the content pass rewrites, wherever it is (README, NEWS.md, .github/ and
  # inst/ included); with --scan-all also the other text files.
  scope <- files[vapply(files, function(f) is_r_file(f) || is_text_file(f), logical(1))]
  if (opt$scan_all) {
    other <- setdiff(files, scope)
    other <- other[vapply(other, function(f) is_plain_text(file.path(root, f)), logical(1))]
    scope <- sort(c(scope, other))
  }
  say("  files scanned: ", length(scope), " (", sum(grepl("^(README|NEWS)", scope)), " README and NEWS, ",
      sum(startsWith(scope, ".github/")), " in .github/, ", sum(startsWith(scope, "inst/")), " in inst/)")
  drop_re <- if (length(drop_tokens)) paste0("(?<![A-Za-z0-9_.])(?:", paste(esc(drop_tokens), collapse = "|"),
                                             ")(?![A-Za-z0-9_])") else NULL
  out <- list()
  for (rel in scope) {
    lines <- read_file(file.path(root, rel))$lines
    hits <- grep(scan_pattern, lines, perl = TRUE)
    if (!length(hits)) next
    keepl <- kept_lines(lines)
    hist <- if (basename(rel) == "NEWS.md") news_history_start(lines) else NA_integer_
    for (i in hits) {
      s <- lines[i]
      m <- gregexpr(scan_pattern, s, perl = TRUE)[[1]]
      kspans <- if (!is.null(keep_re_all)) gregexpr(keep_re_all, s, perl = TRUE)[[1]] else -1
      dspans <- if (!is.null(drop_re)) gregexpr(drop_re, s, perl = TRUE)[[1]] else -1
      inside <- function(pos, spans) {
        if (spans[1] == -1) return(FALSE)
        any(pos >= spans & pos < spans + attr(spans, "match.length"))
      }
      for (j in seq_along(m)) {
        pos <- m[j]
        word <- regmatches(s, regexpr("[A-Za-z0-9_.]*$", substr(s, 1, pos - 1), perl = TRUE))
        tail <- regmatches(substr(s, pos, nchar(s)), regexpr("^[A-Za-z0-9_.]*", substr(s, pos, nchar(s)), perl = TRUE))
        ident <- paste0(word, tail)
        cls <- if (!is.na(hist) && i >= hist) {
          c("intended", "NEWS history for 1.3.5 and earlier")
        } else if (inside(pos, kspans)) {
          c("intended", "upstream package name or URL (keep row)")
        } else if (keepl[i]) {
          c("intended", "kept line (attribution or rename:keep marker)")
        } else if (inside(pos, dspans)) {
          if (opt$final) c("missed", "alias that B step 5 should have deleted (--final)")
          else c("intended", "alias that B step 5 deletes (decision 5)")
        } else {
          c("missed", "")
        }
        out[[length(out) + 1L]] <- data.frame(
          file = rel, line = i, match = ident, class = cls[1], reason = cls[2],
          text = substr(trimws(s), 1, 160), stringsAsFactors = FALSE)
      }
    }
  }
  # Messages, abort texts and print headers drop the package name (decision 4), so an
  # R string under R/ that holds the new package name before a capitalised word, such
  # as "All models failed fcflow Calibration", is a rewrite the map missed.
  pkg_new <- map$new[map$kind == "package name"][1]
  msg_re <- paste0("(?<![A-Za-z0-9_.:])", esc(pkg_new), " [A-Z][a-z]+")
  for (rel in scope[startsWith(scope, "R/") & is_r_file(scope)]) {
    lines <- read_file(file.path(root, rel))$lines
    if (!any(grepl(msg_re, lines, perl = TRUE))) next
    pd <- tryCatch(parse_terminals(lines, rel), error = function(e) NULL)
    if (is.null(pd)) next
    keepl <- kept_lines(lines)
    for (k in which(pd$token == "STR_CONST")) {
      src <- token_source(lines, pd[k, ])
      if (!grepl(msg_re, src, perl = TRUE) || any(keepl[pd$line1[k]:pd$line2[k]])) next
      out[[length(out) + 1L]] <- data.frame(
        file = rel, line = pd$line1[k], match = regmatches(src, regexpr(msg_re, src, perl = TRUE)),
        class = "missed", reason = "package name before a capitalised word in an R string under R/ (messages drop the package name)",
        text = substr(trimws(lines[pd$line1[k]]), 1, 160), stringsAsFactors = FALSE)
    }
  }
  for (p in bad_paths) {
    out[[length(out) + 1L]] <- data.frame(file = p, line = 0L, match = basename(p), class = "missed",
                                          reason = "file name", text = p, stringsAsFactors = FALSE)
  }
  res <- if (length(out)) do.call(rbind, out) else
    data.frame(file = character(), line = integer(), match = character(), class = character(),
               reason = character(), text = character())
  if (!is.null(opt$scan_out)) {
    utils::write.table(res, opt$scan_out, sep = "\t", quote = FALSE, row.names = FALSE)
    say("  scan written to ", opt$scan_out)
  }
  if (nrow(res)) {
    tab <- table(paste(res$class, res$reason, sep = ": "))
    for (k in names(tab)) say("  ", tab[[k]], "  ", k)
    miss <- res[res$class == "missed", ]
    if (nrow(miss)) {
      say("  missed:")
      for (i in seq_len(nrow(miss))) say("    ", miss$file[i], ":", miss$line[i], "  ", miss$match[i], "  | ", miss$text[i])
    }
  } else {
    say("  no old names left")
  }
  invisible(sum(res$class == "missed"))
}

pass_data <- function() {
  say("== data pass")
  exact <- sym_lookup[!grepl("/", names(sym_lookup))]
  rdas <- list.files(file.path(root, "data"), "\\.(rda|RData|rdata)$", full.names = TRUE)
  for (p in rdas) {
    info <- tools::checkRdaFiles(p)
    e <- new.env(parent = emptyenv())
    nms <- load(p, envir = e)
    n <- 0L
    fix_chr <- function(x) {
      hit <- !is.na(x) & x %in% names(exact)
      if (any(hit)) {
        n <<- n + sum(hit)
        a <- attributes(x)
        x[hit] <- unname(exact[x[hit]])
        attributes(x) <- a
      }
      x
    }
    walk <- function(x, depth = 0L) {
      if (depth > 200L || is.environment(x) || is.function(x) || is.language(x) || is.null(x)) return(x)
      if (is.character(x)) x <- fix_chr(x)
      if (is.list(x)) {
        for (i in seq_along(x)) {
          v <- x[[i]]
          if (!is.null(v)) x[[i]] <- walk(v, depth + 1L)
        }
      }
      a <- attributes(x)
      if (length(a)) {
        an <- names(a)
        for (k in setdiff(an, c("names", "row.names", "dim", "dimnames"))) a[[k]] <- walk(a[[k]], depth + 1L)
        if (!is.null(a$names)) a$names <- fix_chr(a$names)
        ren <- an %in% names(exact)
        if (any(ren)) { n <<- n + sum(ren); names(a)[ren] <- unname(exact[an[ren]]) }
        attributes(x) <- a
      }
      x
    }
    for (nm in nms) assign(nm, walk(get(nm, envir = e)), envir = e)
    rel <- sub(paste0("^", root, "/"), "", p)
    if (n == 0L) { say("  ", rel, ": nothing to rename"); next }
    say("  ", rel, ": ", n, " values renamed", if (opt$check) " (not saved)" else "")
    if (!opt$check) {
      save(list = nms, envir = e, file = p, compress = info$compress,
           version = if (isTRUE(info$version >= 3)) 3 else 2)
    }
  }
}

# ---- main -------------------------------------------------------------------------

say("rename.R on ", root, if (opt$check) " (check only)" else "")
say("map: ", opt$map, " (", nrow(word_map), " word tokens with ", nrow(path_tokens), " path tokens, ",
    nrow(prose_map), " prose tokens, ", nrow(rstr_map), " exact strings, ",
    nrow(coll_map), " collision names)")
missed <- 0L
if (opt$pass %in% c("files", "rewrite", "all")) invisible(pass_files())
if (opt$pass %in% c("content", "rewrite", "all")) pass_content()
if (opt$pass == "data") pass_data()
if (opt$pass %in% c("scan", "all") && !opt$check) missed <- pass_scan()
if (missed > 0) quit(status = 1)
