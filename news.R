# news.R: merge NEWS fragments into the development section of NEWS.md.
#
# Usage:
#   Rscript news.R --fragments <dir> --news <NEWS.md> [--out <file>] [--pkg <name>]
#                  [--guard <guard.sh>] [--no-check]
#
# Fragments are the *.md files in <dir>, read in file-name order (C locale), so name them
# by lane order, for example 10-lane-a.md, 20-lane-b.md. A fragment holds section lines
# ("Bug fixes:" or "## Bug fixes") and bullets ("- text"); a bullet continues on the
# following non-blank lines. Bullets before any section line go to the top of the section.
#
# What it does:
#   1. Checks the wording of every fragment with `guard.sh prose` (banned words, em dashes,
#      tool mentions). Any finding stops the merge (exit 1) unless --no-check.
#   2. Drops a bullet that is already in the development section or in an earlier fragment
#      (compared with whitespace collapsed) and says which.
#   3. Adds the new bullets to the development section ("# <pkg> (development version)",
#      created when missing): existing sections keep their order and bullets, new bullets
#      go to the end of their section, and a new section goes before the first existing
#      section that comes later in the usual order below, or else at the end.
#   4. Writes the whole NEWS.md to --out (default: standard output). It never edits the
#      --news file in place unless --out names the same file.
# With no new bullets the output is identical to the input.

usual_order <- c(
  "Breaking changes", "New features", "New functions, arguments and attributes",
  "Speed and memory", "Changes to defaults and results",
  "Fixes for results that were wrong without any warning", "Fixes for errors and lost output",
  "Bug fixes", "New warnings and messages", "Parallel processing", "Nested modeltime",
  "Documentation", "Internal changes", "Requirements"
)

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default = NULL) {
  i <- match(name, args)
  if (is.na(i)) return(default)
  if (i == length(args)) stop("missing value for ", name)
  args[[i + 1]]
}
frag_dir <- opt("--fragments"); news_file <- opt("--news"); out_file <- opt("--out")
pkg <- opt("--pkg")
tools_dir <- local({
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (length(f)) dirname(normalizePath(f[1])) else "."
})
guard <- opt("--guard", file.path(tools_dir, "guard.sh"))
check <- !("--no-check" %in% args)
if (is.null(frag_dir) || is.null(news_file)) {
  cat("Usage: Rscript news.R --fragments <dir> --news <NEWS.md> [--out <file>] [--pkg <name>] [--guard <guard.sh>] [--no-check]\n")
  quit(status = 2)
}

TOP <- ".top"   # bullets that come before any section line
squash <- function(x) gsub("\\s+", " ", trimws(x))
heading_of <- function(line) {
  if (grepl("^#{2,}\\s+", line)) return(sub("\\s*:?\\s*$", "", sub("^#{2,}\\s+", "", line)))
  if (grepl("^[^-*#[:space:]].*:\\s*$", line)) return(sub(":\\s*$", "", line))
  NULL
}

# Parse lines into an ordered list of sections, each a character vector of bullets
# (a bullet keeps its own line breaks). Returns list(order, bullets, style, stray).
parse_block <- function(lines) {
  order <- TOP; bullets <- list(); bullets[[TOP]] <- character(); cur_sec <- TOP; cur <- NULL; style <- "colon"
  stray <- character()
  flush <- function() {
    if (!is.null(cur)) bullets[[cur_sec]] <<- c(bullets[[cur_sec]], paste(cur, collapse = "\n"))
    cur <<- NULL
  }
  for (line in lines) {
    if (grepl("^\\s*$", line)) { flush(); next }
    if (grepl("^#\\s", line)) { flush(); stray <- c(stray, line); next }
    h <- heading_of(line)
    if (!is.null(h) && (is.null(cur) || !grepl("^\\s", line))) {
      flush()
      if (grepl("^#{2,}", line)) style <- "hash"
      cur_sec <- h
      if (!(h %in% order)) { order <- c(order, h); bullets[[h]] <- character() }
      next
    }
    if (grepl("^[-*]\\s+", line)) { flush(); cur <- sub("^[*]\\s+", "- ", line); next }
    if (!is.null(cur)) { cur <- c(cur, line); next }
    stray <- c(stray, line)
  }
  flush()
  list(order = order, bullets = bullets, style = style, stray = stray)
}

news <- if (file.exists(news_file)) readLines(news_file, warn = FALSE) else character()
h1 <- grep("^# ", news)
dev <- if (length(h1) && grepl("\\(development version\\)", news[h1[1]])) h1[1] else NA
if (is.null(pkg)) {
  desc <- file.path(dirname(news_file), "DESCRIPTION")
  pkg <- if (file.exists(desc)) read.dcf(desc, fields = "Package")[1, 1] else "pkg"
}
if (is.na(dev)) {
  head_line <- sprintf("# %s (development version)", pkg)
  before <- character(); after <- news; existing <- parse_block(character())
} else {
  head_line <- news[dev]
  end <- if (length(h1) > 1) h1[2] - 1 else length(news)
  before <- if (dev > 1) news[seq_len(dev - 1)] else character()
  after <- if (end < length(news)) news[(end + 1):length(news)] else character()
  existing <- parse_block(if (end > dev) news[(dev + 1):end] else character())
}
if (length(existing$stray)) {
  cat("news.R: the development section has lines that are neither sections nor bullets:\n", file = stderr())
  cat(paste0("  ", existing$stray, "\n"), sep = "", file = stderr())
  quit(status = 1)
}

frags <- sort(list.files(frag_dir, pattern = "\\.md$", full.names = TRUE), method = "radix")
if (check && length(frags)) {
  res <- suppressWarnings(system2(guard, c("prose", shQuote(frags)), stdout = TRUE, stderr = TRUE))
  status <- attr(res, "status"); if (is.null(status)) status <- 0
  if (status != 0) {
    cat("news.R: wording problems in the fragments:\n", file = stderr())
    cat(paste0(res, "\n"), sep = "", file = stderr())
    quit(status = 1)
  }
}

seen <- squash(unlist(existing$bullets))
merged <- existing
added <- 0; dropped <- character()
for (f in frags) {
  p <- parse_block(readLines(f, warn = FALSE))
  if (length(p$stray)) {
    cat(sprintf("news.R: %s has lines that are neither sections nor bullets:\n", basename(f)), file = stderr())
    cat(paste0("  ", p$stray, "\n"), sep = "", file = stderr())
    quit(status = 1)
  }
  for (sec in p$order) for (b in p$bullets[[sec]]) {
    key <- squash(b)
    if (key %in% seen) { dropped <- c(dropped, sprintf("%s: %s", basename(f), substr(key, 1, 80))); next }
    seen <- c(seen, key)
    if (!(sec %in% merged$order)) {
      rank <- match(sec, usual_order)
      later <- which(!is.na(match(merged$order, usual_order)) & match(merged$order, usual_order) > rank)
      pos <- if (!is.na(rank) && length(later)) later[1] - 1 else length(merged$order)
      merged$order <- append(merged$order, sec, after = pos)
      merged$bullets[[sec]] <- character()
    }
    merged$bullets[[sec]] <- c(merged$bullets[[sec]], b)
    added <- added + 1
  }
}

render <- function(blk) {
  out <- character()
  for (sec in blk$order) {
    b <- blk$bullets[[sec]]
    if (!length(b)) next
    if (sec != TOP) out <- c(out, if (blk$style == "hash") paste("##", sec) else paste0(sec, ":"), "")
    out <- c(out, unlist(strsplit(b, "\n", fixed = TRUE)), "")
  }
  out
}

if (is.na(dev) && added == 0) {
  result <- news
} else {
  result <- c(before, head_line, "", render(merged), after)
  if (!length(after)) while (length(result) && result[length(result)] == "") result <- result[-length(result)]
}
if (is.null(out_file)) writeLines(result) else writeLines(result, out_file)
cat(sprintf("news.R: %d fragment(s), %d bullet(s) added, %d duplicate(s) dropped\n",
            length(frags), added, length(dropped)), file = stderr())
if (length(dropped)) cat(paste0("  dropped ", dropped, "\n"), sep = "", file = stderr())
