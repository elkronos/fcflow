# pkgdown-index.R: check that every documented topic is in the _pkgdown.yml reference index
# or has @keywords internal, the check that makes a pkgdown build fail.
#
# Usage: Rscript pkgdown-index.R <tree>
#   Reads <tree>/man/*.Rd, <tree>/NAMESPACE and <tree>/_pkgdown.yml. Reports:
#   - topics that are neither listed nor internal (pkgdown stops on these);
#   - index entries that match no topic (pkgdown stops on these too);
#   - exports that no Rd file documents (information; R CMD check reports them).
#   Selectors understood: plain names (topic name or alias), starts_with(), ends_with(),
#   contains(), matches(), has_keyword(), has_concept(), lifecycle(), and "-" exclusions.
#   Exit status 1 when a topic is missing or an entry matches nothing.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1) { cat("Usage: Rscript pkgdown-index.R <tree>\n"); quit(status = 2) }
tree <- args[[1]]
yml_file <- file.path(tree, "_pkgdown.yml")
if (!file.exists(yml_file)) yml_file <- file.path(tree, "pkgdown", "_pkgdown.yml")
if (!file.exists(yml_file)) { cat("pkgdown-index: no _pkgdown.yml in", tree, "\n"); quit(status = 2) }

rd_files <- sort(list.files(file.path(tree, "man"), pattern = "\\.Rd$", full.names = TRUE))
tag_values <- function(rd, tag) {
  out <- character()
  for (x in rd) if (identical(attr(x, "Rd_tag"), tag)) out <- c(out, trimws(paste(unlist(x), collapse = "")))
  out
}
topics <- lapply(rd_files, function(f) {
  rd <- tools::parse_Rd(f, permissive = TRUE)
  list(file = basename(f), name = tag_values(rd, "\\name")[1], aliases = tag_values(rd, "\\alias"),
       keywords = tag_values(rd, "\\keyword"), concepts = tag_values(rd, "\\concept"),
       lifecycle = any(grepl("lifecycle", unlist(rd), fixed = TRUE)))
})
names_all <- vapply(topics, `[[`, "", "name")
internal <- vapply(topics, function(t) "internal" %in% t$keywords, logical(1))
alias_of <- lapply(topics, function(t) unique(c(t$name, t$aliases)))

# Selector helpers: each returns the indices of matching topics (internal ones excluded,
# as pkgdown does unless internal = TRUE).
pick <- function(test, internal_ok = FALSE) {
  which(vapply(seq_along(topics), function(i) any(test(alias_of[[i]])) && (internal_ok || !internal[i]), logical(1)))
}
sel_env <- new.env(parent = baseenv())
sel_env$starts_with <- function(x, internal = FALSE) pick(function(a) startsWith(a, x), internal)
sel_env$ends_with   <- function(x, internal = FALSE) pick(function(a) endsWith(a, x), internal)
sel_env$contains    <- function(x, internal = FALSE) pick(function(a) grepl(x, a, fixed = TRUE), internal)
sel_env$matches     <- function(x, internal = FALSE) pick(function(a) grepl(x, a), internal)
sel_env$has_keyword <- function(x) which(vapply(topics, function(t) any(x %in% t$keywords), logical(1)))
sel_env$has_concept <- function(x, internal = FALSE) which(vapply(seq_along(topics), function(i)
  any(x %in% topics[[i]]$concepts) && (internal || !internal[i]), logical(1)))
sel_env$lifecycle   <- function(x) which(vapply(topics, `[[`, logical(1), "lifecycle"))

resolve <- function(entry) {
  entry <- trimws(entry)
  hits <- which(vapply(alias_of, function(a) entry %in% a, logical(1)))
  if (length(hits)) return(hits)
  if (grepl("^`.*`$", entry)) return(resolve(substr(entry, 2, nchar(entry) - 1)))
  expr <- tryCatch(parse(text = entry)[[1]], error = function(e) NULL)
  if (is.call(expr) && as.character(expr[[1]])[1] %in% ls(sel_env)) {
    return(tryCatch(as.integer(eval(expr, sel_env)), error = function(e) integer()))
  }
  integer()
}

yml <- yaml::read_yaml(yml_file)
listed <- integer(); unmatched <- character()
for (sec in yml$reference) {
  contents <- unlist(sec$contents)
  if (!length(contents)) next
  inc <- integer(); exc <- integer()
  for (entry in contents) {
    entry <- as.character(entry)
    neg <- startsWith(trimws(entry), "-")
    key <- if (neg) sub("^\\s*-\\s*", "", entry) else entry
    if (grepl("::", key, fixed = TRUE)) next   # topics from other packages
    hits <- resolve(key)
    if (!length(hits)) unmatched <- c(unmatched, entry)
    if (neg) exc <- c(exc, hits) else inc <- c(inc, hits)
  }
  listed <- c(listed, setdiff(inc, exc))
}
listed <- unique(listed)
missing <- setdiff(which(!internal), listed)

ns <- readLines(file.path(tree, "NAMESPACE"), warn = FALSE)
exports <- sub("^export\\((.*)\\)$", "\\1", grep("^export\\(", ns, value = TRUE))
exports <- gsub('^"|"$|^`|`$', "", exports)
undocumented <- setdiff(exports, unlist(alias_of))

cat(sprintf("pkgdown-index: %d topics (%d internal), %d listed in %s, %d exports\n",
            length(topics), sum(internal), length(listed), basename(yml_file), length(exports)))
if (length(missing)) {
  cat("pkgdown-index: topics neither in the reference index nor @keywords internal:\n")
  for (i in missing) cat(sprintf("  %s (%s): %s\n", names_all[i], topics[[i]]$file,
                                 paste(setdiff(alias_of[[i]], names_all[i]), collapse = ", ")))
}
if (length(unmatched)) {
  cat("pkgdown-index: index entries that match no topic:\n")
  cat(paste0("  ", unique(unmatched), "\n"), sep = "")
}
if (length(undocumented)) {
  cat("pkgdown-index: exports without an Rd alias (information):", paste(undocumented, collapse = ", "), "\n")
}
bad <- length(missing) > 0 || length(unmatched) > 0
cat(if (bad) "pkgdown-index: FAIL\n" else "pkgdown-index: PASS\n")
quit(status = if (bad) 1 else 0)
