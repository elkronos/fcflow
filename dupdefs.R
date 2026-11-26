# dupdefs.R: list functions defined more than once at the top level of R/.
#
# Usage: Rscript dupdefs.R <tree> [--base <base tree>]
#   A definition is a top-level `name <- function`, `name = function`, `name <<- function`
#   or `assign("name", function ...)` in R/*.R. With --base, only names that are duplicated
#   in <tree> but not in <base tree> make the exit status 1; otherwise any duplicate does.
#   Prints each duplicated name with its file:line locations.

args <- commandArgs(trailingOnly = TRUE)
usage <- function() { cat("Usage: Rscript dupdefs.R <tree> [--base <base tree>]\n"); quit(status = 2) }
if (!length(args)) usage()
base <- NULL
if ("--base" %in% args) {
  i <- match("--base", args)
  if (i == length(args)) usage()
  base <- args[[i + 1]]
  args <- args[-c(i, i + 1)]
}
tree <- args[[1]]

defs_in <- function(tree) {
  files <- sort(list.files(file.path(tree, "R"), pattern = "\\.[Rr]$", full.names = TRUE))
  if (!length(files)) stop("no R files in ", file.path(tree, "R"))
  out <- list()
  for (f in files) {
    ex <- tryCatch(parse(f, keep.source = TRUE), error = function(e) {
      cat("parse error in ", f, ": ", conditionMessage(e), "\n", sep = ""); NULL
    })
    if (is.null(ex)) next
    refs <- attr(ex, "srcref")
    for (i in seq_along(ex)) {
      e <- ex[[i]]
      if (!is.call(e)) next
      fn <- as.character(e[[1]])[1]
      name <- NULL
      if (fn %in% c("<-", "=", "<<-") && length(e) == 3) {
        lhs <- e[[2]]; rhs <- e[[3]]
        if ((is.symbol(lhs) || is.character(lhs)) && is.call(rhs) && identical(rhs[[1]], as.symbol("function"))) {
          name <- as.character(lhs)
        }
      } else if (fn == "assign" && length(e) >= 3 && is.character(e[[2]]) &&
                 is.call(e[[3]]) && identical(e[[3]][[1]], as.symbol("function"))) {
        name <- e[[2]]
      }
      if (!is.null(name)) {
        line <- if (!is.null(refs)) refs[[i]][1] else NA_integer_
        out[[length(out) + 1]] <- data.frame(name = name, file = file.path("R", basename(f)),
                                            line = line, stringsAsFactors = FALSE)
      }
    }
  }
  do.call(rbind, out)
}

dups_of <- function(d) {
  n <- table(d$name)
  sort(names(n)[n > 1])
}

d <- defs_in(tree)
dups <- dups_of(d)
cat(sprintf("dupdefs: %d top-level function definitions in %s/R, %d names defined more than once\n",
            nrow(d), tree, length(dups)))
for (nm in dups) {
  w <- d[d$name == nm, ]
  cat(sprintf("  %s: %s\n", nm, paste(sprintf("%s:%d", w$file, w$line), collapse = ", ")))
}
bad <- dups
if (!is.null(base)) {
  bd <- dups_of(defs_in(base))
  bad <- setdiff(dups, bd)
  if (length(bd)) cat(sprintf("dupdefs: %d of them are also duplicated in the base\n", length(intersect(dups, bd))))
  if (length(bad)) cat("dupdefs: new duplicates:", paste(bad, collapse = ", "), "\n")
}
cat(if (length(bad)) "dupdefs: FAIL\n" else "dupdefs: PASS\n")
quit(status = if (length(bad)) 1 else 0)
