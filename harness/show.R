#!/usr/bin/env Rscript
# Print a snapshot result for reading.
#
#   Rscript show.R <outdir>/<scenario>.rds [step-regex] [--values]
#
# Lists each step with the class and size of its value, its warnings,
# messages and error. --values also prints the values.

args <- commandArgs(trailingOnly = TRUE)
show_values <- "--values" %in% args
args <- setdiff(args, "--values")
if (!length(args)) {
    cat("Usage: Rscript show.R <file.rds> [step-regex] [--values]\n")
    quit(status = 2)
}
suppressPackageStartupMessages({
    for (p in c("tibble", "dplyr", "parsnip", "workflows", "recipes", "rsample", "timetk")) {
        if (requireNamespace(p, quietly = TRUE)) loadNamespace(p)
    }
})
options(width = 120)
r <- readRDS(args[[1]])
pattern <- if (length(args) >= 2) args[[2]] else "."

cat("scenario:", r$scenario, "\n")
if (!is.null(r$scenario_error)) cat("SCENARIO ERROR:", r$scenario_error, "\n")
if (length(r$other_warnings)) cat("other warnings:", r$other_warnings, sep = "\n  ")
if (length(r$other_messages)) cat("other messages:", r$other_messages, sep = "\n  ")

for (n in grep(pattern, names(r$steps), value = TRUE)) {
    s <- r$steps[[n]]
    v <- s$value
    desc <- if (is.null(v)) "NULL" else paste0(class(v)[1], if (is.data.frame(v)) paste0(" ", nrow(v), "x", ncol(v)) else paste0(" length ", length(v)))
    cat("\n== ", n, ": ", desc, "\n", sep = "")
    if (length(s$normalized)) cat("  normalized: ", paste(utils::head(s$normalized, 5), collapse = ", "), "\n", sep = "")
    if (length(s$warnings)) cat(paste0("  W: ", gsub("\n", "\n     ", s$warnings)), sep = "\n")
    if (length(s$messages)) cat(paste0("  M: ", gsub("\n", "\n     ", trimws(s$messages, "right"))), sep = "\n")
    if (!is.null(s$error)) cat("  E: ", gsub("\n", "\n     ", s$error), "\n", sep = "")
    if (show_values && !is.null(v)) print(v)
}
