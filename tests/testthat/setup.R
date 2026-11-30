# Keep OpenMP code (xgboost and others) to one thread during the tests, as
# CRAN asks. The package itself leaves OMP_THREAD_LIMIT alone.
withr::local_envvar(OMP_THREAD_LIMIT = "1", .local_envir = testthat::teardown_env())

# Packages whose functions the tests call without a namespace. Each one is
# attached only when it is installed, so a missing engine package skips the
# tests that need it instead of stopping the whole run. The order is the
# order they were attached in before, so the same functions mask each other.
local({
    pkgs <- c(
        # engines
        "xgboost", "randomForest", "thief", "smooth", "greybox",
        # the tidymodels packages the tests use
        "dials", "dplyr", "ggplot2", "parsnip", "purrr", "recipes", "rsample",
        "tibble", "tidyr", "tune", "workflows", "workflowsets", "yardstick",
        "timetk"
    )
    for (pkg in pkgs) {
        if (rlang::is_installed(pkg)) {
            suppressPackageStartupMessages(library(pkg, character.only = TRUE))
        }
    }
})
