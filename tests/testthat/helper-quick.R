# Set FCFLOW_QUICK_TESTS=true for a fast local run: skip_if_quick() then
# skips the slowest tests (about 5 seconds or more each, half the run
# time). CRAN, CI and the full local run leave the variable unset.
skip_if_quick <- function() {
    quick <- tolower(Sys.getenv("FCFLOW_QUICK_TESTS")) %in% c("true", "1", "yes")
    skip_if(quick, "FCFLOW_QUICK_TESTS is set")
}
