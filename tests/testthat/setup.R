# Keep OpenMP code (xgboost and others) to one thread during the tests, as
# CRAN asks. The package itself leaves OMP_THREAD_LIMIT alone.
withr::local_envvar(OMP_THREAD_LIMIT = "1", .local_envir = testthat::teardown_env())
