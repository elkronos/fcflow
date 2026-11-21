context("P1: PARALLEL PROCESSING AND NESTED MODELTIME")

# HELPERS ----

backend_state <- function() {
    list(
        dopar   = foreach::getDoParName(),
        workers = foreach::getDoParWorkers(),
        plan    = class(future::plan()),
        n_plan  = future::nbrOfWorkers()
    )
}

lm_table <- function(data) {
    wflw <- workflows::workflow() %>%
        workflows::add_recipe(
            recipes::recipe(value ~ date, data) %>%
                recipes::step_mutate(date_num = as.numeric(date)) %>%
                recipes::step_rm(date)
        ) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        fit(data)
    modeltime_table(wflw, wflw)
}

m750_p1 <- timetk::m4_monthly %>% dplyr::filter(id == "M750")


# P1-1: INTERNAL BACKEND IS TORN DOWN ----

test_that("P1-1: allow_par restores the previous foreach backend and future plan", {

    skip_on_cran()
    skip_if_not_installed("future")
    skip_if_not_installed("doFuture")

    parallel_stop()
    withr::defer(parallel_stop())

    # A user plan that foreach cannot see (no doFuture registration)
    future::plan(future::multicore, workers = 2)
    before <- backend_state()

    model_tbl <- lm_table(m750_p1)

    refit_tbl <- model_tbl %>%
        modeltime_refit(m750_p1, control = control_refit(allow_par = TRUE, cores = 2))

    expect_false(any(purrr::map_lgl(refit_tbl$.model, is.null)))
    expect_identical(backend_state(), before)
})

test_that("P1-1: the internal backend is torn down when the loop fails", {

    skip_on_cran()
    skip_if_not_installed("future")
    skip_if_not_installed("doFuture")

    parallel_stop()
    withr::defer(parallel_stop())
    before <- backend_state()

    local_mocked_bindings(get_operator = function(...) function(obj, ex) stop("loop failed"))

    expect_error(
        lm_table(m750_p1) %>%
            modeltime_refit(m750_p1, control = control_refit(allow_par = TRUE, cores = 2)),
        "loop failed"
    )

    expect_identical(backend_state(), before)
})

test_that("P1-1: without doFuture the loop runs on doParallel workers, which are stopped", {

    skip_on_cran()

    parallel_stop()
    withr::defer(parallel_stop())
    before <- backend_state()

    local_mocked_bindings(use_future_backend = function() FALSE)

    info <- setup_parallel_processing(
        control_refit(allow_par = TRUE, cores = 2), is_par_setup = FALSE, t1 = Sys.time()
    )
    withr::defer(info$teardown())

    `%op%` <- get_operator(allow_par = TRUE)
    pids <- unlist(foreach::foreach(i = 1:4) %op% Sys.getpid())

    expect_equal(foreach::getDoParName(), "doParallelSNOW")
    expect_false(any(pids == Sys.getpid()))

    info$teardown()

    expect_identical(backend_state(), before)
    expect_error(parallel::clusterEvalQ(info$cl, 1))
})


# P1-18: NO PACKAGES ATTACHED TO THE USER SESSION ----

test_that("P1-18: control_*(allow_par = TRUE) does not attach packages", {

    skip_if("package:tools" %in% search(), "tools is already attached")

    parallel_stop()
    before <- search()

    ctrl <- control_refit(allow_par = TRUE, cores = 2, packages = "tools")

    expect_identical(search(), before)
    expect_true("tools" %in% ctrl$packages)
    expect_false(any(c("base", "stats", "utils", "methods") %in% ctrl$packages))

    # Without a parallel backend foreach runs `%do%`, which would attach `.packages`
    expect_null(get_foreach_packages(ctrl))

    expect_error(
        control_refit(allow_par = TRUE, cores = 2, packages = "notapackage.p1test"),
        "notapackage.p1test"
    )
})


# P1-41: PARALLEL START AND LOOP FAILURES ----

test_that("P1-41: a failed parallel_start() leaves no cluster registered", {

    skip_on_cran()

    parallel_stop()
    withr::defer(parallel_stop())

    expect_error(
        parallel_start(2, .method = "parallel", .packages = "notapackage.p1test"),
        "could not set up"
    )

    expect_equal(foreach::getDoParWorkers(), 1)
    expect_null(modeltime:::.modeltime_parallel$cluster)
    expect_false(modeltime:::.modeltime_parallel$created)
})

test_that("P1-41: parallel_start() sets library paths before loading packages", {

    skip_on_cran()

    parallel_stop()
    withr::defer(parallel_stop())

    # A package that is only found through a library path set in this session
    lib <- withr::local_tempdir()
    src <- file.path(withr::local_tempdir(), "p1libtest")
    dir.create(file.path(src, "R"), recursive = TRUE)
    writeLines(c(
        "Package: p1libtest", "Version: 0.0.1", "Title: Test", "Description: Test.",
        "License: MIT", "Author: x", "Maintainer: x <x@example.com>"
    ), file.path(src, "DESCRIPTION"))
    writeLines("export(p1_value)", file.path(src, "NAMESPACE"))
    writeLines("p1_value <- function() 42", file.path(src, "R", "p1.R"))
    out <- system2(
        file.path(R.home("bin"), "R"),
        c("CMD", "INSTALL", "--no-test-load", "-l", shQuote(lib), shQuote(src)),
        stdout = TRUE, stderr = TRUE
    )
    skip_if_not(dir.exists(file.path(lib, "p1libtest")), "could not install the test package")

    withr::local_libpaths(lib, action = "prefix")

    parallel_start(2, .method = "parallel", .packages = "p1libtest")

    `%dopar%` <- foreach::`%dopar%`
    res <- foreach::foreach(i = 1:2) %dopar% p1_value()
    expect_equal(unlist(res), c(42, 42))
})

test_that("P1-41: parallel_start('parallel') also sets a future plan for tune", {

    skip_on_cran()
    skip_if_not_installed("future")

    parallel_stop()
    withr::defer(parallel_stop())

    parallel_start(2, .method = "parallel")
    expect_equal(foreach::getDoParWorkers(), 2)
    expect_equal(future::nbrOfWorkers(), 2)

    parallel_stop()
    expect_equal(future::nbrOfWorkers(), 1)
    expect_equal(foreach::getDoParWorkers(), 1)
})

test_that("P1-41: cores above the available number are reduced with a warning", {

    parallel_stop()
    available <- parallelly::availableCores()

    expect_warning(
        ctrl <- control_refit(allow_par = TRUE, cores = available + 100),
        "available"
    )
    expect_equal(ctrl$cores, as.integer(available))
})

test_that("P1-41: parallel refit names failed models by .model_id", {

    skip_on_cran()
    skip_if_not_installed("future")
    skip_if_not_installed("doFuture")

    parallel_stop()
    withr::defer(parallel_stop())

    data_extra <- m750_p1 %>% dplyr::mutate(extra = seq_len(dplyr::n()))

    fit_lm <- function(f) {
        parsnip::linear_reg() %>% parsnip::set_engine("lm") %>% fit(f, data = data_extra)
    }

    # .model_id 2 and 3 at list positions 1 and 2
    model_tbl <- modeltime_table(
        fit_lm(value ~ date),
        fit_lm(value ~ date),
        fit_lm(value ~ date + extra)
    ) %>%
        dplyr::filter(.model_id != 1)

    # The failed model stays NULL and refit prints a failure report
    msgs <- character()
    utils::capture.output(withCallingHandlers(
        modeltime_refit(
            model_tbl, m750_p1,
            control = control_refit(allow_par = TRUE, cores = 2)
        ),
        message = function(m) {
            msgs <<- c(msgs, conditionMessage(m))
            invokeRestart("muffleMessage")
        }
    ))

    expect_true(any(grepl("Model 3 Error", msgs)))
    expect_false(any(grepl("Model 2 Error", msgs)))
})
