# Parallel backends: setup, teardown, attached packages and worker settings

# HELPERS ----

backend_state <- function() {
    list(
        dopar   = foreach::getDoParName(),
        workers = foreach::getDoParWorkers(),
        plan    = class(future::plan()),
        n_plan  = future::nbrOfWorkers()
    )
}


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
        fc_refit(m750_p1, control = control_refit(allow_par = TRUE, cores = 2))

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
            fc_refit(m750_p1, control = control_refit(allow_par = TRUE, cores = 2)),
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
    expect_error(parallel::clusterEvalQ(info$cl, 1), "invalid connection")
})


test_that("P1-1: an existing future plan with several workers is reused, not restarted", {

    skip_on_cran()
    skip_if_not_installed("future")
    skip_if_not_installed("doFuture")

    parallel_stop()
    withr::defer(parallel_stop())

    # A user plan that foreach cannot see (no doFuture registration)
    future::plan(future::multisession, workers = 2)
    before <- backend_state()

    # Two futures in flight at once run on different workers
    worker_pids <- function() {
        fs <- lapply(1:2, function(i) future::future(Sys.getpid()))
        sort(unique(unlist(future::value(fs))))
    }
    user_pids <- worker_pids()
    expect_length(user_pids, 2)

    info <- setup_parallel_processing(
        control_refit(allow_par = TRUE, cores = 2), is_par_setup = FALSE, t1 = Sys.time()
    )
    withr::defer(info$teardown())

    `%op%` <- get_operator(allow_par = TRUE)
    loop_pids <- unique(unlist(foreach::foreach(i = 1:4) %op% Sys.getpid()))

    info$teardown()

    # The loop ran on the user's workers, which are still the same afterwards.
    # Replacing the plan started new workers, and restoring it started more.
    expect_true(all(loop_pids %in% user_pids))
    expect_identical(worker_pids(), user_pids)
    expect_identical(backend_state(), before)
})

test_that("P1-1: parallel_start('future') without doFuture sets the plan and warns", {

    skip_on_cran()
    skip_if_not_installed("future")

    parallel_stop()
    withr::defer(parallel_stop())

    local_mocked_bindings(has_dofuture = function() FALSE)

    expect_warning(
        parallel_start(2, .method = "future"),
        "'doFuture' is not installed, so the package's own foreach loops will not use it"
    )

    # The plan is set for packages that use future directly, such as tune >= 2.0,
    # but no foreach backend is registered
    expect_true(inherits(future::plan(), "multisession"))
    expect_equal(future::nbrOfWorkers(), 2)
    expect_equal(foreach::getDoParName(), "doSEQ")
    expect_false(use_dopar(allow_par = TRUE))

    parallel_stop()

    # As the warning says, a call with allow_par = TRUE starts its own doParallel
    # cluster instead of using a plan with several workers. A multicore plan
    # starts no processes until a future is created.
    future::plan(future::multicore, workers = 2)
    before <- backend_state()

    info <- setup_parallel_processing(
        control_refit(allow_par = TRUE, cores = 2), is_par_setup = FALSE, t1 = Sys.time()
    )
    withr::defer(info$teardown())

    expect_true(info$internal)
    expect_equal(foreach::getDoParName(), "doParallelSNOW")
    expect_equal(foreach::getDoParWorkers(), 2)

    info$teardown()

    expect_identical(backend_state(), before)
    expect_error(parallel::clusterEvalQ(info$cl, 1), "invalid connection")
})

test_that("P1-1: parallel_start('future') registers doFuture when it is installed", {

    skip_on_cran()
    skip_if_not_installed("future")
    skip_if_not_installed("doFuture")

    parallel_stop()
    withr::defer(parallel_stop())

    expect_silent(parallel_start(2, .method = "future"))

    expect_true(inherits(future::plan(), "multisession"))
    expect_equal(foreach::getDoParName(), "doFuture")
    expect_equal(foreach::getDoParWorkers(), 2)
})

per_call_note <- "each call that starts its own backend pays the worker start-up cost"

test_that("P1-1: verbose setup of a future backend for the call recommends parallel_start()", {

    skip_on_cran()
    skip_if_not_installed("future")
    skip_if_not_installed("doFuture")

    parallel_stop()
    withr::defer(parallel_stop())

    ctrl <- control_refit(verbose = TRUE, allow_par = TRUE, cores = 2)

    # A future multisession backend started for the call
    msgs <- capture_messages(
        info <- setup_parallel_processing(ctrl, is_par_setup = FALSE, t1 = Sys.time())
    )
    info$teardown()

    expect_true(info$internal)
    expect_true(any(grepl(per_call_note, msgs, fixed = TRUE)))
    expect_true(any(grepl("start the workers once with `parallel_start()`", msgs, fixed = TRUE)))

    # An existing future plan with several workers is kept, so there is no note.
    # A multicore plan starts no processes until a future is created.
    future::plan(future::multicore, workers = 2)
    skip_if(future::nbrOfWorkers() < 2, "multicore futures are not supported here")

    msgs <- capture_messages(
        info <- setup_parallel_processing(ctrl, is_par_setup = FALSE, t1 = Sys.time())
    )
    info$teardown()

    expect_false(info$internal)
    expect_true(any(grepl("Using the existing future plan", msgs, fixed = TRUE)))
    expect_false(any(grepl(per_call_note, msgs, fixed = TRUE)))
})

test_that("P1-1: verbose setup of a doParallel backend for the call recommends parallel_start()", {

    skip_on_cran()

    parallel_stop()
    withr::defer(parallel_stop())

    local_mocked_bindings(use_future_backend = function() FALSE)

    msgs <- capture_messages(
        info <- setup_parallel_processing(
            control_refit(verbose = TRUE, allow_par = TRUE, cores = 2),
            is_par_setup = FALSE, t1 = Sys.time()
        )
    )
    info$teardown()

    expect_true(info$internal)
    expect_true(any(grepl(per_call_note, msgs, fixed = TRUE)))
    expect_true(any(grepl("start the workers once with `parallel_start()`", msgs, fixed = TRUE)))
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

    plan_before <- if (requireNamespace("future", quietly = TRUE)) class(future::plan())

    expect_error(
        parallel_start(2, .method = "parallel", .packages = "notapackage.p1test"),
        "could not set up"
    )

    expect_equal(foreach::getDoParWorkers(), 1)
    expect_null(fcflow:::.fc_parallel$cluster)
    expect_false(fcflow:::.fc_parallel$created)

    # The future plan is set before the packages are loaded, so it is put back
    skip_if_not_installed("future")
    expect_identical(class(future::plan()), plan_before)
    expect_equal(future::nbrOfWorkers(), 1)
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

test_that("P1-41: parallel_start('parallel') keeps exported variables on every worker", {

    skip_on_cran()
    skip_if_not_installed("future")

    parallel_stop()
    withr::defer(parallel_stop())

    # clusterExport() takes variables from the global environment. The
    # function reaches the value through its environment, as a recipe does.
    assign("p1_export_value", 42, envir = globalenv())
    assign("p1_uses_export", eval(quote(function(i) p1_export_value * i), globalenv()), envir = globalenv())
    withr::defer(rm("p1_export_value", "p1_uses_export", envir = globalenv()))

    parallel_start(2, .method = "parallel", .export_vars = c("p1_export_value", "p1_uses_export"))
    cl <- fcflow:::.fc_parallel$cluster

    exported_on_workers <- function() {
        unlist(parallel::clusterEvalQ(cl, exists("p1_export_value", envir = globalenv())))
    }

    # Setting the future plan after the export cleared the variables on worker 1
    expect_equal(exported_on_workers(), c(TRUE, TRUE))

    # Futures run on the cluster, as tune 2.0 runs them, leave them in place
    fs <- lapply(1:4, function(i) future::future(i))
    expect_equal(unlist(future::value(fs)), 1:4)
    expect_equal(exported_on_workers(), c(TRUE, TRUE))

    # Current versions of future ignore the plan's persistent = TRUE and clear
    # the worker's global environment after every cluster future, as these do
    fs <- lapply(1:4, function(i) future::future(i, persistent = FALSE))
    expect_equal(unlist(future::value(fs)), 1:4)
    expect_equal(exported_on_workers(), c(TRUE, TRUE))

    `%dopar%` <- foreach::`%dopar%`
    res <- foreach::foreach(i = 1:4) %dopar% p1_uses_export(i)
    expect_equal(unlist(res), c(42, 84, 126, 168))
})

test_that("P1-41: parallel_start('parallel') sends exported variables to the workers once", {

    skip_on_cran()

    parallel_stop()
    withr::defer(parallel_stop())

    # Each transfer to a worker creates a new copy of an environment. A second
    # transfer for the attached variables would leave the worker with two
    # different copies, and twice the memory for large exports.
    assign("p1_export_env", new.env(), envir = globalenv())
    withr::defer(rm("p1_export_env", envir = globalenv()))

    parallel_start(2, .method = "parallel", .export_vars = "p1_export_env")
    cl <- fcflow:::.fc_parallel$cluster

    same_copy <- parallel::clusterEvalQ(cl, identical(
        get("p1_export_env", envir = globalenv(), inherits = FALSE),
        get("p1_export_env", envir = as.environment("fcflow_export_vars"), inherits = FALSE)
    ))
    expect_equal(unlist(same_copy), c(TRUE, TRUE))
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

    skip_if_quick()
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
    model_tbl <- fc_table(
        fit_lm(value ~ date),
        fit_lm(value ~ date),
        fit_lm(value ~ date + extra)
    ) %>%
        dplyr::filter(.model_id != 1)

    # The failed model stays NULL and refit prints a failure report
    msgs <- character()
    utils::capture.output(withCallingHandlers(
        fc_refit(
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


# P1-19: OMP_THREAD_LIMIT ----

test_that("P1-19: loading fcflow leaves OMP_THREAD_LIMIT alone", {

    # .onLoad() keeps the models that the package registered when it was
    # loaded for the tests, so it can run again
    withr::local_envvar(OMP_THREAD_LIMIT = NA)
    .onLoad(libname = "", pkgname = "fcflow")
    expect_equal(Sys.getenv("OMP_THREAD_LIMIT"), "")

    withr::local_envvar(OMP_THREAD_LIMIT = "3")
    .onLoad(libname = "", pkgname = "fcflow")
    expect_equal(Sys.getenv("OMP_THREAD_LIMIT"), "3")
})


# P1-47: WORKFLOWSET COLUMNS BY NAME ----

test_that("P1-47: parallel workflowset fits take the workflow by name", {

    skip_if_quick()
    skip_on_cran()
    skip_if_not_installed("workflowsets")
    skip_if_not_installed("future")
    skip_if_not_installed("doFuture")

    parallel_stop()
    withr::defer(parallel_stop())

    rec_num <- recipes::recipe(value ~ date, m750_p1) %>%
        recipes::step_mutate(date_num = as.numeric(date)) %>%
        recipes::step_rm(date)
    rec_sq <- rec_num %>%
        recipes::step_mutate(date_sq = (date_num - mean(date_num))^2)

    wfsets <- workflowsets::workflow_set(
        preproc = list(num = rec_num, sq = rec_sq),
        models  = list(lm = parsnip::linear_reg() %>% parsnip::set_engine("lm"))
    )

    # A column in front of wflow_id used to put wflow_id in column 2, where the
    # parallel loop looked for the info column, so no workflow was found
    moved <- dplyr::mutate(wfsets, batch = 1L, .before = 1)
    expect_s3_class(moved, "workflow_set")

    ctrl      <- control_fit_workflowset(allow_par = TRUE, cores = 2)
    fit_ref   <- fc_fit_workflowset(wfsets, m750_p1, control = ctrl)
    fit_moved <- fc_fit_workflowset(moved, m750_p1, control = ctrl)

    expect_false(any(purrr::map_lgl(fit_moved$.model, is.null)))
    expect_equal(
        purrr::map(fit_moved$.model, ~ predict(.x, m750_p1)$.pred),
        purrr::map(fit_ref$.model, ~ predict(.x, m750_p1)$.pred)
    )
})
