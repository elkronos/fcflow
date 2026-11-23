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

# Run times differ between runs
drop_time <- function(x) {
    if (!is.null(x)) attr(x, "time_elapsed") <- NULL
    x
}

# NESTED FIXTURES ----

make_nested_p1 <- function(n = 30, ids = c("a", "b", "c"), length_test = 6) {
    set.seed(1)
    tidyr::crossing(
        id   = ids,
        date = seq(as.Date("2020-01-05"), by = "week", length.out = n)
    ) %>%
        dplyr::group_by(id) %>%
        dplyr::mutate(value = 100 + cumsum(stats::rnorm(dplyr::n()))) %>%
        dplyr::ungroup() %>%
        extend_timeseries(.id_var = id, .date_var = date, .length_future = length_test) %>%
        nest_timeseries(.id_var = id, .length_future = length_test) %>%
        split_nested_timeseries(.length_test = length_test)
}

lm_workflow_p1 <- function(train, date_fun = as.numeric) {
    workflows::workflow() %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        workflows::add_recipe(
            recipes::recipe(value ~ date, train) %>%
                recipes::step_mutate(date_num = date_fun(date)) %>%
                recipes::step_rm(date)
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
        "'doFuture' is not installed, so modeltime's own foreach loops will not use it"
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
    expect_error(parallel::clusterEvalQ(info$cl, 1))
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
    expect_null(modeltime:::.modeltime_parallel$cluster)
    expect_false(modeltime:::.modeltime_parallel$created)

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
    cl <- modeltime:::.modeltime_parallel$cluster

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
    cl <- modeltime:::.modeltime_parallel$cluster

    same_copy <- parallel::clusterEvalQ(cl, identical(
        get("p1_export_env", envir = globalenv(), inherits = FALSE),
        get("p1_export_env", envir = as.environment("modeltime_export_vars"), inherits = FALSE)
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



# P1-20: SEQUENTIAL AND PARALLEL RESULTS MATCH ----

rf_workflow_p1 <- function(data) {
    workflows::workflow() %>%
        workflows::add_recipe(
            recipes::recipe(value ~ date, data) %>%
                recipes::step_mutate(date_num = as.numeric(date)) %>%
                recipes::step_rm(date)
        ) %>%
        workflows::add_model(
            parsnip::rand_forest(mode = "regression", trees = 20) %>%
                parsnip::set_engine("randomForest")
        )
}

test_that("P1-20: refit gives the same results sequentially and in parallel", {

    skip_on_cran()
    skip_if_not_installed("randomForest")
    skip_if_not_installed("future")
    skip_if_not_installed("doFuture")

    parallel_stop()
    withr::defer(parallel_stop())

    wflw <- rf_workflow_p1(m750_p1) %>% fit(m750_p1)
    model_tbl <- modeltime_table(wflw, wflw, wflw)

    refit_preds <- function(cores) {
        set.seed(123)
        refit_tbl <- modeltime_refit(
            model_tbl, m750_p1,
            control = control_refit(allow_par = cores > 1, cores = cores)
        )
        list(
            preds = purrr::map(refit_tbl$.model, ~ predict(.x, m750_p1)$.pred),
            # The session's stream moves on by the same amount in both paths
            next_draw = stats::runif(1)
        )
    }

    res_seq  <- refit_preds(1)
    res_par  <- refit_preds(2)
    res_par2 <- refit_preds(2)

    expect_equal(res_par, res_seq)
    expect_equal(res_par2, res_seq)

    # Each model gets its own seed
    expect_false(isTRUE(all.equal(res_seq$preds[[1]], res_seq$preds[[2]])))
})

test_that("P1-20: workflowset fits match sequentially and in parallel", {

    skip_on_cran()
    skip_if_not_installed("randomForest")
    skip_if_not_installed("workflowsets")
    skip_if_not_installed("future")
    skip_if_not_installed("doFuture")

    parallel_stop()
    withr::defer(parallel_stop())

    rec <- recipes::recipe(value ~ date, m750_p1) %>%
        recipes::step_mutate(date_num = as.numeric(date)) %>%
        recipes::step_rm(date)

    wfsets <- workflowsets::workflow_set(
        preproc = list(rec = rec),
        models  = list(
            rf1 = parsnip::rand_forest(mode = "regression", trees = 20) %>% parsnip::set_engine("randomForest"),
            rf2 = parsnip::rand_forest(mode = "regression", trees = 10) %>% parsnip::set_engine("randomForest")
        )
    )

    fit_preds <- function(cores) {
        set.seed(42)
        model_tbl <- modeltime_fit_workflowset(
            wfsets, m750_p1,
            control = control_fit_workflowset(allow_par = cores > 1, cores = cores)
        )
        purrr::map(model_tbl$.model, ~ predict(.x, m750_p1)$.pred)
    }

    expect_equal(fit_preds(2), fit_preds(1))
})

test_that("P1-20: nested fit, refit and forecast match sequentially and in parallel", {

    skip_on_cran()
    skip_if_not_installed("randomForest")
    skip_if_not_installed("future")
    skip_if_not_installed("doFuture")

    parallel_stop()
    withr::defer(parallel_stop())

    nested_data <- make_nested_p1()
    wflw        <- rf_workflow_p1(extract_nested_train_split(nested_data))

    run_all <- function(cores) {
        allow_par <- cores > 1
        set.seed(7)
        fit_tbl <- modeltime_nested_fit(
            nested_data, wflw,
            control = control_nested_fit(allow_par = allow_par, cores = cores)
        )
        refit_tbl <- modeltime_nested_refit(
            fit_tbl, control = control_nested_refit(allow_par = allow_par, cores = cores)
        )
        list(
            accuracy = extract_nested_test_accuracy(fit_tbl),
            test     = drop_time(extract_nested_test_forecast(fit_tbl)),
            future   = drop_time(extract_nested_future_forecast(refit_tbl))
        )
    }

    expect_equal(run_all(2), run_all(1))
})

# A foreach backend that reports two workers, records the doFuture RNG option
# each time a loop starts, and evaluates the loop in this session
register_rng_probe_backend <- function(probe) {
    foreach::setDoPar(
        fun = function(obj, expr, envir, data) {
            probe$seen <- c(probe$seen, getOption("doFuture.rng.onMisuse", "unset"))
            obj$packages <- NULL
            foreach:::doSEQ(obj, expr, envir, data)
        },
        data = NULL,
        info = function(data, item) {
            switch(item, workers = 2L, name = "rng_probe", version = "1", NULL)
        }
    )
}

test_that("P1-20: parallel loops skip doFuture's check for undeclared random numbers", {

    skip_on_cran()
    skip_if_not_installed("workflowsets")

    # Each task seeds itself, but xgboost finalizers can write .Random.seed on
    # a worker between tasks, and doFuture then warns that results might be
    # invalid. Every loop must run with the check off and restore the option.
    old_backend <- get_foreach_backend()
    withr::defer(set_foreach_backend(old_backend))
    withr::local_options(list(doFuture.rng.onMisuse = NULL))

    probe <- new.env()
    probe$seen <- character()
    register_rng_probe_backend(probe)
    expect_equal(foreach::getDoParWorkers(), 2L)

    modeltime_refit(
        lm_table(m750_p1), m750_p1,
        control = control_refit(allow_par = TRUE, cores = 2)
    )

    wfsets <- workflowsets::workflow_set(
        preproc = list(rec = recipes::recipe(value ~ date, m750_p1) %>%
                           recipes::step_mutate(date_num = as.numeric(date)) %>%
                           recipes::step_rm(date)),
        models  = list(lm = parsnip::linear_reg() %>% parsnip::set_engine("lm"))
    )
    wfs_tbl <- modeltime_fit_workflowset(
        wfsets, m750_p1, control = control_fit_workflowset(allow_par = TRUE, cores = 2)
    )

    nested_data <- make_nested_p1()
    wflw        <- lm_workflow_p1(extract_nested_train_split(nested_data))
    nested_fit  <- modeltime_nested_fit(
        nested_data, wflw, control = control_nested_fit(allow_par = TRUE, cores = 2)
    )
    nested_refit <- modeltime_nested_refit(
        nested_fit, control = control_nested_refit(allow_par = TRUE, cores = 2)
    )
    nested_fc <- modeltime_nested_forecast(
        nested_refit, h = 6, control = control_nested_forecast(allow_par = TRUE, cores = 2)
    )

    expect_equal(probe$seen, rep("ignore", 5))
    expect_null(getOption("doFuture.rng.onMisuse"))
    expect_s3_class(wfs_tbl, "mdl_time_tbl")
    expect_gt(nrow(nested_fc), 0)
})

test_that("P1-20: the parallel loop variables are declared for R CMD check", {

    skip_if_not_installed("codetools")

    # R CMD check runs the same codetools check and reports undeclared
    # foreach iteration variables as "no visible binding" NOTEs
    ns       <- asNamespace("modeltime")
    par_fns  <- grep("_parallel$", ls(ns), value = TRUE)
    declared <- utils::globalVariables(package = ns)

    found <- character()
    for (fn in par_fns) {
        codetools::checkUsage(
            get(fn, envir = ns), name = fn,
            report = function(x) found <<- c(found, x),
            suppressLocalUnused = TRUE, skipWith = TRUE, suppressUndefined = declared
        )
    }

    expect_true(length(par_fns) >= 5)
    expect_equal(grep("no visible binding", found, value = TRUE), character())
})

test_that("P1-20: packages the tests call are declared in DESCRIPTION", {

    # R CMD check --as-cran warns about packages that the tests load or call
    # with :: or ::: when DESCRIPTION does not list them
    pkgs_used <- function(e) {
        if (is.pairlist(e)) return(unlist(lapply(as.list(e), pkgs_used)))
        if (!is.call(e)) return(character())
        fn  <- e[[1]]
        out <- character()
        if (identical(fn, quote(`::`)) || identical(fn, quote(`:::`))) {
            out <- as.character(e[[2]])
        } else if (is.name(fn) &&
                   as.character(fn) %in% c("library", "require", "requireNamespace", "loadNamespace") &&
                   length(e) > 1 && is.null(e$character.only) &&
                   (is.name(e[[2]]) || is.character(e[[2]]))) {
            out <- as.character(e[[2]])
        }
        c(out, unlist(lapply(as.list(e), pkgs_used)))
    }

    files <- list.files(test_path(), pattern = "[.][Rr]$", recursive = TRUE, full.names = TRUE)
    used  <- unique(unlist(lapply(files, function(f) lapply(as.list(parse(f)), pkgs_used))))

    desc     <- utils::packageDescription("modeltime")
    deps     <- unlist(desc[c("Depends", "Imports", "Suggests", "Enhances")])
    declared <- trimws(sub("\\(.*$", "", unlist(strsplit(deps, ","))))
    base     <- rownames(utils::installed.packages(lib.loc = .Library, priority = "base"))

    expect_true("testthat" %in% used)
    undeclared <- setdiff(used, c(declared, base, "modeltime"))
    expect_equal(toString(undeclared), "")
})

test_that("P1-20: DESCRIPTION requires the R version that per-task seeds need", {

    # with_task_seed() passes the third kind from RNGkind() to
    # set.seed(sample.kind = ), and R 3.6.0 added both
    expect_true("sample.kind" %in% names(formals(set.seed)))
    expect_length(RNGkind(), 3)

    depends <- utils::packageDescription("modeltime")$Depends
    r_dep   <- regmatches(depends, regexpr("R \\(>= *[0-9.]+\\)", depends))
    expect_length(r_dep, 1)
    expect_true(package_version(gsub("[^0-9.]", "", r_dep)) >= "3.6.0")
})


# P1-19: OMP_THREAD_LIMIT ----

test_that("P1-19: loading modeltime leaves OMP_THREAD_LIMIT alone", {

    # Run .onLoad() without registering the models a second time
    makers <- unique(grep("^make_", all.names(body(.onLoad)), value = TRUE))
    mocks  <- rep(list(function() invisible(NULL)), length(makers))
    names(mocks) <- makers
    do.call(local_mocked_bindings, c(mocks, list(.env = environment())))

    withr::local_envvar(OMP_THREAD_LIMIT = NA)
    .onLoad(libname = "", pkgname = "modeltime")
    expect_equal(Sys.getenv("OMP_THREAD_LIMIT"), "")

    withr::local_envvar(OMP_THREAD_LIMIT = "3")
    .onLoad(libname = "", pkgname = "modeltime")
    expect_equal(Sys.getenv("OMP_THREAD_LIMIT"), "3")
})

# P1-21: NESTED FIT AND REFIT LOG LATER STAGES ----

test_that("P1-21: nested fit logs calibration and test forecast failures", {

    skip_on_cran()

    nested_data <- make_nested_p1()
    train       <- extract_nested_train_split(nested_data)
    cutoff      <- max(train$date)

    # Fits on the training split, fails on the test split
    fail_after <- function(x) {
        if (any(x > cutoff)) stop("prediction failed on purpose")
        as.numeric(x)
    }

    expect_warning(
        fit_tbl <- modeltime_nested_fit(
            nested_data,
            lm_workflow_p1(train),
            lm_workflow_p1(train, fail_after)
        ),
        "calibration, test_forecast"
    )

    err_tbl <- extract_nested_error_report(fit_tbl)

    expect_equal(names(err_tbl), c("id", ".model_id", ".model_desc", ".stage", ".error_desc"))
    expect_equal(nrow(err_tbl), 6)
    expect_equal(unique(err_tbl$.model_id), 2L)
    expect_setequal(err_tbl$.stage, c("calibration", "test_forecast"))
    expect_true(all(grepl("prediction failed on purpose", err_tbl$.error_desc)))

    # Model 1 is still forecast for every id
    fcast <- extract_nested_test_forecast(fit_tbl)
    expect_equal(sort(unique(stats::na.omit(fcast$.model_id))), 1L)
})

test_that("P1-21: nested refit logs future forecast failures", {

    skip_on_cran()

    nested_data <- make_nested_p1()
    train       <- extract_nested_train_split(nested_data)
    cutoff      <- max(nested_data$.actual_data[[1]]$date)

    # Fits on all actual data, fails on the future data
    fail_after <- function(x) {
        if (any(x > cutoff)) stop("future prediction failed")
        as.numeric(x)
    }

    fit_tbl <- modeltime_nested_fit(
        nested_data,
        lm_workflow_p1(train),
        lm_workflow_p1(train, fail_after)
    )

    expect_warning(
        refit_tbl <- modeltime_nested_refit(fit_tbl),
        "future_forecast"
    )

    err_tbl <- extract_nested_error_report(refit_tbl)

    expect_equal(nrow(err_tbl), 3)
    expect_equal(unique(err_tbl$.stage), "future_forecast")
    expect_equal(unique(err_tbl$.model_id), 2L)
    expect_true(all(grepl("future prediction failed", err_tbl$.error_desc)))
})


test_that("P1-21: parallel nested fit, refit and forecast log the same errors as sequential", {

    skip_on_cran()
    skip_if_not_installed("future")
    skip_if_not_installed("doFuture")

    parallel_stop()
    withr::defer(parallel_stop())

    nested_data <- make_nested_p1()
    train       <- extract_nested_train_split(nested_data)
    cutoff      <- max(train$date)

    fail_after <- function(x) {
        if (any(x > cutoff)) stop("prediction failed on purpose")
        as.numeric(x)
    }
    wflw_ok   <- lm_workflow_p1(train)
    wflw_fail <- lm_workflow_p1(train, fail_after)

    run_all <- function(cores) {
        allow_par <- cores > 1
        fit_tbl <- suppressWarnings(modeltime_nested_fit(
            nested_data, wflw_ok, wflw_fail,
            control = control_nested_fit(allow_par = allow_par, cores = cores)
        ))
        refit_tbl <- suppressWarnings(modeltime_nested_refit(
            fit_tbl, control = control_nested_refit(allow_par = allow_par, cores = cores)
        ))
        fcast <- suppressWarnings(modeltime_nested_forecast(
            refit_tbl, h = 3,
            control = control_nested_forecast(allow_par = allow_par, cores = cores)
        ))
        list(
            fit_errors    = extract_nested_error_report(fit_tbl),
            test_fcast    = extract_nested_test_forecast(fit_tbl),
            refit_errors  = extract_nested_error_report(refit_tbl),
            future_fcast  = extract_nested_future_forecast(refit_tbl),
            fcast         = fcast,
            fcast_errors  = attr(fcast, "error_tbl")
        )
    }

    res_seq <- run_all(1)
    res_par <- run_all(2)

    expect_equal(nrow(res_seq$fit_errors), 6)
    expect_equal(nrow(res_seq$refit_errors), 3)
    for (nm in names(res_seq)) {
        expect_equal(drop_time(res_par[[nm]]), drop_time(res_seq[[nm]]), info = nm)
    }
})

# P1-23: ERROR TEXT ----

test_that("P1-23: nested error reports keep the full condition message", {

    skip_on_cran()

    nested_data <- make_nested_p1()
    train       <- extract_nested_train_split(nested_data)

    abort_fit <- function(x) rlang::abort(c("Headline of the error", i = "Detail line"))

    expect_warning(
        fit_tbl <- modeltime_nested_fit(
            nested_data,
            lm_workflow_p1(train),
            lm_workflow_p1(train, abort_fit)
        )
    )

    err_tbl <- extract_nested_error_report(fit_tbl)
    expect_equal(unique(err_tbl$.stage), "fit")
    expect_true(all(grepl("Headline of the error", err_tbl$.error_desc)))
    expect_true(all(grepl("Detail line", err_tbl$.error_desc)))

    expect_warning(refit_tbl <- modeltime_nested_refit(fit_tbl))

    expect_warning(
        fcast <- modeltime_nested_forecast(refit_tbl, h = 3, conf_method = "not_a_method")
    )
    fcast_err <- attr(fcast, "error_tbl")
    expect_equal(nrow(fcast_err), 3)
    # The wording of modeltime_forecast()'s message may change, so check its parts
    expect_true(all(
        grepl("conf_method", fcast_err$.error_desc, fixed = TRUE) &
            grepl("must be one of", fcast_err$.error_desc, fixed = TRUE)
    ))
    expect_false(any(grepl("<error|Backtrace", fcast_err$.error_desc)))
})


# P1-48: ZERO-LENGTH INPUTS ----

test_that("P1-48: nested functions handle zero-length inputs", {

    nested_data <- make_nested_p1()

    expect_error(modeltime_nested_fit(nested_data), "No models were supplied")
    expect_error(
        modeltime_nested_fit(nested_data, "not a model"),
        paste(
            "All models must be tidymodels workflows, fitted parsnip models, or objects of a",
            "class with its own `mdl_time_refit()` method. These are not: 1 <character>."
        ),
        fixed = TRUE
    )
    # A model specification has not been fitted, so it is rejected too
    expect_error(
        modeltime_nested_fit(
            nested_data,
            lm_workflow_p1(extract_nested_train_split(nested_data)),
            parsnip::linear_reg(),
            3
        ),
        "These are not: 2 <linear_reg/model_spec>, 3 <numeric>.",
        fixed = TRUE
    )

    # Zero rows used to give idx_test = c(1, 0); now there is nothing to split
    expect_error(
        make_ts_splits(tibble::tibble(x = numeric(0)), .length_test = 2),
        "has 0 rows"
    )

    skip_on_cran()

    fit_tbl <- modeltime_nested_fit(
        nested_data,
        lm_workflow_p1(extract_nested_train_split(nested_data))
    )

    refit_none <- modeltime_nested_refit(dplyr::filter(fit_tbl, FALSE))
    expect_equal(nrow(refit_none), 0)
    expect_equal(nrow(extract_nested_error_report(refit_none)), 0)

    # The documentation says fitted parsnip models are accepted
    lm_fit <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        fit(value ~ date, data = extract_nested_train_split(nested_data))
    fit_parsnip <- modeltime_nested_fit(nested_data, lm_fit)
    expect_equal(nrow(extract_nested_error_report(fit_parsnip)), 0)
    expect_equal(nrow(extract_nested_test_accuracy(fit_parsnip)), 3)
})

# Registers an S3 method for one of modeltime's generics, the way an extension
# package such as modeltime.ensemble does, and removes it when `.env` ends
local_modeltime_s3_method <- function(generic, class, method, .env = parent.frame()) {
    ns    <- asNamespace("modeltime")
    table <- get(".__S3MethodsTable__.", envir = ns, inherits = FALSE)
    name  <- paste(generic, class, sep = ".")
    registerS3method(generic, class, method, envir = ns)
    withr::defer(rm(list = name, envir = table), envir = .env)
}

test_that("P1-48: nested fit accepts a class with its own mdl_time_refit() method", {

    nested_data <- make_nested_p1(ids = c("a", "b"))
    wflw        <- lm_workflow_p1(extract_nested_train_split(nested_data))

    # Neither a workflow nor a model_fit, like the ensembles of modeltime.ensemble
    wrapped <- structure(list(wflw = wflw), class = "p1_wrapped_model")

    expect_error(
        modeltime_nested_fit(nested_data, wrapped),
        "These are not: 1 <p1_wrapped_model>.",
        fixed = TRUE
    )

    local_modeltime_s3_method(
        "mdl_time_refit", "p1_wrapped_model",
        function(object, data, ..., control = NULL) {
            mdl_time_refit(object$wflw, data, ..., control = control)
        }
    )
    local_modeltime_s3_method(
        "get_model_description", "p1_wrapped_model",
        function(object, indicate_training = FALSE, upper_case = TRUE) "WRAPPED LM"
    )

    # Only the default method, which raises an error, is not enough
    expect_error(
        modeltime_nested_fit(nested_data, structure(list(), class = "default")),
        "These are not: 1 <default>.",
        fixed = TRUE
    )

    skip_on_cran()

    # The method is used to fit the model for each id
    fit_tbl <- modeltime_nested_fit(nested_data, wrapped, wflw)

    expect_equal(nrow(extract_nested_error_report(fit_tbl)), 0)

    acc <- extract_nested_test_accuracy(fit_tbl)
    expect_equal(nrow(acc), 4)
    expect_equal(
        dplyr::select(dplyr::filter(acc, .model_id == 1), -.model_id),
        dplyr::select(dplyr::filter(acc, .model_id == 2), -.model_id)
    )
})


# P1-22: NESTED FORECAST SETTINGS AND FUTURE DATA ----

test_that("P1-22: nested forecast defaults to the logged interval settings", {

    skip_on_cran()

    nested_data <- make_nested_p1()
    wflw        <- lm_workflow_p1(extract_nested_train_split(nested_data))

    fit_tbl   <- modeltime_nested_fit(nested_data, wflw, conf_interval = 0.5)
    refit_tbl <- modeltime_nested_refit(fit_tbl)

    # With h, the logged 0.5 is used unless another level is given
    fc_default <- modeltime_nested_forecast(refit_tbl, h = 3)
    fc_50      <- modeltime_nested_forecast(refit_tbl, h = 3, conf_interval = 0.5)
    fc_95      <- modeltime_nested_forecast(refit_tbl, h = 3, conf_interval = 0.95)

    expect_equal(attr(fc_default, "conf_interval"), 0.5)
    expect_equal(drop_time(fc_default), drop_time(fc_50))
    expect_true(all(fc_95$.conf_hi > fc_default$.conf_hi, na.rm = TRUE))

    # Without h, the logged forecast is returned for the logged settings ...
    logged <- modeltime_nested_forecast(refit_tbl)
    expect_equal(drop_time(logged), drop_time(extract_nested_future_forecast(refit_tbl)))

    # ... and made again on .future_data for new settings
    wide <- modeltime_nested_forecast(refit_tbl, conf_interval = 0.95)
    expect_equal(attr(wide, "conf_interval"), 0.95)
    expect_equal(wide$.value, logged$.value)
    expect_equal(wide$.index, logged$.index)
    is_pred <- wide$.key == "prediction"
    expect_true(all(wide$.conf_hi[is_pred] > logged$.conf_hi[is_pred]))

    # An explicit NULL means no intervals
    no_ci <- modeltime_nested_forecast(refit_tbl, h = 3, conf_interval = NULL)
    expect_false(".conf_lo" %in% names(no_ci))
})

test_that("P1-22: models with regressors are forecast again on .future_data", {

    skip_on_cran()

    set.seed(2)
    nested_data <- tidyr::crossing(
        id   = c("a", "b"),
        date = seq(as.Date("2020-01-05"), by = "week", length.out = 30)
    ) %>%
        dplyr::mutate(value = 50 + stats::rnorm(dplyr::n())) %>%
        extend_timeseries(.id_var = id, .date_var = date, .length_future = 4) %>%
        # A regressor known in the future
        dplyr::mutate(xreg = as.numeric(date) %% 7 + seq_along(date) / 10) %>%
        nest_timeseries(.id_var = id, .length_future = 4) %>%
        split_nested_timeseries(.length_test = 4)

    wflw_xreg <- workflows::workflow() %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        workflows::add_recipe(
            recipes::recipe(value ~ date + xreg, extract_nested_train_split(nested_data)) %>%
                recipes::step_rm(date)
        )

    refit_tbl <- modeltime_nested_fit(nested_data, wflw_xreg) %>%
        modeltime_nested_refit()

    fc <- modeltime_nested_forecast(refit_tbl, conf_interval = 0.8, include_actual = FALSE)

    expect_equal(nrow(attr(fc, "error_tbl")), 0)
    expect_equal(nrow(fc), 8)
    expect_equal(attr(fc, "conf_interval"), 0.8)

    # The same forecast in parallel
    skip_if_not_installed("future")
    skip_if_not_installed("doFuture")
    parallel_stop()
    withr::defer(parallel_stop())

    fc_par <- modeltime_nested_forecast(
        refit_tbl, conf_interval = 0.8, include_actual = FALSE,
        control = control_nested_forecast(allow_par = TRUE, cores = 2)
    )
    expect_equal(drop_time(fc_par), drop_time(fc))

    # With h the regressor is unknown, so the model fails and is reported
    expect_warning(
        fc_h <- modeltime_nested_forecast(refit_tbl, h = 2),
        "errors during forecasting"
    )
    expect_equal(nrow(attr(fc_h, "error_tbl")), 2)
})

test_that("P1-5: nested fits do not use up the constant regressor message", {

    # rlang shows this message at most once every 8 hours. Start as a
    # session in which it has not been shown, and restore the state after.
    freq_env <- get0("message_freq_env", envir = asNamespace("rlang"), inherits = FALSE)
    skip_if(!is.environment(freq_env), "rlang keeps its message frequency state elsewhere")
    old_sentinel <- get0("modeltime_no_xregs", envir = freq_env, inherits = FALSE)
    if (!is.null(old_sentinel)) rm("modeltime_no_xregs", envir = freq_env)
    withr::defer({
        if (is.null(old_sentinel)) {
            if (exists("modeltime_no_xregs", envir = freq_env, inherits = FALSE)) {
                rm("modeltime_no_xregs", envir = freq_env)
            }
        } else {
            assign("modeltime_no_xregs", old_sentinel, envir = freq_env)
        }
    })
    rlang::local_options(rlib_message_verbosity = "default")

    set.seed(3)
    nested_data <- tidyr::crossing(
        id   = c("a", "b"),
        date = seq(as.Date("2020-01-05"), by = "week", length.out = 30)
    ) %>%
        dplyr::mutate(value = 50 + cumsum(stats::rnorm(dplyr::n())), const = 1) %>%
        extend_timeseries(.id_var = id, .date_var = date, .length_future = 4) %>%
        nest_timeseries(.id_var = id, .length_future = 4) %>%
        split_nested_timeseries(.length_test = 4)
    train <- extract_nested_train_split(nested_data)

    arima_spec <- arima_reg(non_seasonal_ar = 1) %>% parsnip::set_engine("arima")
    wflw_const <- workflows::workflow() %>%
        workflows::add_model(arima_spec) %>%
        workflows::add_recipe(recipes::recipe(value ~ date + const, train))

    nested_fit <- modeltime_nested_fit(nested_data, wflw_const)
    expect_equal(nrow(extract_nested_error_report(nested_fit)), 0)
    modeltime_nested_refit(nested_fit)

    # The user's own fit afterwards still shows the message
    expect_message(
        parsnip::fit(arima_spec, value ~ date + const, data = train),
        "Every external regressor is constant"
    )
})

test_that("P1-5: nested fits do not use up the pooled-MASE warning", {

    # rlang shows this warning once per session. Start as a session in which
    # it has not been shown, and restore the state after.
    freq_env <- get0("warning_freq_env", envir = asNamespace("rlang"), inherits = FALSE)
    skip_if(!is.environment(freq_env), "rlang keeps its warning frequency state elsewhere")
    old_sentinel <- get0("modeltime_pooled_mase", envir = freq_env, inherits = FALSE)
    if (!is.null(old_sentinel)) rm("modeltime_pooled_mase", envir = freq_env)
    withr::defer({
        if (is.null(old_sentinel)) {
            if (exists("modeltime_pooled_mase", envir = freq_env, inherits = FALSE)) {
                rm("modeltime_pooled_mase", envir = freq_env)
            }
        } else {
            assign("modeltime_pooled_mase", old_sentinel, envir = freq_env)
        }
    })
    rlang::local_options(rlib_warning_verbosity = "default")

    # Each id holds two series, so its test accuracy pools them
    set.seed(5)
    panel <- tidyr::crossing(
        id   = c("a", "b"),
        grp  = c("x", "y"),
        date = seq(as.Date("2020-01-05"), by = "week", length.out = 30)
    ) %>%
        dplyr::mutate(value = 50 + cumsum(stats::rnorm(dplyr::n())))
    nested_data <- panel %>%
        extend_timeseries(.id_var = id, .date_var = date, .length_future = 4) %>%
        nest_timeseries(.id_var = id, .length_future = 4) %>%
        split_nested_timeseries(.length_test = 4)
    train <- extract_nested_train_split(nested_data)

    wflw_lm <- workflows::workflow() %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        workflows::add_recipe(recipes::recipe(value ~ date + grp, train))

    nested_fit <- modeltime_nested_fit(nested_data, wflw_lm)
    expect_equal(nrow(extract_nested_error_report(nested_fit)), 0)
    expect_false(anyNA(extract_nested_test_accuracy(nested_fit)$mase))

    # The user's own global model on the panel, calibrated without an id,
    # still gets the warning
    panel_train <- dplyr::filter(panel, date <  as.Date("2020-07-05"))
    panel_test  <- dplyr::filter(panel, date >= as.Date("2020-07-05"))
    fit_global  <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ date + id + grp, data = panel_train)
    calib_global <- modeltime_table(fit_global) %>%
        modeltime_calibrate(panel_test)

    expect_warning(modeltime_accuracy(calib_global), "pools them")
})


# P1-31: METRIC DIRECTION IN SELECT BEST ----

test_that("P1-31: modeltime_nested_select_best() follows the metric's direction", {

    skip_on_cran()

    nested_data <- make_nested_p1()
    train       <- extract_nested_train_split(nested_data)

    fit_tbl <- modeltime_nested_fit(
        nested_data,
        lm_workflow_p1(train),
        lm_workflow_p1(train, function(x) sin(as.numeric(x)))
    )

    acc <- extract_nested_test_accuracy(fit_tbl)
    pick <- function(f) {
        acc %>%
            dplyr::group_by(id) %>%
            dplyr::filter(rsq == f(rsq)) %>%
            dplyr::slice(1) %>%
            dplyr::ungroup() %>%
            dplyr::pull(.model_id)
    }
    highest_rsq <- pick(max)
    expect_false(identical(highest_rsq, pick(min)))

    best_tbl <- modeltime_nested_select_best(fit_tbl, metric = "rsq")
    expect_equal(extract_nested_best_model_report(best_tbl)$.model_id, highest_rsq)

    # An explicit value that agrees gives the same result without a warning
    expect_silent(
        best_max <- modeltime_nested_select_best(fit_tbl, metric = "rsq", minimize = FALSE)
    )
    expect_equal(extract_nested_best_model_report(best_max)$.model_id, highest_rsq)

    # One that contradicts the metric is used with a warning
    expect_warning(
        best_min <- modeltime_nested_select_best(fit_tbl, metric = "rsq", minimize = TRUE),
        "contradicts"
    )
    expect_equal(extract_nested_best_model_report(best_min)$.model_id, pick(min))

    expect_error(modeltime_nested_select_best(fit_tbl, minimize = NA), "minimize")
    expect_error(modeltime_nested_select_best(fit_tbl, minimize = c(TRUE, FALSE)), "minimize")
})


# P1-33: NESTED DATA PREP CHECKS ----

test_that("P1-33: make_ts_splits() rejects series without a usable training split", {

    expect_error(make_ts_splits(tibble::tibble(x = 1:5), .length_test = 5), "no rows are left for training")
    expect_error(make_ts_splits(tibble::tibble(x = 1:6), .length_test = 5), "at least 2")
    expect_error(
        make_ts_splits(tibble::tibble(x = 1:20), .length_test = 5, .length_train = 1),
        "at least 2"
    )

    splits <- make_ts_splits(tibble::tibble(x = 1:7), .length_test = 5)
    expect_equal(splits$idx_train, 1:2)
    expect_equal(splits$idx_test, 3:7)
})

test_that("P1-33: data prep warns about short series and a mismatched future length", {

    raw <- tidyr::crossing(
        id   = c("a", "b"),
        date = seq(as.Date("2020-01-05"), by = "week", length.out = 20)
    ) %>%
        dplyr::mutate(value = seq_len(dplyr::n())) %>%
        dplyr::bind_rows(tibble::tibble(
            id    = "short",
            date  = seq(as.Date("2020-01-05"), by = "week", length.out = 3),
            value = 1:3
        )) %>%
        extend_timeseries(.id_var = id, .date_var = date, .length_future = 4)

    # Matching lengths: no warning
    expect_silent(nested <- nest_timeseries(raw, .id_var = id, .length_future = 4))

    # A longer .length_future moves actual rows into .future_data
    expect_warning(
        nest_timeseries(raw, .id_var = id, .length_future = 6),
        "look like actual data"
    )

    # An id with no actual rows left is dropped with a warning
    warnings_8 <- capture_warnings(
        nested_8 <- nest_timeseries(raw, .id_var = id, .length_future = 8)
    )
    expect_true(any(grepl("Ids dropped: short", warnings_8)))
    expect_true(any(grepl("look like actual data", warnings_8)))
    expect_equal(nested_8$id, c("a", "b"))

    # A series too short for the test split gets a NULL split and a warning
    expect_warning(
        split_tbl <- split_nested_timeseries(nested, .length_test = 3),
        "Problem Splitting ID: short"
    )
    expect_null(split_tbl$.splits[[3]])
    expect_false(is.null(split_tbl$.splits[[1]]))
})


# P1-46: NESTED ARGUMENT CHECKS ----

test_that("P1-46: modeltime_nested_forecast() explains a missing fit_column", {

    # Objects without the attribute used to fail with "argument is of length zero"
    expect_error(
        modeltime_nested_forecast(tibble::tibble(x = 1)),
        "must be trained on `.actual_data`",
        fixed = TRUE
    )
})

test_that("P1-46: modeltime_nested_fit() accepts a list subclass as model_list", {

    nested_data <- make_nested_p1(ids = c("a", "b"))
    wflw        <- lm_workflow_p1(extract_nested_train_split(nested_data))

    # A single workflow is still rejected
    expect_error(modeltime_nested_fit(nested_data, model_list = wflw), "must be a list")

    skip_on_cran()

    # class(model_list)[1] == "list" rejected list subclasses
    model_list <- structure(list(wflw), class = c("workflow_list", "list"))
    fit_tbl    <- modeltime_nested_fit(nested_data, model_list = model_list)

    expect_equal(
        extract_nested_test_accuracy(fit_tbl),
        extract_nested_test_accuracy(modeltime_nested_fit(nested_data, model_list = list(wflw)))
    )
})


# P1-47: NESTED ID COLUMN BY NAME ----

test_that("P1-47: nested data prep stores the id column name and split uses it", {

    raw <- tidyr::crossing(
        id   = c("a", "b"),
        date = seq(as.Date("2020-01-05"), by = "week", length.out = 20)
    ) %>%
        dplyr::mutate(value = seq_len(dplyr::n())) %>%
        dplyr::bind_rows(tibble::tibble(
            id    = "short",
            date  = seq(as.Date("2020-01-05"), by = "week", length.out = 3),
            value = 1:3
        )) %>%
        extend_timeseries(.id_var = id, .date_var = date, .length_future = 4)

    nested <- nest_timeseries(raw, .id_var = id, .length_future = 4)
    expect_equal(attr(nested, "id"), "id")

    # A column in front of the id used to be taken as the id
    moved <- dplyr::mutate(nested, batch = "batch_1", .before = 1)
    expect_warning(
        split_tbl <- split_nested_timeseries(moved, .length_test = 3),
        "Problem Splitting ID: short"
    )
    expect_equal(attr(split_tbl, "id"), "id")
})

test_that("P1-47: nested fit and extractors find the id column by name", {

    skip_on_cran()

    nested_data <- make_nested_p1(ids = c("a", "b"))
    wflw        <- lm_workflow_p1(extract_nested_train_split(nested_data))

    fit_ref <- modeltime_nested_fit(nested_data, wflw)

    # A column in front of the id used to become the id of every log
    moved     <- dplyr::mutate(nested_data, batch = 1L, .before = 1)
    fit_moved <- modeltime_nested_fit(moved, wflw)

    expect_equal(attr(fit_moved, "id"), "id")
    expect_equal(names(fit_moved)[[1]], "id")
    expect_equal(extract_nested_test_accuracy(fit_moved), extract_nested_test_accuracy(fit_ref))
    expect_equal(
        drop_time(extract_nested_test_forecast(fit_moved)),
        drop_time(extract_nested_test_forecast(fit_ref))
    )

    # The extractor used to keep column 1 only, losing the id
    mdl_tbl <- fit_ref %>%
        dplyr::relocate(.modeltime_tables, .before = 1) %>%
        extract_nested_modeltime_table(.row_id = 2)
    expect_equal(mdl_tbl$id, "b")

    # Nested data from older versions has no attribute: the first column is the id
    old_data <- nested_data
    attr(old_data, "id") <- NULL
    fit_old <- modeltime_nested_fit(old_data, wflw)
    expect_equal(attr(fit_old, "id"), "id")
    expect_equal(extract_nested_test_accuracy(fit_old), extract_nested_test_accuracy(fit_ref))
})


test_that("P1-47: nested data without an id attribute needs a usable first column", {

    # Nested by hand on a composite key: the first column, store, repeats
    composite <- tidyr::crossing(
        store = c("s1", "s2"),
        dept  = c("d1", "d2"),
        date  = seq(as.Date("2020-01-05"), by = "week", length.out = 20)
    ) %>%
        dplyr::mutate(value = 100 + seq_len(dplyr::n())) %>%
        tidyr::nest(.actual_data = c(date, value)) %>%
        dplyr::mutate(.future_data = purrr::map(
            .actual_data,
            ~ tibble::tibble(date = max(.x$date) + 7 * (1:4), value = NA_real_)
        ))

    # store used to become the id, and both depts of a store shared its logs
    expect_error(
        split_nested_timeseries(composite, .length_test = 4),
        "Column `store` cannot be used as the nested id"
    )

    # With one id column the fallback still works
    single <- tidyr::unite(composite, "id", store, dept)
    expect_equal(attr(split_nested_timeseries(single, .length_test = 4), "id"), "id")

    nested_data <- make_nested_p1(ids = c("a", "b"))
    attr(nested_data, "id") <- NULL
    wflw <- lm_workflow_p1(extract_nested_train_split(nested_data))

    # A list column in front of the id
    expect_error(
        modeltime_nested_fit(dplyr::relocate(nested_data, .actual_data), wflw),
        "Column `.actual_data` cannot be used as the nested id"
    )
    expect_error(
        extract_nested_modeltime_table(dplyr::relocate(nested_data, .splits)),
        "Column `.splits` cannot be used as the nested id"
    )

    # A repeated id
    expect_error(
        modeltime_nested_fit(dplyr::bind_rows(nested_data, nested_data[1, ]), wflw),
        "Column `id` cannot be used as the nested id"
    )
})

# P1-47: WORKFLOWSET COLUMNS BY NAME ----

test_that("P1-47: parallel workflowset fits take the workflow by name", {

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
    fit_ref   <- modeltime_fit_workflowset(wfsets, m750_p1, control = ctrl)
    fit_moved <- modeltime_fit_workflowset(moved, m750_p1, control = ctrl)

    expect_false(any(purrr::map_lgl(fit_moved$.model, is.null)))
    expect_equal(
        purrr::map(fit_moved$.model, ~ predict(.x, m750_p1)$.pred),
        purrr::map(fit_ref$.model, ~ predict(.x, m750_p1)$.pred)
    )
})
