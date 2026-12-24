# Sequential and parallel runs give the same results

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

    skip_if_quick()
    skip_on_cran()
    skip_if_not_installed("randomForest")
    skip_if_not_installed("future")
    skip_if_not_installed("doFuture")

    parallel_stop()
    withr::defer(parallel_stop())

    wflw <- rf_workflow_p1(m750_p1) %>% fit(m750_p1)
    model_tbl <- fc_table(wflw, wflw, wflw)

    refit_preds <- function(cores) {
        set.seed(123)
        refit_tbl <- fc_refit(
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

test_that("P4-15: the session seed decides the refit results, sequentially and in parallel", {

    skip_if_quick()
    skip_on_cran()
    skip_if_not_installed("randomForest")
    skip_if_not_installed("future")
    skip_if_not_installed("doFuture")

    parallel_stop()
    withr::defer(parallel_stop())

    wflw <- rf_workflow_p1(m750_p1) %>% fit(m750_p1)
    model_tbl <- fc_table(wflw, wflw)

    refit_preds <- function(seed, cores) {
        set.seed(seed)
        refit_tbl <- fc_refit(
            model_tbl, m750_p1,
            control = control_refit(allow_par = cores > 1, cores = cores)
        )
        purrr::map(refit_tbl$.model, ~ predict(.x, m750_p1)$.pred)
    }

    # The same seed gives the same models, and another seed other models,
    # so the seeds of the models come from the session seed
    seed_1 <- refit_preds(1, cores = 1)
    expect_identical(refit_preds(1, cores = 1), seed_1)
    expect_false(isTRUE(all.equal(refit_preds(2, cores = 1), seed_1)))

    # The same holds in parallel, where seed 1 gives the sequential models
    expect_equal(refit_preds(1, cores = 2), seed_1)
    expect_false(isTRUE(all.equal(refit_preds(2, cores = 2), seed_1)))
})

test_that("P1-20: workflowset fits match sequentially and in parallel", {

    skip_if_quick()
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
        model_tbl <- fc_fit_workflowset(
            wfsets, m750_p1,
            control = control_fit_workflowset(allow_par = cores > 1, cores = cores)
        )
        purrr::map(model_tbl$.model, ~ predict(.x, m750_p1)$.pred)
    }

    expect_equal(fit_preds(2), fit_preds(1))
})

test_that("P1-20: nested fit, refit and forecast match sequentially and in parallel", {

    skip_if_quick()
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
        fit_tbl <- fc_nested_fit(
            nested_data, wflw,
            control = control_nested_fit(allow_par = allow_par, cores = cores)
        )
        refit_tbl <- fc_nested_refit(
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

    fc_refit(
        lm_table(m750_p1), m750_p1,
        control = control_refit(allow_par = TRUE, cores = 2)
    )

    wfsets <- workflowsets::workflow_set(
        preproc = list(rec = recipes::recipe(value ~ date, m750_p1) %>%
                           recipes::step_mutate(date_num = as.numeric(date)) %>%
                           recipes::step_rm(date)),
        models  = list(lm = parsnip::linear_reg() %>% parsnip::set_engine("lm"))
    )
    wfs_tbl <- fc_fit_workflowset(
        wfsets, m750_p1, control = control_fit_workflowset(allow_par = TRUE, cores = 2)
    )

    nested_data <- make_nested_p1()
    wflw        <- lm_workflow_p1(extract_nested_train_split(nested_data))
    nested_fit  <- fc_nested_fit(
        nested_data, wflw, control = control_nested_fit(allow_par = TRUE, cores = 2)
    )
    nested_refit <- fc_nested_refit(
        nested_fit, control = control_nested_refit(allow_par = TRUE, cores = 2)
    )
    nested_fc <- fc_nested_forecast(
        nested_refit, h = 6, control = control_nested_forecast(allow_par = TRUE, cores = 2)
    )

    expect_equal(probe$seen, rep("ignore", 5))
    expect_null(getOption("doFuture.rng.onMisuse"))
    expect_s3_class(wfs_tbl, "fc_tbl")
    expect_gt(nrow(nested_fc), 0)
})

test_that("P1-20: the parallel loop variables are declared for R CMD check", {

    skip_if_not_installed("codetools")

    # R CMD check runs the same codetools check and reports undeclared
    # foreach iteration variables as "no visible binding" NOTEs
    ns       <- asNamespace("fcflow")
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

    desc     <- utils::packageDescription("fcflow")
    deps     <- unlist(desc[c("Depends", "Imports", "Suggests", "Enhances")])
    declared <- trimws(sub("\\(.*$", "", unlist(strsplit(deps, ","))))
    base     <- rownames(utils::installed.packages(lib.loc = .Library, priority = "base"))

    expect_true("testthat" %in% used)
    undeclared <- setdiff(used, c(declared, base, "fcflow"))
    expect_equal(toString(undeclared), "")
})

test_that("P1-20: DESCRIPTION requires the R version that per-task seeds need", {

    # with_task_seed() passes the third kind from RNGkind() to
    # set.seed(sample.kind = ), and R 3.6.0 added both. R 4.7.0 adds a fourth.
    expect_true("sample.kind" %in% names(formals(set.seed)))
    expect_gte(length(RNGkind()), 3)

    depends <- utils::packageDescription("fcflow")$Depends
    r_dep   <- regmatches(depends, regexpr("R \\(>= *[0-9.]+\\)", depends))
    expect_length(r_dep, 1)
    expect_true(package_version(gsub("[^0-9.]", "", r_dep)) >= "3.6.0")
})

test_that("Per-task seeds pass on every RNG kind that set.seed() accepts", {

    kinds3 <- c("Mersenne-Twister", "Inversion", "Rejection")
    kinds4 <- c(kinds3, "Buggy BTPE")
    args3  <- c("seed", "kind", "normal.kind", "sample.kind")
    args4  <- c(args3, "binom.kind")

    full <- fcflow:::task_seed_args(1L, kinds4, accepted = args4)
    expect_named(full, args4)
    expect_equal(unlist(full[-1], use.names = FALSE), kinds4)

    # The session and a worker can run different versions of R
    expect_named(fcflow:::task_seed_args(1L, kinds4, accepted = args3), args3)
    expect_named(fcflow:::task_seed_args(1L, kinds3, accepted = args4), args3)

    # A kind that a new version of R adds has to be handled here
    expect_true(all(names(formals(RNGkind)) %in% args4))
    expect_length(RNGkind(), length(formals(RNGkind)))
})

test_that("Tasks use the session's RNG kinds, not the worker's", {

    old_kinds <- RNGkind()
    on.exit(suppressWarnings(do.call(RNGkind, as.list(old_kinds))), add = TRUE)

    # The kinds of R 3.5, which differ from the defaults in every version
    session_kinds <- suppressWarnings({
        RNGversion("3.5.0")
        RNGkind()
    })
    set.seed(1)
    expected <- list(sample.int(1000, 5), rbinom(50, 100, 0.4))

    do.call(RNGkind, as.list(old_kinds))
    actual <- fcflow:::with_task_seed(
        1, rng_kind = session_kinds, list(sample.int(1000, 5), rbinom(50, 100, 0.4))
    )
    expect_identical(actual, expected)
    expect_identical(RNGkind(), old_kinds)
})
