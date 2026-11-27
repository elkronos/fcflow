# Nested forecasting: error logs, settings, argument checks and id columns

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
        fit_tbl <- fc_nested_fit(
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

    fit_tbl <- fc_nested_fit(
        nested_data,
        lm_workflow_p1(train),
        lm_workflow_p1(train, fail_after)
    )

    expect_warning(
        refit_tbl <- fc_nested_refit(fit_tbl),
        "future_forecast"
    )

    err_tbl <- extract_nested_error_report(refit_tbl)

    expect_equal(nrow(err_tbl), 3)
    expect_equal(unique(err_tbl$.stage), "future_forecast")
    expect_equal(unique(err_tbl$.model_id), 2L)
    expect_true(all(grepl("future prediction failed", err_tbl$.error_desc)))
})


test_that("P1-21: parallel nested fit, refit and forecast log the same errors as sequential", {

    skip_if_quick()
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
        fit_tbl <- suppressWarnings(fc_nested_fit(
            nested_data, wflw_ok, wflw_fail,
            control = control_nested_fit(allow_par = allow_par, cores = cores)
        ))
        refit_tbl <- suppressWarnings(fc_nested_refit(
            fit_tbl, control = control_nested_refit(allow_par = allow_par, cores = cores)
        ))
        fcast <- suppressWarnings(fc_nested_forecast(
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
        fit_tbl <- fc_nested_fit(
            nested_data,
            lm_workflow_p1(train),
            lm_workflow_p1(train, abort_fit)
        ),
        "Some models had errors"
    )

    err_tbl <- extract_nested_error_report(fit_tbl)
    expect_equal(unique(err_tbl$.stage), "fit")
    expect_true(all(grepl("Headline of the error", err_tbl$.error_desc)))
    expect_true(all(grepl("Detail line", err_tbl$.error_desc)))

    expect_warning(refit_tbl <- fc_nested_refit(fit_tbl), "Some models had errors")

    expect_warning(
        fcast <- fc_nested_forecast(refit_tbl, h = 3, conf_method = "not_a_method"),
        "had errors during forecasting"
    )
    fcast_err <- attr(fcast, "error_tbl")
    expect_equal(nrow(fcast_err), 3)
    # The wording of fc_forecast()'s message may change, so check its parts
    expect_true(all(
        grepl("conf_method", fcast_err$.error_desc, fixed = TRUE) &
            grepl("must be one of", fcast_err$.error_desc, fixed = TRUE)
    ))
    expect_false(any(grepl("<error|Backtrace", fcast_err$.error_desc)))
})


# P1-48: ZERO-LENGTH INPUTS ----

test_that("P1-48: nested functions handle zero-length inputs", {

    nested_data <- make_nested_p1()

    expect_error(fc_nested_fit(nested_data), "No models were supplied")
    expect_error(
        fc_nested_fit(nested_data, "not a model"),
        paste(
            "All models must be tidymodels workflows, fitted parsnip models, or objects of a",
            "class with its own `fc_model_refit()` method. These are not: 1 <character>."
        ),
        fixed = TRUE
    )
    # A model specification has not been fitted, so it is rejected too
    expect_error(
        fc_nested_fit(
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

    fit_tbl <- fc_nested_fit(
        nested_data,
        lm_workflow_p1(extract_nested_train_split(nested_data))
    )

    refit_none <- fc_nested_refit(dplyr::filter(fit_tbl, FALSE))
    expect_equal(nrow(refit_none), 0)
    expect_equal(nrow(extract_nested_error_report(refit_none)), 0)

    # The documentation says fitted parsnip models are accepted
    lm_fit <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        fit(value ~ date, data = extract_nested_train_split(nested_data))
    fit_parsnip <- fc_nested_fit(nested_data, lm_fit)
    expect_equal(nrow(extract_nested_error_report(fit_parsnip)), 0)
    expect_equal(nrow(extract_nested_test_accuracy(fit_parsnip)), 3)
})

# Registers an S3 method for one of fcflow's generics, the way an extension
# package does, and removes it when `.env` ends
local_fc_s3_method <- function(generic, class, method, .env = parent.frame()) {
    ns    <- asNamespace("fcflow")
    table <- get(".__S3MethodsTable__.", envir = ns, inherits = FALSE)
    name  <- paste(generic, class, sep = ".")
    registerS3method(generic, class, method, envir = ns)
    withr::defer(rm(list = name, envir = table), envir = .env)
}

test_that("P1-48: nested fit accepts a class with its own fc_model_refit() method", {

    nested_data <- make_nested_p1(ids = c("a", "b"))
    wflw        <- lm_workflow_p1(extract_nested_train_split(nested_data))

    # Neither a workflow nor a model_fit, like an ensemble from an extension package
    wrapped <- structure(list(wflw = wflw), class = "p1_wrapped_model")

    expect_error(
        fc_nested_fit(nested_data, wrapped),
        "These are not: 1 <p1_wrapped_model>.",
        fixed = TRUE
    )

    local_fc_s3_method(
        "fc_model_refit", "p1_wrapped_model",
        function(object, data, ..., control = NULL) {
            fc_model_refit(object$wflw, data, ..., control = control)
        }
    )
    local_fc_s3_method(
        "get_model_description", "p1_wrapped_model",
        function(object, indicate_training = FALSE, upper_case = TRUE) "WRAPPED LM"
    )

    # Only the default method, which raises an error, is not enough
    expect_error(
        fc_nested_fit(nested_data, structure(list(), class = "default")),
        "These are not: 1 <default>.",
        fixed = TRUE
    )

    skip_on_cran()

    # The method is used to fit the model for each id
    fit_tbl <- fc_nested_fit(nested_data, wrapped, wflw)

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

    fit_tbl   <- fc_nested_fit(nested_data, wflw, conf_interval = 0.5)
    refit_tbl <- fc_nested_refit(fit_tbl)

    # With h, the logged 0.5 is used unless another level is given
    fc_default <- fc_nested_forecast(refit_tbl, h = 3)
    fc_50      <- fc_nested_forecast(refit_tbl, h = 3, conf_interval = 0.5)
    fc_95      <- fc_nested_forecast(refit_tbl, h = 3, conf_interval = 0.95)

    expect_equal(attr(fc_default, "conf_interval"), 0.5)
    expect_equal(drop_time(fc_default), drop_time(fc_50))
    expect_true(all(fc_95$.conf_hi > fc_default$.conf_hi, na.rm = TRUE))

    # Without h, the logged forecast is returned for the logged settings ...
    logged <- fc_nested_forecast(refit_tbl)
    expect_equal(drop_time(logged), drop_time(extract_nested_future_forecast(refit_tbl)))

    # ... and made again on .future_data for new settings
    wide <- fc_nested_forecast(refit_tbl, conf_interval = 0.95)
    expect_equal(attr(wide, "conf_interval"), 0.95)
    expect_equal(wide$.value, logged$.value)
    expect_equal(wide$.index, logged$.index)
    is_pred <- wide$.key == "prediction"
    expect_true(all(wide$.conf_hi[is_pred] > logged$.conf_hi[is_pred]))

    # An explicit NULL means no intervals
    no_ci <- fc_nested_forecast(refit_tbl, h = 3, conf_interval = NULL)
    expect_false(".conf_lo" %in% names(no_ci))
})

test_that("P1-22: models with regressors are forecast again on .future_data", {

    skip_if_quick()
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

    refit_tbl <- fc_nested_fit(nested_data, wflw_xreg) %>%
        fc_nested_refit()

    fc <- fc_nested_forecast(refit_tbl, conf_interval = 0.8, include_actual = FALSE)

    expect_equal(nrow(attr(fc, "error_tbl")), 0)
    expect_equal(nrow(fc), 8)
    expect_equal(attr(fc, "conf_interval"), 0.8)

    # The same forecast in parallel
    skip_if_not_installed("future")
    skip_if_not_installed("doFuture")
    parallel_stop()
    withr::defer(parallel_stop())

    fc_par <- fc_nested_forecast(
        refit_tbl, conf_interval = 0.8, include_actual = FALSE,
        control = control_nested_forecast(allow_par = TRUE, cores = 2)
    )
    expect_equal(drop_time(fc_par), drop_time(fc))

    # With h the regressor is unknown, so the model fails and is reported
    expect_warning(
        fc_h <- fc_nested_forecast(refit_tbl, h = 2),
        "errors during forecasting"
    )
    expect_equal(nrow(attr(fc_h, "error_tbl")), 2)
})

test_that("P1-5: nested fits do not use up the constant regressor message", {

    # rlang shows this message at most once every 8 hours. Start as a
    # session in which it has not been shown, and restore the state after.
    freq_env <- get0("message_freq_env", envir = asNamespace("rlang"), inherits = FALSE)
    skip_if(!is.environment(freq_env), "rlang keeps its message frequency state elsewhere")
    old_sentinel <- get0("fcflow_no_xregs", envir = freq_env, inherits = FALSE)
    if (!is.null(old_sentinel)) rm("fcflow_no_xregs", envir = freq_env)
    withr::defer({
        if (is.null(old_sentinel)) {
            if (exists("fcflow_no_xregs", envir = freq_env, inherits = FALSE)) {
                rm("fcflow_no_xregs", envir = freq_env)
            }
        } else {
            assign("fcflow_no_xregs", old_sentinel, envir = freq_env)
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

    nested_fit <- fc_nested_fit(nested_data, wflw_const)
    expect_equal(nrow(extract_nested_error_report(nested_fit)), 0)
    fc_nested_refit(nested_fit)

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
    old_sentinel <- get0("fcflow_pooled_mase", envir = freq_env, inherits = FALSE)
    if (!is.null(old_sentinel)) rm("fcflow_pooled_mase", envir = freq_env)
    withr::defer({
        if (is.null(old_sentinel)) {
            if (exists("fcflow_pooled_mase", envir = freq_env, inherits = FALSE)) {
                rm("fcflow_pooled_mase", envir = freq_env)
            }
        } else {
            assign("fcflow_pooled_mase", old_sentinel, envir = freq_env)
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

    nested_fit <- fc_nested_fit(nested_data, wflw_lm)
    expect_equal(nrow(extract_nested_error_report(nested_fit)), 0)
    expect_false(anyNA(extract_nested_test_accuracy(nested_fit)$mase))

    # The user's own global model on the panel, calibrated without an id,
    # still gets the warning
    panel_train <- dplyr::filter(panel, date <  as.Date("2020-07-05"))
    panel_test  <- dplyr::filter(panel, date >= as.Date("2020-07-05"))
    fit_global  <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ date + id + grp, data = panel_train)
    calib_global <- fc_table(fit_global) %>%
        fc_calibrate(panel_test)

    expect_warning(fc_accuracy(calib_global), "pools them")
})


# P1-31: METRIC DIRECTION IN SELECT BEST ----

test_that("P1-31: fc_nested_select_best() follows the metric's direction", {

    skip_on_cran()

    nested_data <- make_nested_p1()
    train       <- extract_nested_train_split(nested_data)

    fit_tbl <- fc_nested_fit(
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

    best_tbl <- fc_nested_select_best(fit_tbl, metric = "rsq")
    expect_equal(extract_nested_best_model_report(best_tbl)$.model_id, highest_rsq)

    # An explicit value that agrees gives the same result without a warning
    expect_silent(
        best_max <- fc_nested_select_best(fit_tbl, metric = "rsq", minimize = FALSE)
    )
    expect_equal(extract_nested_best_model_report(best_max)$.model_id, highest_rsq)

    # One that contradicts the metric is used with a warning
    expect_warning(
        best_min <- fc_nested_select_best(fit_tbl, metric = "rsq", minimize = TRUE),
        "contradicts"
    )
    expect_equal(extract_nested_best_model_report(best_min)$.model_id, pick(min))

    expect_error(fc_nested_select_best(fit_tbl, minimize = NA), "minimize")
    expect_error(fc_nested_select_best(fit_tbl, minimize = c(TRUE, FALSE)), "minimize")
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

test_that("P1-46: fc_nested_forecast() explains a missing fit_column", {

    # Objects without the attribute used to fail with "argument is of length zero"
    expect_error(
        fc_nested_forecast(tibble::tibble(x = 1)),
        "must be trained on `.actual_data`",
        fixed = TRUE
    )
})

test_that("P1-46: fc_nested_fit() accepts a list subclass as model_list", {

    nested_data <- make_nested_p1(ids = c("a", "b"))
    wflw        <- lm_workflow_p1(extract_nested_train_split(nested_data))

    # A single workflow is still rejected
    expect_error(fc_nested_fit(nested_data, model_list = wflw), "must be a list")

    skip_on_cran()

    # class(model_list)[1] == "list" rejected list subclasses
    model_list <- structure(list(wflw), class = c("workflow_list", "list"))
    fit_tbl    <- fc_nested_fit(nested_data, model_list = model_list)

    expect_equal(
        extract_nested_test_accuracy(fit_tbl),
        extract_nested_test_accuracy(fc_nested_fit(nested_data, model_list = list(wflw)))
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

    fit_ref <- fc_nested_fit(nested_data, wflw)

    # A column in front of the id used to become the id of every log
    moved     <- dplyr::mutate(nested_data, batch = 1L, .before = 1)
    fit_moved <- fc_nested_fit(moved, wflw)

    expect_equal(attr(fit_moved, "id"), "id")
    expect_equal(names(fit_moved)[[1]], "id")
    expect_equal(extract_nested_test_accuracy(fit_moved), extract_nested_test_accuracy(fit_ref))
    expect_equal(
        drop_time(extract_nested_test_forecast(fit_moved)),
        drop_time(extract_nested_test_forecast(fit_ref))
    )

    # The extractor used to keep column 1 only, losing the id
    mdl_tbl <- fit_ref %>%
        dplyr::relocate(.model_tables, .before = 1) %>%
        extract_nested_fc_table(.row_id = 2)
    expect_equal(mdl_tbl$id, "b")

    # Nested data from older versions has no attribute: the first column is the id
    old_data <- nested_data
    attr(old_data, "id") <- NULL
    fit_old <- fc_nested_fit(old_data, wflw)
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
        fc_nested_fit(dplyr::relocate(nested_data, .actual_data), wflw),
        "Column `.actual_data` cannot be used as the nested id"
    )
    expect_error(
        extract_nested_fc_table(dplyr::relocate(nested_data, .splits)),
        "Column `.splits` cannot be used as the nested id"
    )

    # A repeated id
    expect_error(
        fc_nested_fit(dplyr::bind_rows(nested_data, nested_data[1, ]), wflw),
        "Column `id` cannot be used as the nested id"
    )
})
