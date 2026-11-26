# Scenarios for snapshot.R. Each scenario is a function that records its
# user-facing outputs with rec(name, expr, keep). Model fits are recorded with
# keep = NULL (only their warnings, messages and errors are kept). snapshot.R
# runs each scenario in a fresh R process with tidymodels and timetk attached
# and the tree loaded with pkgload::load_all(); .H$pkg holds the package name.
#
# Scenario names are the RDS file names. Keep them stable: compare.R matches
# files by name. The edge-case matrices are in matrices.R.
#
# SCENARIO_PACKAGE names the package whose function names these files use.
# snapshot.R converts the files with the rename script when the tree is
# another package; the rename rewrites this line too.

SCENARIO_PACKAGE <- "modeltime"

# ---------------------------------------------------------------------------
# Shared data and models
# ---------------------------------------------------------------------------

m750_data <- function() {
    timetk::m4_monthly %>% dplyr::filter(id == "M750")
}

m750_parts <- function() {
    m750   <- m750_data()
    splits <- rsample::initial_time_split(m750, prop = 0.9)
    list(data = m750, train = rsample::training(splits), test = rsample::testing(splits))
}

walmart_data <- function() {
    timetk::walmart_sales_weekly %>%
        dplyr::select(id, date = Date, value = Weekly_Sales) %>%
        dplyr::mutate(id = droplevels(id))
}

# Linear workflow with a time series signature recipe (single series)
wflw_lm_signature <- function(train) {
    # Month dummies from the signature plus a trend
    rec_spec <- recipes::recipe(value ~ date, data = train) %>%
        timetk::step_timeseries_signature(date) %>%
        recipes::step_rm(dplyr::starts_with("date_"), -date_month.lbl) %>%
        recipes::step_unorder(date_month.lbl) %>%
        recipes::step_dummy(recipes::all_nominal_predictors()) %>%
        recipes::step_mutate(trend = as.numeric(date)) %>%
        recipes::step_rm(date)
    workflows::workflow() %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        workflows::add_recipe(rec_spec)
}

# xgboost workflow, single thread
wflw_xgb_signature <- function(train, trees = 15) {
    rec_spec <- recipes::recipe(value ~ ., data = train) %>%
        timetk::step_timeseries_signature(date) %>%
        recipes::step_rm(date) %>%
        recipes::step_zv(recipes::all_predictors()) %>%
        recipes::step_dummy(recipes::all_nominal_predictors(), one_hot = TRUE)
    workflows::workflow() %>%
        workflows::add_model(
            parsnip::boost_tree("regression", trees = trees) %>%
                parsnip::set_engine("xgboost", nthread = 1)
        ) %>%
        workflows::add_recipe(rec_spec)
}

# The single-series models of scenarios 1 and 7, each fit recorded as a step
fit_single_models <- function(train, prefix = "fit_") {
    fits <- list()
    set.seed(123)
    fits$arima <- rec(paste0(prefix, "arima"), keep = NULL,
        arima_reg() %>% parsnip::set_engine("auto_arima") %>% fit(value ~ date, data = train))
    set.seed(123)
    fits$ets <- rec(paste0(prefix, "ets"), keep = NULL,
        exp_smoothing() %>% parsnip::set_engine("ets") %>% fit(value ~ date, data = train))
    set.seed(123)
    fits$prophet <- rec(paste0(prefix, "prophet"), keep = NULL,
        prophet_reg() %>% parsnip::set_engine("prophet") %>% fit(value ~ date, data = train))
    set.seed(123)
    fits$lm <- rec(paste0(prefix, "lm_workflow"), keep = NULL,
        wflw_lm_signature(train) %>% fit(train))
    set.seed(123)
    fits$snaive <- rec(paste0(prefix, "snaive"), keep = NULL,
        naive_reg(seasonal_period = 12) %>% parsnip::set_engine("snaive") %>% fit(value ~ date, data = train))
    set.seed(123)
    fits$window <- rec(paste0(prefix, "window"), keep = NULL,
        window_reg(window_size = 12) %>%
            parsnip::set_engine("window_function", window_function = median, na.rm = TRUE) %>%
            fit(value ~ date, data = train))
    fits
}

# Columns only: no extra attributes or subclasses
plain_tibble <- function(x) {
    tibble::as_tibble(stats::setNames(lapply(seq_along(x), function(i) .subset2(x, i)), names(x)))
}

as_model_table <- function(fits) {
    do.call(modeltime_table, unname(Filter(Negate(is.null), fits)))
}

# gt and reactable accuracy tables: keep their data, not the widgets' internals
accuracy_tables <- function(acc, prefix) {
    rec(paste0(prefix, "_gt"), {
        t <- table_modeltime_accuracy(acc, .interactive = FALSE, id = "harness")
        list(data = t[["_data"]], heading = t[["_heading"]],
             html = as.character(gt::as_raw_html(t, inline_css = FALSE)))
    })
    rec(paste0(prefix, "_reactable"), {
        t <- table_modeltime_accuracy(acc)
        list(class = class(t), x = t$x)
    })
}

# ---------------------------------------------------------------------------
# 1. Single series
# ---------------------------------------------------------------------------

scen_single_series <- function() {
    p <- m750_parts()
    fits <- fit_single_models(p$train)

    tbl   <- rec("table", as_model_table(fits))
    calib <- rec("calibrate", modeltime_calibrate(tbl, new_data = p$test))
    rec("calibrate_quiet_false", modeltime_calibrate(tbl, new_data = p$test, quiet = FALSE))

    acc <- rec("accuracy_default", modeltime_accuracy(calib))
    rec("accuracy_custom_metrics", modeltime_accuracy(
        calib,
        metric_set = yardstick::metric_set(yardstick::mae, yardstick::rmse, yardstick::rsq)
    ))
    rec("accuracy_extended_metrics", modeltime_accuracy(calib, metric_set = extended_forecast_accuracy_metric_set()))
    rec("accuracy_new_data", modeltime_accuracy(calib, new_data = p$test))
    accuracy_tables(acc, "accuracy_table")

    resid <- rec("residuals", modeltime_residuals(calib))
    rec("residuals_test", modeltime_residuals_test(resid))

    rec("forecast_test_keep_data", modeltime_forecast(
        calib, new_data = p$test, actual_data = p$data, keep_data = TRUE
    ))
    rec("forecast_test_conformal_split", modeltime_forecast(
        calib, new_data = p$test, actual_data = p$data, conf_method = "conformal_split"
    ))
    rec("forecast_test_conf80_arranged", modeltime_forecast(
        calib, new_data = p$test, conf_interval = 0.80, arrange_index = TRUE
    ))
    rec("forecast_calibration_data", modeltime_forecast(calib))

    set.seed(123)
    refit <- rec("refit", modeltime_refit(calib, data = p$data))
    rec("forecast_refit_h_default", modeltime_forecast(refit, h = "3 years", actual_data = p$data))
    rec("forecast_refit_h_split", modeltime_forecast(
        refit, h = 12, actual_data = p$data, conf_method = "conformal_split"
    ))
    rec("forecast_refit_h_keep_data", modeltime_forecast(refit, h = 6, keep_data = TRUE))
    rec("accuracy_after_refit", modeltime_accuracy(refit))

    rec("summarize_accuracy_metrics", {
        resid %>%
            dplyr::group_by(.model_id) %>%
            summarize_accuracy_metrics(truth = .actual, estimate = .prediction,
                                       metric_set = default_forecast_accuracy_metric_set())
    })

    # Transformed outcomes: the actual values are transformed like the outcome
    set.seed(123)
    fit_lm_log <- rec("fit_lm_log_outcome", keep = NULL,
        parsnip::linear_reg() %>% parsnip::set_engine("lm") %>%
            fit(log(value) ~ as.numeric(date) + lubridate::month(date, label = TRUE), data = p$train))
    fit_ets_log <- rec("fit_ets_log_outcome", keep = NULL,
        exp_smoothing() %>% parsnip::set_engine("ets") %>% fit(log(value) ~ date, data = p$train))
    log_tbl   <- rec("log_table", modeltime_table(fit_lm_log, fit_ets_log))
    log_calib <- rec("log_calibrate", modeltime_calibrate(log_tbl, new_data = p$test))
    rec("log_accuracy", modeltime_accuracy(log_calib))
    rec("log_forecast_test", modeltime_forecast(log_calib, new_data = p$test, actual_data = p$data, keep_data = TRUE))
    set.seed(123)
    log_refit <- rec("log_refit", modeltime_refit(log_calib, data = p$data))
    rec("log_forecast_refit_h", modeltime_forecast(log_refit, h = 12, actual_data = p$data))
}

# ---------------------------------------------------------------------------
# 2. Panel data
# ---------------------------------------------------------------------------

scen_panel <- function() {
    data   <- walmart_data()
    splits <- rec("split", keep = NULL,
        timetk::time_series_split(data, date_var = date, assess = "3 months", cumulative = TRUE))
    train  <- rsample::training(splits)
    test   <- rsample::testing(splits) %>% dplyr::arrange(id, date)

    set.seed(123)
    fit_lm <- rec("fit_lm_workflow", keep = NULL, {
        rec_spec <- recipes::recipe(value ~ ., data = train) %>%
            timetk::step_timeseries_signature(date) %>%
            recipes::step_rm(dplyr::matches("(.iso$)|(.xts$)|(day)|(hour)|(minute)|(second)|(am.pm)|(week)|(month)|(quarter)|(half)")) %>%
            recipes::step_rm(date) %>%
            recipes::step_zv(recipes::all_predictors()) %>%
            recipes::step_dummy(recipes::all_nominal_predictors())
        workflows::workflow() %>%
            workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
            workflows::add_recipe(rec_spec) %>%
            fit(train)
    })
    set.seed(123)
    fit_xgb <- rec("fit_xgb_workflow", keep = NULL, wflw_xgb_signature(train) %>% fit(train))
    set.seed(123)
    fit_snaive <- rec("fit_snaive_grouped", keep = NULL,
        naive_reg(id = "id", seasonal_period = 52) %>% parsnip::set_engine("snaive") %>%
            fit(value ~ date + id, data = train))
    set.seed(123)
    fit_window <- rec("fit_window_grouped", keep = NULL,
        window_reg(id = "id", window_size = 8) %>%
            parsnip::set_engine("window_function", window_function = mean, na.rm = TRUE) %>%
            fit(value ~ date + id, data = train))

    # Grouped baselines trained without one id (its factor level stays)
    train_wo <- dplyr::filter(train, id != "1_95")
    set.seed(123)
    fit_snaive_wo <- rec("fit_snaive_grouped_without_1_95", keep = NULL,
        naive_reg(id = "id", seasonal_period = 52) %>% parsnip::set_engine("snaive") %>%
            fit(value ~ date + id, data = train_wo))
    fit_window_wo <- rec("fit_window_grouped_without_1_95", keep = NULL,
        window_reg(id = "id", window_size = 8) %>%
            parsnip::set_engine("window_function", window_function = mean, na.rm = TRUE) %>%
            fit(value ~ date + id, data = train_wo))

    tbl <- rec("table", modeltime_table(fit_lm, fit_xgb, fit_snaive, fit_window))

    calib_global <- rec("calibrate_global", modeltime_calibrate(tbl, new_data = test))
    calib_id     <- rec("calibrate_by_id", modeltime_calibrate(tbl, new_data = test, id = "id"))

    rec("accuracy_global", modeltime_accuracy(calib_global))
    rec("accuracy_by_id_false", modeltime_accuracy(calib_id, acc_by_id = FALSE))
    acc_id <- rec("accuracy_by_id_true", modeltime_accuracy(calib_id, acc_by_id = TRUE))
    rec("accuracy_by_id_custom_metrics", modeltime_accuracy(
        calib_id, acc_by_id = TRUE,
        metric_set = yardstick::metric_set(yardstick::mae, yardstick::rmse)
    ))
    accuracy_tables(dplyr::group_by(acc_id, id), "accuracy_table_by_id")

    rec("forecast_global_keep_data", modeltime_forecast(
        calib_global, new_data = test, actual_data = data, keep_data = TRUE
    ))
    rec("forecast_global_calib_by_id", modeltime_forecast(
        calib_id, new_data = test, actual_data = data, conf_by_id = FALSE
    ))
    rec("forecast_conf_by_id", modeltime_forecast(
        calib_id, new_data = test, actual_data = data, conf_by_id = TRUE
    ))
    rec("forecast_conf_by_id_split", modeltime_forecast(
        calib_id, new_data = test, conf_by_id = TRUE, conf_method = "conformal_split"
    ))
    rec("forecast_conf_by_id_desc_order", modeltime_forecast(
        calib_id, new_data = dplyr::arrange(test, dplyr::desc(date), id),
        conf_by_id = TRUE, keep_data = TRUE, arrange_index = TRUE
    ))

    resid_global <- rec("residuals_global", modeltime_residuals(calib_global))
    resid_id     <- rec("residuals_by_id", modeltime_residuals(calib_id))
    rec("residuals_test_global", modeltime_residuals_test(resid_global))
    rec("residuals_test_by_id", modeltime_residuals_test(resid_id))

    # Grouped snaive and window predictions (P2-6), several row orders
    future <- data %>%
        dplyr::group_by(id) %>%
        timetk::future_frame(date, .length_out = 60) %>%
        dplyr::ungroup()
    for (nm in c("snaive", "window")) {
        f <- if (nm == "snaive") fit_snaive else fit_window
        rec(paste0("predict_", nm, "_test"), predict(f, new_data = test))
        rec(paste0("predict_", nm, "_test_desc"), predict(f, new_data = dplyr::arrange(test, dplyr::desc(date))))
        rec(paste0("predict_", nm, "_future_60"), predict(f, new_data = future))
        rec(paste0("predict_", nm, "_future_shuffled"), {
            set.seed(42)
            predict(f, new_data = future[sample(nrow(future)), ])
        })
        rec(paste0("predict_", nm, "_unknown_id"), predict(
            f, new_data = dplyr::mutate(utils::head(test, 3), id = factor("unknown"))
        ))
        rec(paste0("predict_", nm, "_uneven_horizons"), predict(
            f, new_data = dplyr::filter(future, as.integer(id) %% 2 == 0 | date <= min(date) + 21)
        ))
        f_wo <- if (nm == "snaive") fit_snaive_wo else fit_window_wo
        rec(paste0("predict_", nm, "_id_not_in_training"), predict(f_wo, new_data = test))
    }
    rec("forecast_grouped_id_not_in_training", modeltime_table(fit_snaive_wo, fit_window_wo) %>%
        modeltime_calibrate(new_data = test, id = "id") %>%
        modeltime_forecast(new_data = test, conf_by_id = TRUE))

    set.seed(123)
    refit <- rec("refit", modeltime_refit(calib_id, data = data))
    rec("forecast_refit_future_conf_by_id", modeltime_forecast(
        refit, new_data = dplyr::filter(future, date <= min(date) + 7 * 11),
        actual_data = data, conf_by_id = TRUE
    ))
}

# ---------------------------------------------------------------------------
# 3. Failures, zero rows, no calibration, missing actuals
# ---------------------------------------------------------------------------

scen_failures <- function() {
    p <- m750_parts()
    add_x <- function(d) dplyr::mutate(d, x1 = as.numeric(date) %% 7)
    train_x <- add_x(p$train)
    test_x  <- add_x(p$test)

    set.seed(123)
    fit_ets  <- rec("fit_ets", keep = NULL,
        exp_smoothing() %>% parsnip::set_engine("ets") %>% fit(value ~ date, data = p$train))
    fit_lm_x <- rec("fit_lm_xreg", keep = NULL,
        parsnip::linear_reg() %>% parsnip::set_engine("lm") %>% fit(value ~ x1 + as.numeric(date), data = train_x))
    fit_wflw_x <- rec("fit_workflow_xreg", keep = NULL,
        workflows::workflow() %>%
            workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
            workflows::add_recipe(recipes::recipe(value ~ date + x1, data = train_x) %>%
                                      recipes::step_mutate(trend = as.numeric(date)) %>%
                                      recipes::step_rm(date)) %>%
            fit(train_x))

    tbl   <- rec("table", modeltime_table(fit_ets, fit_lm_x, fit_wflw_x))
    calib <- rec("calibrate_all_ok", modeltime_calibrate(tbl, new_data = test_x))

    # Some models fail to predict (new_data lacks x1)
    rec("forecast_some_fail", modeltime_forecast(calib, new_data = p$test, actual_data = p$data))
    rec("forecast_some_fail_keep_data", modeltime_forecast(calib, new_data = p$test, keep_data = TRUE))
    rec("forecast_some_fail_conf_split", modeltime_forecast(
        calib, new_data = p$test, conf_method = "conformal_split"
    ))
    calib_part <- rec("calibrate_some_fail", modeltime_calibrate(tbl, new_data = p$test))
    rec("calibrate_some_fail_quiet_false", modeltime_calibrate(tbl, new_data = p$test, quiet = FALSE))
    rec("accuracy_some_failed_calibration", modeltime_accuracy(calib_part))
    rec("forecast_some_failed_calibration", modeltime_forecast(calib_part, new_data = test_x, actual_data = p$data))
    rec("residuals_some_failed_calibration", modeltime_residuals(calib_part))

    # Every model fails
    tbl_bad   <- rec("table_all_xreg", modeltime_table(fit_lm_x, fit_wflw_x))
    calib_bad <- rec("calibrate_all_xreg", modeltime_calibrate(tbl_bad, new_data = test_x))
    rec("forecast_all_fail", modeltime_forecast(calib_bad, new_data = p$test, actual_data = p$data))
    rec("forecast_all_fail_no_actual", modeltime_forecast(calib_bad, new_data = p$test))
    rec("forecast_all_fail_uncalibrated", modeltime_forecast(tbl_bad, new_data = p$test))
    rec("calibrate_all_fail", modeltime_calibrate(tbl_bad, new_data = p$test))

    # Zero-row new_data
    rec("forecast_zero_rows", modeltime_forecast(calib, new_data = test_x[0, ]))
    rec("forecast_zero_rows_actual", modeltime_forecast(calib, new_data = test_x[0, ], actual_data = p$data))
    rec("forecast_zero_rows_keep_data", modeltime_forecast(calib, new_data = test_x[0, ], keep_data = TRUE))
    rec("forecast_zero_rows_uncalibrated", modeltime_forecast(tbl, new_data = test_x[0, ]))

    # Uncalibrated table
    rec("forecast_uncalibrated", modeltime_forecast(tbl, new_data = test_x, actual_data = add_x(p$data)))
    rec("forecast_uncalibrated_keep_data", modeltime_forecast(tbl, new_data = test_x, keep_data = TRUE))
    rec("forecast_uncalibrated_h", modeltime_forecast(modeltime_table(fit_ets), h = 12, actual_data = p$data))

    # Missing actual values in the calibration data
    test_na <- test_x
    test_na$value[c(3, 10, 11)] <- NA
    calib_na <- rec("calibrate_with_na", modeltime_calibrate(tbl, new_data = test_na))
    rec("accuracy_with_na", modeltime_accuracy(calib_na))
    rec("forecast_with_na_default", modeltime_forecast(calib_na, new_data = test_x))
    rec("forecast_with_na_split", modeltime_forecast(calib_na, new_data = test_x, conf_method = "conformal_split"))

    # Input errors
    rec("error_new_data_and_h", modeltime_forecast(calib, new_data = test_x, h = 12))
    rec("error_bad_conf_interval", modeltime_forecast(calib, new_data = test_x, conf_interval = 95))
    rec("error_duplicate_model_id", modeltime_forecast(
        dplyr::mutate(calib, .model_id = 1L), new_data = test_x
    ))
}

# ---------------------------------------------------------------------------
# 4. Custom model class (stand-in for modeltime.ensemble)
# ---------------------------------------------------------------------------

# A mean ensemble: forecasts its own modeltime table and averages the models
harness_ens_forecast <- function(object, calibration_data, new_data = NULL, h = NULL, actual_data = NULL,
                                 bind_actual = TRUE, keep_data = FALSE, arrange_index = FALSE, ...) {
    if (missing(calibration_data)) calibration_data <- NULL
    if (is.null(new_data) && !is.null(h)) {
        base <- if (is.data.frame(calibration_data)) calibration_data else actual_data
        new_data <- timetk::future_frame(base, .date_var = date, .length_out = h)
    }
    if (is.null(new_data)) {
        new_data <- if (is.data.frame(calibration_data)) calibration_data else actual_data
    }

    fc <- modeltime_forecast(
        object$model_tbl,
        new_data      = new_data,
        actual_data   = if (bind_actual) actual_data else NULL,
        conf_interval = NULL
    )

    preds <- fc[fc$.key == "prediction", ]
    ids   <- unique(preds$.model_id)
    vals  <- lapply(ids, function(i) preds$.value[preds$.model_id == i])
    pred_tbl <- tibble::tibble(
        .key   = "prediction",
        .index = preds$.index[preds$.model_id == ids[1]],
        .value = Reduce(`+`, vals) / length(vals)
    )
    act <- fc[fc$.key == "actual", ]
    act_tbl <- tibble::tibble(.key = rep("actual", nrow(act)), .index = act$.index, .value = act$.value)

    if (keep_data) {
        act_tbl  <- if (nrow(act_tbl) > 0) dplyr::bind_cols(act_tbl, actual_data) else NULL
        pred_tbl <- dplyr::bind_cols(pred_tbl, new_data)
    }
    ret <- dplyr::bind_rows(act_tbl, pred_tbl)
    ret$.key <- factor(ret$.key, levels = c("actual", "prediction"))
    if (arrange_index) ret <- dplyr::arrange(ret, .key, .index)
    ret
}

harness_ens_refit <- function(object, data, ..., control = NULL) {
    object$model_tbl <- modeltime_refit(object$model_tbl, data = data)
    object
}

harness_ens_description <- function(object, indicate_training = FALSE, upper_case = TRUE) {
    paste0("HARNESS ENSEMBLE (MEAN): ", nrow(object$model_tbl), " MODELS")
}

scen_custom_class <- function() {
    ns <- asNamespace(.H$pkg)
    registerS3method("mdl_time_forecast", "harness_ens", harness_ens_forecast, envir = ns)
    registerS3method("mdl_time_refit", "harness_ens", harness_ens_refit, envir = ns)
    registerS3method("get_model_description", "harness_ens", harness_ens_description, envir = ns)

    p <- m750_parts()
    set.seed(123)
    fit_ets <- rec("fit_ets", keep = NULL,
        exp_smoothing() %>% parsnip::set_engine("ets") %>% fit(value ~ date, data = p$train))
    fit_lm  <- rec("fit_lm_workflow", keep = NULL, wflw_lm_signature(p$train) %>% fit(p$train))
    fit_snaive <- rec("fit_snaive", keep = NULL,
        naive_reg(seasonal_period = 12) %>% parsnip::set_engine("snaive") %>% fit(value ~ date, data = p$train))

    ens <- rec("ensemble_object", keep = NULL, {
        structure(list(model_tbl = modeltime_table(fit_ets, fit_lm), n_models = 2L),
                  class = c("harness_ens", "mdl_time_ensemble"))
    })

    tbl   <- rec("table", modeltime_table(ens, fit_snaive))
    calib <- rec("calibrate", modeltime_calibrate(tbl, new_data = p$test))
    rec("accuracy", modeltime_accuracy(calib))
    rec("residuals", modeltime_residuals(calib))
    rec("forecast_test", modeltime_forecast(calib, new_data = p$test, actual_data = p$data))
    rec("forecast_test_keep_data", modeltime_forecast(calib, new_data = p$test, actual_data = p$data, keep_data = TRUE))
    rec("forecast_test_split", modeltime_forecast(calib, new_data = p$test, conf_method = "conformal_split"))
    rec("forecast_uncalibrated", modeltime_forecast(tbl, new_data = p$test))

    set.seed(123)
    refit <- rec("refit", modeltime_refit(calib, data = p$data))
    rec("forecast_refit_h", modeltime_forecast(refit, h = 12, actual_data = p$data))
    rec("forecast_refit_h_keep_data", modeltime_forecast(refit, h = 12, keep_data = TRUE))
}

# ---------------------------------------------------------------------------
# 5. Nested forecasting, sequential and parallel
# ---------------------------------------------------------------------------

scen_nested <- function(par) {
    ctrl <- if (par) list(allow_par = TRUE, cores = 2) else list()

    data <- walmart_data()
    data <- dplyr::bind_rows(
        dplyr::filter(data, id %in% c("1_1", "1_3", "1_8")),
        # Too short for the test split: its split fails and is logged
        dplyr::filter(data, id == "1_13") %>% dplyr::slice_tail(n = 10)
    )

    nested_data <- rec("nested_data", {
        data %>%
            extend_timeseries(.id_var = id, .date_var = date, .length_future = 13) %>%
            nest_timeseries(.id_var = id, .length_future = 13) %>%
            split_nested_timeseries(.length_test = 13)
    })

    train1 <- extract_nested_train_split(nested_data)
    wflw_xgb <- wflw_xgb_signature(train1, trees = 20)
    wflw_prophet <- workflows::workflow() %>%
        workflows::add_model(prophet_reg(seasonality_yearly = TRUE) %>% parsnip::set_engine("prophet")) %>%
        workflows::add_recipe(recipes::recipe(value ~ date, data = train1))
    # xgboost cannot use a date column: fails for every id
    wflw_bad <- workflows::workflow() %>%
        workflows::add_model(parsnip::boost_tree("regression") %>% parsnip::set_engine("xgboost", nthread = 1)) %>%
        workflows::add_recipe(recipes::recipe(value ~ ., data = train1))

    set.seed(123)
    nfit <- rec("nested_fit", modeltime_nested_fit(
        nested_data, wflw_xgb, wflw_prophet, wflw_bad,
        control = do.call(control_nested_fit, ctrl)
    ))
    rec("fit_test_accuracy", extract_nested_test_accuracy(nfit))
    rec("fit_test_forecast", extract_nested_test_forecast(nfit))
    rec("fit_test_forecast_no_actual", extract_nested_test_forecast(nfit, .include_actual = FALSE, .id_subset = "1_3"))
    rec("fit_error_report", extract_nested_error_report(nfit))
    rec("fit_modeltime_table_1", extract_nested_modeltime_table(nfit, 1))

    best <- rec("select_best", modeltime_nested_select_best(nfit, metric = "rmse"))
    rec("best_model_report", extract_nested_best_model_report(best))
    rec("best_test_forecast", extract_nested_test_forecast(best))
    rec("select_best_rsq", modeltime_nested_select_best(nfit, metric = "rsq", filter_test_forecasts = FALSE))

    set.seed(123)
    nrefit <- rec("nested_refit", modeltime_nested_refit(best, control = do.call(control_nested_refit, ctrl)))
    rec("refit_future_forecast", extract_nested_future_forecast(nrefit))
    rec("refit_error_report", extract_nested_error_report(nrefit))
    rec("refit_best_model_report", extract_nested_best_model_report(nrefit))

    set.seed(123)
    rec("nested_forecast_future_data", modeltime_nested_forecast(
        nrefit, control = do.call(control_nested_forecast, ctrl)
    ))
    set.seed(123)
    rec("nested_forecast_h_split", modeltime_nested_forecast(
        nrefit, h = 8, include_actual = FALSE, conf_method = "conformal_split",
        control = do.call(control_nested_forecast, ctrl)
    ))
}

# ---------------------------------------------------------------------------
# 6. Recursive models
# ---------------------------------------------------------------------------

scen_recursive <- function() {
    horizon <- 12

    # Single series, lag recipe
    m750 <- m750_data()
    m750_ext <- m750 %>%
        dplyr::group_by(id) %>%
        timetk::future_frame(date, .length_out = horizon, .bind_data = TRUE) %>%
        dplyr::ungroup()
    recipe_lag <- recipes::recipe(value ~ date, data = m750_ext) %>%
        recipes::step_lag(value, lag = 1:horizon)
    lagged <- recipe_lag %>% recipes::prep() %>% recipes::juice()
    full   <- tidyr::drop_na(lagged)
    future <- dplyr::filter(lagged, is.na(value))
    n      <- nrow(full)
    train  <- full[seq_len(n - 24), ]
    test   <- full[(n - 23):n, ]

    set.seed(123)
    fit_rec <- rec("fit_single_model_fit", keep = NULL,
        parsnip::linear_reg() %>% parsnip::set_engine("lm") %>% fit(value ~ ., data = train) %>%
            recursive(transform = recipe_lag, train_tail = utils::tail(train, horizon)))
    fit_rec_wflw <- rec("fit_single_workflow", keep = NULL,
        workflows::workflow() %>%
            workflows::add_recipe(recipes::recipe(value ~ ., data = train)) %>%
            workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
            fit(train) %>%
            recursive(transform = recipe_lag, train_tail = utils::tail(train, horizon)))

    tbl   <- rec("single_table", modeltime_table(fit_rec, fit_rec_wflw))
    calib <- rec("single_calibrate", modeltime_calibrate(tbl, new_data = test))
    rec("single_accuracy", modeltime_accuracy(calib))
    rec("single_forecast_test", modeltime_forecast(calib, new_data = test, actual_data = full, keep_data = TRUE))
    set.seed(123)
    refit <- rec("single_refit", modeltime_refit(calib, data = full))
    rec("single_forecast_future", modeltime_forecast(refit, new_data = future, actual_data = full))

    # Panel, grouped lag transform function (recursive() does not accept a
    # recipe for panel data)
    m4 <- timetk::m4_monthly %>%
        dplyr::arrange(dplyr::desc(id), date) %>%
        dplyr::mutate(id = forcats::as_factor(as.character(id)))
    m4_ext <- m4 %>%
        dplyr::group_by(id) %>%
        timetk::future_frame(date, .length_out = horizon, .bind_data = TRUE) %>%
        dplyr::ungroup()
    lag_grouped <- function(data) {
        data %>%
            dplyr::group_by(id) %>%
            timetk::tk_augment_lags(value, .lags = 1:12) %>%
            dplyr::ungroup()
    }
    m4_lags  <- lag_grouped(m4_ext)
    p_full   <- tidyr::drop_na(m4_lags)
    p_future <- dplyr::filter(m4_lags, is.na(value))
    p_train  <- p_full %>% dplyr::group_by(id) %>% dplyr::slice_head(n = -horizon) %>% dplyr::ungroup()
    p_test   <- p_full %>% dplyr::group_by(id) %>% dplyr::slice_tail(n = horizon) %>% dplyr::ungroup()

    set.seed(123)
    fit_p <- rec("fit_panel_model_fit", keep = NULL,
        parsnip::linear_reg() %>% parsnip::set_engine("lm") %>% fit(value ~ ., data = p_train) %>%
            recursive(id = "id", transform = lag_grouped, train_tail = panel_tail(p_train, id, horizon)))
    fit_p_wflw <- rec("fit_panel_workflow", keep = NULL,
        workflows::workflow() %>%
            workflows::add_recipe(recipes::recipe(value ~ ., data = p_train)) %>%
            workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
            fit(p_train) %>%
            recursive(id = "id", transform = lag_grouped, train_tail = panel_tail(p_train, id, horizon)))

    p_tbl   <- rec("panel_table", modeltime_table(fit_p, fit_p_wflw))
    p_calib <- rec("panel_calibrate", modeltime_calibrate(p_tbl, new_data = p_test, id = "id"))
    rec("panel_accuracy_by_id", modeltime_accuracy(p_calib, acc_by_id = TRUE))
    rec("panel_forecast_test", modeltime_forecast(
        p_calib, new_data = p_test, actual_data = p_full, conf_by_id = TRUE
    ))
    set.seed(123)
    p_refit <- rec("panel_refit", modeltime_refit(p_calib, data = p_full))
    rec("panel_forecast_future", modeltime_forecast(
        p_refit, new_data = p_future, actual_data = p_full, keep_data = TRUE, conf_by_id = TRUE
    ))
}

# ---------------------------------------------------------------------------
# 7. modeltime_refit(), sequential and parallel
# ---------------------------------------------------------------------------

scen_refit <- function(par) {
    p <- m750_parts()
    fits <- fit_single_models(p$train)
    set.seed(123)
    fits$xgb <- rec("fit_xgb_workflow", keep = NULL, {
        rec_spec <- recipes::recipe(value ~ date, data = p$train) %>%
            recipes::step_mutate(trend = as.numeric(date), month = as.integer(format(date, "%m"))) %>%
            recipes::step_rm(date)
        workflows::workflow() %>%
            workflows::add_model(parsnip::boost_tree("regression", trees = 20) %>%
                                     parsnip::set_engine("xgboost", nthread = 1)) %>%
            workflows::add_recipe(rec_spec) %>%
            fit(p$train)
    })
    tbl   <- rec("table", as_model_table(fits))
    calib <- rec("calibrate", modeltime_calibrate(tbl, new_data = p$test))
    ctrl  <- control_refit(allow_par = par, cores = if (par) 2 else 1)

    set.seed(123)
    refit <- rec("refit_calibrated", modeltime_refit(calib, data = p$data, control = ctrl))
    rec("forecast_refit_h", modeltime_forecast(refit, h = 12, actual_data = p$data))
    rec("accuracy_refit", modeltime_accuracy(refit))

    set.seed(123)
    refit_u <- rec("refit_uncalibrated", modeltime_refit(tbl, data = p$data, control = ctrl))
    rec("forecast_refit_uncalibrated", modeltime_forecast(
        refit_u, new_data = timetk::future_frame(p$data, date, .length_out = 12), actual_data = p$data
    ))
}

# ---------------------------------------------------------------------------
# 8. modeltime_fit_workflowset()
# ---------------------------------------------------------------------------

scen_workflowset <- function() {
    p <- m750_parts()
    wfset <- workflowsets::workflow_set(
        preproc = list(
            base  = recipes::recipe(value ~ date, data = p$train),
            trend = recipes::recipe(value ~ date, data = p$train) %>%
                recipes::step_mutate(trend = as.numeric(date))
        ),
        models = list(
            ets    = exp_smoothing() %>% parsnip::set_engine("ets"),
            lm     = parsnip::linear_reg() %>% parsnip::set_engine("lm"),
            snaive = naive_reg(seasonal_period = 12) %>% parsnip::set_engine("snaive")
        ),
        cross = TRUE
    )
    set.seed(123)
    tbl <- rec("fit_workflowset", modeltime_fit_workflowset(wfset, data = p$train,
                                                            control = control_fit_workflowset()))
    calib <- rec("calibrate", modeltime_calibrate(tbl, new_data = p$test))
    rec("accuracy", modeltime_accuracy(calib))
    rec("forecast_test", modeltime_forecast(calib, new_data = p$test, actual_data = p$data))
}


# ---------------------------------------------------------------------------
# 9. Fitted objects that P2-8 slims: predictions, also after saveRDS/readRDS
# ---------------------------------------------------------------------------

# The objects are fitted in these top-level functions, so that formulas and
# recipe steps capture a small frame (the function's arguments) whose parent is
# the global environment, as for a user working at the top level. Fitting
# inside the scenario function would make every object serialize the whole
# scenario frame, earlier fits included, and the sizes would be meaningless.

fo_add_x <- function(d) {
    dplyr::mutate(d, month = lubridate::month(date, label = TRUE), x1 = as.numeric(date) %% 7)
}

fo_recipe_lag <- function(data, horizon) {
    recipes::recipe(value ~ date, data = data) %>%
        recipes::step_lag(value, lag = 1:horizon)
}

fo_fitters <- list(
    arima_xreg = function(train) {
        arima_reg(seasonal_period = 12, non_seasonal_ar = 1, non_seasonal_differences = 1,
                  non_seasonal_ma = 1, seasonal_ar = 0, seasonal_differences = 0, seasonal_ma = 0) %>%
            parsnip::set_engine("arima") %>%
            fit(value ~ date + month + x1, data = train)
    },
    prophet_xreg = function(train) {
        prophet_reg() %>%
            parsnip::set_engine("prophet") %>%
            fit(value ~ date + month + x1, data = train)
    },
    recursive_model_fit = function(train, transform, horizon) {
        parsnip::linear_reg() %>%
            parsnip::set_engine("lm") %>%
            fit(value ~ ., data = train) %>%
            recursive(transform = transform, train_tail = utils::tail(train, horizon))
    },
    recursive_workflow = function(train, transform, horizon) {
        workflows::workflow() %>%
            workflows::add_recipe(recipes::recipe(value ~ ., data = train)) %>%
            workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
            fit(train) %>%
            recursive(transform = transform, train_tail = utils::tail(train, horizon))
    },
    arima_boost = function(train) {
        arima_boost(seasonal_period = 12, non_seasonal_ar = 1, non_seasonal_differences = 1,
                    non_seasonal_ma = 1, seasonal_ar = 0, seasonal_differences = 1, seasonal_ma = 1,
                    trees = 30, learn_rate = 0.1, min_n = 4, tree_depth = 4) %>%
            parsnip::set_engine("arima_xgboost", nthread = 1) %>%
            fit(value ~ date + as.numeric(date) + month, data = train)
    },
    auto_arima_boost = function(train) {
        arima_boost(seasonal_period = 12, trees = 30, learn_rate = 0.1, min_n = 4, tree_depth = 4) %>%
            parsnip::set_engine("auto_arima_xgboost", nthread = 1) %>%
            fit(value ~ date + as.numeric(date) + month, data = train)
    },
    adam = function(train) {
        adam_reg(seasonal_period = 12, non_seasonal_ar = 1, non_seasonal_differences = 1,
                 non_seasonal_ma = 1, seasonal_ar = 0, seasonal_differences = 1, seasonal_ma = 1) %>%
            parsnip::set_engine("adam") %>%
            fit(value ~ date, data = train)
    },
    auto_adam = function(train) {
        adam_reg(seasonal_period = 12) %>%
            parsnip::set_engine("auto_adam") %>%
            fit(value ~ date + x1, data = train)
    }
)

fo_nested_workflows <- function(train1) {
    list(
        lm = workflows::workflow() %>%
            workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
            workflows::add_recipe(recipes::recipe(value ~ date, data = train1) %>%
                                      recipes::step_mutate(date = as.numeric(date))),
        xgb = wflw_xgb_signature(train1, trees = 10)
    )
}

scen_fitted_objects <- function() {
    p <- m750_parts()
    train_x  <- fo_add_x(p$train)
    test_x   <- fo_add_x(p$test)
    data_x   <- fo_add_x(p$data)
    future_x <- fo_add_x(timetk::future_frame(p$data, date, .length_out = 12))
    future   <- timetk::future_frame(p$data, date, .length_out = 12)

    # Recursive data (single series, lag recipe)
    horizon  <- 12
    m750_ext <- p$data %>%
        dplyr::group_by(id) %>%
        timetk::future_frame(date, .length_out = horizon, .bind_data = TRUE) %>%
        dplyr::ungroup()
    recipe_lag <- fo_recipe_lag(m750_ext, horizon)
    lagged   <- recipe_lag %>% recipes::prep() %>% recipes::juice()
    r_full   <- tidyr::drop_na(lagged)
    r_future <- dplyr::filter(lagged, is.na(value))
    r_train  <- r_full[seq_len(nrow(r_full) - 24), ]
    r_test   <- r_full[(nrow(r_full) - 23):nrow(r_full), ]

    xreg_recipe <- function(f) f$fit$extras$xreg_recipe
    arima_call  <- function(f) f$fit$models$model_1$call

    # args: arguments of the fitter; new_data: predicted before and after
    # saveRDS/readRDS; train/refit_new_data: refit after readRDS and forecast
    specs <- list(
        arima_xreg = list(args = list(train = train_x), test = test_x, new_data = test_x, actual = data_x,
                          train = data_x, refit_new_data = future_x, part = xreg_recipe),
        prophet_xreg = list(args = list(train = train_x), test = test_x, new_data = test_x, actual = data_x,
                            train = data_x, refit_new_data = future_x, part = xreg_recipe),
        recursive_model_fit = list(args = list(train = r_train, transform = recipe_lag, horizon = horizon),
                                   test = r_test, new_data = r_future, actual = r_full,
                                   train = r_full, refit_new_data = r_future,
                                   part = function(f) f$spec$transform),
        recursive_workflow = list(args = list(train = r_train, transform = recipe_lag, horizon = horizon),
                                  test = r_test, new_data = r_future, actual = r_full,
                                  train = r_full, refit_new_data = r_future,
                                  part = function(f) f$fit$fit$spec$transform),
        arima_boost = list(args = list(train = train_x), test = test_x, new_data = test_x, actual = data_x,
                           train = data_x, refit_new_data = future_x, part = arima_call),
        auto_arima_boost = list(args = list(train = train_x), test = test_x, new_data = test_x, actual = data_x,
                                train = data_x, refit_new_data = future_x, part = arima_call),
        adam = list(args = list(train = p$train), test = p$test, new_data = p$test, actual = p$data,
                    train = p$data, refit_new_data = future, part = arima_call),
        auto_adam = list(args = list(train = train_x), test = test_x, new_data = test_x, actual = data_x,
                         train = data_x, refit_new_data = future_x, part = arima_call)
    )

    for (nm in names(specs)) {
        s <- specs[[nm]]
        set.seed(123)
        f <- rec(paste0(nm, "_fit"), keep = NULL, do.call(fo_fitters[[nm]], s$args))
        if (is.null(f)) next
        rec_size(nm, f)
        rec_size(paste0(nm, "$part"), tryCatch(s$part(f), error = function(e) NULL))
        for (comp in c("models", "data", "extras")) {
            if (!is.null(f$fit[[comp]])) rec_size(paste0(nm, "$fit$", comp), f$fit[[comp]])
        }

        rec(paste0(nm, "_predict"), predict(f, new_data = s$new_data))
        rec(paste0(nm, "_forecast"), {
            modeltime_table(f) %>%
                modeltime_calibrate(new_data = s$test) %>%
                modeltime_forecast(new_data = s$test, actual_data = s$actual)
        })

        path <- file.path(.H$tmpdir, paste0(nm, ".rds"))
        g <- rec(paste0(nm, "_readrds"), keep = NULL, {
            saveRDS(f, path)
            readRDS(path)
        })
        unlink(path)
        rec(paste0(nm, "_predict_after_readrds"), predict(g, new_data = s$new_data))
        rec(paste0(nm, "_forecast_after_readrds"), {
            modeltime_table(g) %>%
                modeltime_calibrate(new_data = s$test) %>%
                modeltime_forecast(new_data = s$test, actual_data = s$actual)
        })
        set.seed(123)
        rec(paste0(nm, "_refit_forecast_after_readrds"), {
            modeltime_table(g) %>%
                modeltime_refit(data = s$train) %>%
                modeltime_forecast(new_data = s$refit_new_data, actual_data = s$train)
        })
        rm(f, g)
    }

    # Best-model selection table of a small nested fit
    data <- walmart_data() %>% dplyr::filter(id %in% c("1_1", "1_3"))
    nested_data <- rec("nested_data", keep = NULL, {
        data %>%
            extend_timeseries(.id_var = id, .date_var = date, .length_future = 13) %>%
            nest_timeseries(.id_var = id, .length_future = 13) %>%
            split_nested_timeseries(.length_test = 13)
    })
    wflws <- fo_nested_workflows(extract_nested_train_split(nested_data))
    set.seed(123)
    nfit <- rec("nested_fit", keep = NULL, modeltime_nested_fit(nested_data, wflws$lm, wflws$xgb))
    best <- rec("nested_select_best", keep = NULL, modeltime_nested_select_best(nfit, metric = "rmse"))
    if (!is.null(best)) {
        rec_size("nested_fit", nfit)
        rec_size("nested_select_best", best)
        rec_size("nested_select_best$best_selection_tbl", attr(best, "best_selection_tbl"))
        # Content of the report as a plain tibble; scenario 5 keeps the full object
        rec("best_model_report_content", plain_tibble(extract_nested_best_model_report(best)))
        path <- file.path(.H$tmpdir, "best.rds")
        rec("best_model_report_after_readrds", {
            saveRDS(best, path)
            plain_tibble(extract_nested_best_model_report(readRDS(path)))
        })
        unlink(path)
        set.seed(123)
        rec("nested_refit_future_forecast", extract_nested_future_forecast(modeltime_nested_refit(best)))
    }
}

# ---------------------------------------------------------------------------
# Registry
# ---------------------------------------------------------------------------

SCENARIOS <- list(
    s01_single_series  = list(fun = scen_single_series),
    s02_panel          = list(fun = scen_panel),
    s03_failures       = list(fun = scen_failures),
    s04_custom_class   = list(fun = scen_custom_class),
    s05_nested_seq     = list(fun = function() scen_nested(par = FALSE)),
    s05_nested_par     = list(fun = function() scen_nested(par = TRUE), parallel = TRUE),
    s06_recursive      = list(fun = scen_recursive),
    s07_refit_seq      = list(fun = function() scen_refit(par = FALSE)),
    s07_refit_par      = list(fun = function() scen_refit(par = TRUE), parallel = TRUE),
    s08_workflowset    = list(fun = scen_workflowset),
    s09_fitted_objects = list(fun = scen_fitted_objects)
)
