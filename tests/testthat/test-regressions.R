context("TEST regressions: engine, print and control fixes")

# SETUP ----

m750 <- timetk::m4_monthly %>% dplyr::filter(id == "M750")

splits <- rsample::initial_time_split(m750, prop = 0.8)


# SMOOTH ES ----

test_that("smooth_es uses external regressors at predict time", {

    skip_on_cran()

    set.seed(123)
    train_tbl <- rsample::training(splits) %>%
        dplyr::mutate(x = stats::rnorm(dplyr::n()))
    test_tbl  <- rsample::testing(splits) %>%
        dplyr::mutate(x = stats::rnorm(dplyr::n()))

    model_fit <- exp_smoothing() %>%
        parsnip::set_engine("smooth_es") %>%
        parsnip::fit(value ~ date + x, data = train_tbl)

    expect_false(is.null(model_fit$fit$extras$xreg_recipe))

    pred_1 <- predict(model_fit, new_data = test_tbl)$.pred
    pred_2 <- predict(model_fit, new_data = dplyr::mutate(test_tbl, x = x + 100))$.pred

    # If the regressor were ignored, both forecasts would be identical
    expect_false(isTRUE(all.equal(pred_1, pred_2)))

})


# ARIMA BOOST ----

test_that("arima_xgboost respects a user supplied lambda", {

    skip_on_cran()

    model_fit <- arima_boost(
        seasonal_period          = 12,
        non_seasonal_ar          = 1,
        non_seasonal_differences = 1,
        non_seasonal_ma          = 1,
        seasonal_ar              = 0,
        seasonal_differences     = 1,
        seasonal_ma              = 1
    ) %>%
        parsnip::set_engine("arima_xgboost", lambda = 0) %>%
        parsnip::fit(value ~ date, data = rsample::training(splits))

    expect_equal(as.numeric(model_fit$fit$models$model_1$lambda), 0)

})

test_that("arima_boost print shows the xgboost model call", {

    skip_on_cran()

    model_fit <- arima_boost(
        seasonal_period          = 12,
        non_seasonal_ar          = 1,
        non_seasonal_differences = 1,
        non_seasonal_ma          = 1,
        seasonal_ar              = 0,
        seasonal_differences     = 1,
        seasonal_ma              = 1,
        trees                    = 10
    ) %>%
        parsnip::set_engine("arima_xgboost") %>%
        parsnip::fit(value ~ date + as.numeric(date), data = rsample::training(splits))

    out <- utils::capture.output(print(model_fit$fit))

    expect_true(any(grepl("XGBoost Errors", out)))
    expect_false(any(out == "NULL"))

})


# CONTROL ----

test_that("control_nested_forecast has its own print method", {

    expect_output(print(control_nested_forecast()), "nested forecast control object")
    expect_output(print(control_nested_refit()), "nested refit control object")

})


# RECURSIVE PANEL ----

test_that("recursive panel forecasts do not depend on the row order of new_data", {

    skip_on_cran()

    lag_transformer_grouped <- function(data) {
        data %>%
            dplyr::group_by(id) %>%
            timetk::tk_augment_lags(value, .lags = c(3, 6, 9, 12)) %>%
            dplyr::ungroup()
    }

    m4_lags <- timetk::m4_monthly %>%
        dplyr::mutate(id = as.character(id)) %>%
        dplyr::group_by(id) %>%
        timetk::future_frame(.length_out = 12, .bind_data = TRUE) %>%
        dplyr::ungroup() %>%
        lag_transformer_grouped()

    train_data  <- tidyr::drop_na(m4_lags)
    future_data <- m4_lags %>% dplyr::filter(is.na(value))

    model_fit <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ ., data = train_data) %>%
        recursive(
            id         = "id",
            transform  = lag_transformer_grouped,
            train_tail = panel_tail(train_data, id, 12),
            chunk_size = 3
        )

    by_id   <- future_data %>% dplyr::arrange(id, date)
    by_date <- future_data %>% dplyr::arrange(date, dplyr::desc(id))

    preds_by_id <- by_id %>%
        dplyr::mutate(.pred = predict(model_fit, new_data = by_id)$.pred) %>%
        dplyr::select(id, date, .pred)

    preds_by_date <- by_date %>%
        dplyr::mutate(.pred = predict(model_fit, new_data = by_date)$.pred) %>%
        dplyr::select(id, date, .pred) %>%
        dplyr::arrange(id, date)

    expect_equal(preds_by_date, preds_by_id)

})


# CONTROL VALIDATION ----

test_that("control functions accept integer core counts", {

    expect_s3_class(control_refit(cores = 2L), "control_refit")
    expect_s3_class(control_nested_fit(cores = parallel::detectCores()), "control_nested_fit")

})

test_that("control functions reject NA and vectors and name the caller", {

    expect_error(control_nested_fit(verbose = NA), "control_nested_fit()", fixed = TRUE)
    expect_error(control_fit_workflowset(allow_par = NA), "control_fit_workflowset()", fixed = TRUE)
    expect_error(control_refit(cores = c(1, 2)), "single numeric")

})


# NESTED SELECT BEST ----

test_that("modeltime_nested_select_best assigns each id its own best model", {

    make_tbl <- function(id) {
        tbl <- tibble::tibble(
            .model_id         = 1:2,
            .model            = list(paste0("m1_", id), paste0("m2_", id)),
            .model_desc       = c("M1", "M2"),
            .type             = "Test",
            .calibration_data = list(paste0("c1_", id), paste0("c2_", id))
        )
        class(tbl) <- c("mdl_time_tbl", class(tbl))
        tbl
    }

    # "A" has no usable metric and sorts first
    ids <- c("A", "B", "C")
    obj <- tibble::tibble(id = ids, .modeltime_tables = lapply(ids, make_tbl))
    attr(obj, "id") <- "id"
    attr(obj, "accuracy_tbl") <- tibble::tibble(
        id          = rep(ids, each = 2),
        .model_id   = rep(1:2, 3),
        .model_desc = rep(c("M1", "M2"), 3),
        .type       = "Test",
        rmse        = c(NA, NA, 2, 1, 1, 3)
    )
    class(obj) <- c("nested_mdl_time", class(obj))

    expect_warning(
        best <- modeltime_nested_select_best(obj, metric = "rmse", filter_test_forecasts = FALSE),
        "did not have a best local model"
    )

    tbl_b <- best$.modeltime_tables[[2]]
    tbl_c <- best$.modeltime_tables[[3]]

    expect_equal(tbl_b$.model_id, 2L)
    expect_equal(tbl_b$.model[[1]], "m2_B")
    expect_equal(tbl_b$.calibration_data[[1]], "c2_B")
    expect_equal(tbl_c$.model_id, 1L)
    expect_equal(tbl_c$.model[[1]], "m1_C")
    expect_true(all(is.na(best$.modeltime_tables[[1]]$.model_id)))

})


# CONFORMAL INTERVALS ----

# Intervals for the forecast values in `fcst` from one calibration set
ci_one_set <- function(fcst, calib, conf_interval, conf_method) {
    modeltime:::conformal_interval_cols(
        value         = fcst$.value,
        residuals     = list(modeltime:::finite_residuals(calib$.residuals)),
        set           = rep(1L, nrow(fcst)),
        conf_interval = conf_interval,
        conf_method   = conf_method
    )
}

test_that("conformal intervals ignore NA residuals", {

    fcst  <- tibble::tibble(.value = c(10, 20))
    calib <- tibble::tibble(.residuals = c(stats::rnorm(24), NA))

    ci_default <- ci_one_set(fcst, calib, 0.95, "conformal_default")
    expect_false(anyNA(ci_default$.conf_lo))

    # Counting NA rows in n asked for rank 25 of 24 sorted values, which is NA
    calib_split <- tibble::tibble(.residuals = c(1:24, NA, NA))
    ci_split    <- ci_one_set(fcst, calib_split, 0.95, "conformal_split")
    expect_equal(ci_split$.conf_hi - fcst$.value, c(24, 24))

})

test_that("conformal_split uses the ceiling(level * (n + 1)) rank", {

    fcst  <- tibble::tibble(.value = 0)
    calib <- tibble::tibble(.residuals = 1:24)

    # ceiling(0.8 * 25) = 20, so the half-width is the 20th smallest |residual|
    ci <- ci_one_set(fcst, calib, 0.8, "conformal_split")
    expect_equal(ci$.conf_hi, 20)

    # ceiling(0.95 * 25) = 24, where the old ceiling(0.95 * 24) rule gave 23
    ci_95 <- ci_one_set(fcst, calib, 0.95, "conformal_split")
    expect_equal(ci_95$.conf_hi, 24)

    # 0.95 with 12 residuals asks for rank 13: use the largest residual
    calib_small <- tibble::tibble(.residuals = 1:12)
    ci_small <- ci_one_set(fcst, calib_small, 0.95, "conformal_split")
    expect_equal(ci_small$.conf_hi, 12)

    expect_warning(
        modeltime:::warn_conf_interval_residuals(
            list(calib_small), "model 1", conf_interval = 0.95, conf_method = "conformal_split"
        ),
        "at least 19"
    )

    # Levels outside (0, 1) skip the sample size check instead of looping forever
    expect_silent(
        modeltime:::warn_conf_interval_residuals(
            list(calib_small), "model 1", conf_interval = 1, conf_method = "conformal_split"
        )
    )
    expect_silent(
        modeltime:::warn_conf_interval_residuals(
            list(calib_small), "model 1", conf_interval = NA_real_, conf_method = "conformal_split"
        )
    )

})

test_that("conformal interval warnings describe one or zero residuals correctly", {

    expect_warning(
        modeltime:::warn_conf_interval_residuals(
            list(tibble::tibble(.residuals = c(3, NA, NA))), "model 1",
            conf_interval = 0.95, conf_method = "conformal_default"
        ),
        "Only 1 finite"
    )

    expect_warning(
        modeltime:::warn_conf_interval_residuals(
            list(tibble::tibble(.residuals = c(NA_real_, NA_real_))), "model 1",
            conf_interval = 0.95, conf_method = "conformal_default"
        ),
        "No finite"
    )

})

test_that("conformal interval warnings report dropped residuals", {

    calib <- tibble::tibble(.residuals = c(1:10, NA, Inf))

    expect_warning(
        modeltime:::warn_conf_interval_residuals(
            list(calib), "model 2", conf_interval = 0.8, conf_method = "conformal_default"
        ),
        "Dropped 2"
    )

})


# RESIDUAL TESTS ----

test_that("modeltime_residuals_test returns NA instead of failing", {

    set.seed(1)
    resid_tbl <- tibble::tibble(
        .model_id   = rep(1:2, c(6000, 1)),
        .model_desc = rep(c("BIG", "FAILED"), c(6000, 1)),
        .type       = "Test",
        .index      = c(seq.Date(as.Date("2000-01-01"), by = "day", length.out = 6000), as.Date(NA)),
        .actual     = c(stats::rnorm(6000), NA),
        .prediction = c(stats::rnorm(6000), NA),
        .residuals  = c(stats::rnorm(6000), NA)
    )
    class(resid_tbl) <- c("mdl_time_residuals", class(resid_tbl))

    expect_message(
        res <- modeltime_residuals_test(resid_tbl),
        "shapiro_wilk is NA"
    )

    expect_equal(nrow(res), 2)
    expect_true(all(is.na(res$shapiro_wilk)))
    expect_false(is.na(res$ljung_box[1]))
    expect_true(is.na(res$ljung_box[2]))

})


# PROPHET ROW ORDER ----

test_that("prophet predictions stay on their own rows when data is not sorted by date", {

    skip_on_cran()

    train_tbl <- rsample::training(splits)
    test_tbl  <- rsample::testing(splits)

    fit_sorted <- prophet_reg() %>%
        parsnip::set_engine("prophet") %>%
        parsnip::fit(value ~ date, data = train_tbl)

    shuffled_tbl <- test_tbl[c(seq(2, nrow(test_tbl), 2), seq(1, nrow(test_tbl), 2)), ]

    pred_sorted   <- dplyr::bind_cols(test_tbl, predict(fit_sorted, test_tbl))
    pred_shuffled <- dplyr::bind_cols(shuffled_tbl, predict(fit_sorted, shuffled_tbl)) %>%
        dplyr::arrange(date)

    expect_equal(pred_shuffled$.pred, pred_sorted$.pred)

    # In-sample fitted values line up with their own dates
    fit_reversed <- prophet_reg() %>%
        parsnip::set_engine("prophet") %>%
        parsnip::fit(value ~ date, data = train_tbl[rev(seq_len(nrow(train_tbl))), ])

    fitted_sorted   <- dplyr::arrange(fit_sorted$fit$data, date)
    fitted_reversed <- dplyr::arrange(fit_reversed$fit$data, date)

    expect_equal(fitted_reversed$.fitted, fitted_sorted$.fitted, tolerance = 1e-6)

})

test_that("prophet_boost predictions and fitted values stay on their own rows", {

    skip_on_cran()

    train_tbl    <- rsample::training(splits)
    test_tbl     <- rsample::testing(splits)
    reversed_tbl <- train_tbl[rev(seq_len(nrow(train_tbl))), ]
    shuffled_tbl <- test_tbl[c(seq(2, nrow(test_tbl), 2), seq(1, nrow(test_tbl), 2)), ]

    set.seed(123)
    fit_reversed <- prophet_boost(trees = 20) %>%
        parsnip::set_engine("prophet_xgboost") %>%
        parsnip::fit(value ~ date + as.numeric(date), data = reversed_tbl)

    # Fitted values stored at fit time match row-wise predictions of the same rows
    expect_equal(
        fit_reversed$fit$data$.fitted,
        predict(fit_reversed, reversed_tbl)$.pred
    )

    # New data in any row order gets the same per-row predictions
    pred_sorted   <- dplyr::bind_cols(test_tbl, predict(fit_reversed, test_tbl))
    pred_shuffled <- dplyr::bind_cols(shuffled_tbl, predict(fit_reversed, shuffled_tbl)) %>%
        dplyr::arrange(date)

    expect_equal(pred_shuffled$.pred, pred_sorted$.pred)

})


# ADAM SEASONAL PERIOD ----

test_that("adam_reg passes seasonal_period to smooth as lags", {

    skip_on_cran()
    skip_if_not_installed("smooth")

    model_fit <- adam_reg(
        seasonal_period          = 12,
        non_seasonal_ar          = 1,
        non_seasonal_differences = 1,
        non_seasonal_ma          = 1,
        seasonal_ar              = 1,
        seasonal_differences     = 0,
        seasonal_ma              = 1
    ) %>%
        parsnip::set_engine("adam") %>%
        parsnip::fit(value ~ date, data = rsample::training(splits))

    adam_model <- model_fit$fit$models$model_1

    expect_true(12 %in% adam_model$lags)

    # A user supplied lags argument still wins
    model_fit_user <- adam_reg(seasonal_period = 12, ets_model = "ANN") %>%
        parsnip::set_engine("adam", lags = 1) %>%
        parsnip::fit(value ~ date, data = rsample::training(splits))

    # smooth reports lags = 1 for any non-seasonal model, so check the call
    expect_equal(eval(model_fit_user$fit$models$model_1$call$lags), 1)

    # auto_adam gets the same lags
    model_fit_auto <- adam_reg(seasonal_period = 12) %>%
        parsnip::set_engine("auto_adam") %>%
        parsnip::fit(value ~ date, data = rsample::training(splits))

    expect_true(12 %in% model_fit_auto$fit$models$model_1$lags)

})

test_that("adam_reg rounds a non-integer seasonal period", {

    skip_on_cran()
    skip_if_not_installed("smooth")

    set.seed(1)
    weekly_tbl <- tibble::tibble(
        date  = seq(as.Date("2010-01-07"), by = "week", length.out = 156),
        value = 100 + 10 * sin(2 * pi * seq_len(156) / 52.18) + stats::rnorm(156)
    )

    model_fit <- adam_reg(seasonal_period = 52.18, ets_model = "ANA") %>%
        parsnip::set_engine("adam") %>%
        parsnip::fit(value ~ date, data = weekly_tbl)

    expect_true(52 %in% model_fit$fit$models$model_1$lags)

})


# ARIMA BOOST WITH BOX-COX ----

test_that("arima_boost with lambda trains XGBoost on data-scale residuals", {

    skip_on_cran()

    set.seed(42)
    train_tbl <- rsample::training(splits) %>%
        dplyr::mutate(promo = stats::rbinom(dplyr::n(), 1, 0.3)) %>%
        dplyr::mutate(value = value + 1500 * promo)

    model_fit <- arima_boost(
        seasonal_period          = 12,
        non_seasonal_ar          = 1,
        non_seasonal_differences = 1,
        non_seasonal_ma          = 1,
        seasonal_ar              = 0,
        seasonal_differences     = 1,
        seasonal_ma              = 1,
        trees                    = 50,
        learn_rate               = 0.3
    ) %>%
        parsnip::set_engine("arima_xgboost", lambda = 0) %>%
        parsnip::fit(value ~ date + promo, data = train_tbl)

    arima_model <- model_fit$fit$models$model_1
    fit_data    <- model_fit$fit$data

    rmse_arima   <- sqrt(mean((train_tbl$value - as.numeric(arima_model$fitted))^2, na.rm = TRUE))
    rmse_boosted <- sqrt(mean(fit_data$.residuals^2, na.rm = TRUE))

    # Before the fix XGBoost learned log-scale errors and barely moved the fit
    expect_lt(rmse_boosted, 0.8 * rmse_arima)

    # Same for the auto_arima_xgboost engine
    model_fit_auto <- arima_boost(
        seasonal_period = 12,
        trees           = 50,
        learn_rate      = 0.3
    ) %>%
        parsnip::set_engine("auto_arima_xgboost", lambda = 0) %>%
        parsnip::fit(value ~ date + promo, data = train_tbl)

    rmse_arima_auto   <- sqrt(mean((train_tbl$value - as.numeric(model_fit_auto$fit$models$model_1$fitted))^2, na.rm = TRUE))
    rmse_boosted_auto <- sqrt(mean(model_fit_auto$fit$data$.residuals^2, na.rm = TRUE))

    expect_lt(rmse_boosted_auto, 0.8 * rmse_arima_auto)

})


# IN-SAMPLE ("FITTED") CALIBRATION ----

test_that("in-sample calibration uses data-scale residuals for multiplicative ETS", {

    skip_on_cran()

    train_tbl <- rsample::training(splits)

    model_fit <- exp_smoothing(
        seasonal_period = 12,
        error           = "multiplicative",
        trend           = "additive",
        season          = "multiplicative"
    ) %>%
        parsnip::set_engine("ets") %>%
        parsnip::fit(value ~ date, data = train_tbl)

    calib_tbl <- suppressMessages(modeltime_calibrate(model_fit, new_data = train_tbl))
    cal       <- calib_tbl$.calibration_data[[1]]

    expect_equal(calib_tbl$.type, "Fitted")
    expect_equal(cal$.residuals, cal$.actual - cal$.prediction)

    # ets() stores relative errors (about 0.03 here); data-scale errors are in the hundreds
    expect_gt(stats::sd(cal$.residuals, na.rm = TRUE), 10)

})

test_that("naive, snaive and window models have in-sample fitted values", {

    skip_on_cran()

    train_tbl <- rsample::training(splits)
    n         <- nrow(train_tbl)

    fit_naive <- naive_reg() %>%
        parsnip::set_engine("naive") %>%
        parsnip::fit(value ~ date, data = train_tbl)

    fit_snaive <- naive_reg(seasonal_period = 12) %>%
        parsnip::set_engine("snaive") %>%
        parsnip::fit(value ~ date, data = train_tbl)

    fit_window <- suppressMessages(
        window_reg(window_size = 12) %>%
            parsnip::set_engine("window_function", window_function = mean) %>%
            parsnip::fit(value ~ date, data = train_tbl)
    )

    cal_naive  <- suppressMessages(modeltime_calibrate(fit_naive, train_tbl))$.calibration_data[[1]]
    cal_snaive <- suppressMessages(modeltime_calibrate(fit_snaive, train_tbl))$.calibration_data[[1]]
    cal_window <- suppressMessages(modeltime_calibrate(fit_window, train_tbl))$.calibration_data[[1]]

    expect_equal(cal_naive$.prediction[-1], train_tbl$value[-n])
    expect_true(is.na(cal_naive$.prediction[1]))

    expect_equal(cal_snaive$.prediction[13:n], train_tbl$value[1:(n - 12)])
    expect_true(all(is.na(cal_snaive$.prediction[1:12])))

    expect_equal(cal_window$.prediction[13], mean(train_tbl$value[1:12]))
    expect_equal(cal_window$.prediction[n], mean(train_tbl$value[(n - 12):(n - 1)]))

})

test_that("grouped naive fitted values follow each series in date order", {

    fitted <- modeltime:::baseline_lag_fitted(
        value = c(1, 10, 2, 20, 3, 30),
        idx   = as.Date("2020-01-01") + c(0, 0, 1, 1, 2, 2),
        id    = c("a", "b", "a", "b", "a", "b"),
        lag   = 1
    )

    expect_equal(fitted, c(NA, NA, 1, 10, 2, 20))

})


# PER-SERIES INTERVALS ----

test_that("calibrating a fitted model with id gives per-series intervals", {

    skip_on_cran()

    panel_tbl <- timetk::m4_monthly %>%
        dplyr::filter(id %in% c("M1", "M750")) %>%
        dplyr::mutate(id = as.character(id))

    train_tbl <- panel_tbl %>% dplyr::filter(date <  as.Date("2013-01-01"))
    test_tbl  <- panel_tbl %>% dplyr::filter(date >= as.Date("2013-01-01"))

    model_fit <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ as.numeric(date) + id, data = train_tbl)

    # id is forwarded from the model_fit method to the table method
    calib_tbl <- suppressMessages(modeltime_calibrate(model_fit, new_data = test_tbl, id = "id"))
    expect_true("id" %in% names(calib_tbl$.calibration_data[[1]]))

    # ... and from the workflow method
    wflw_fit <- workflows::workflow() %>%
        workflows::add_formula(value ~ as.numeric(date) + id) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        parsnip::fit(train_tbl)
    calib_wflw_tbl <- suppressMessages(modeltime_calibrate(wflw_fit, new_data = test_tbl, id = "id"))
    expect_true("id" %in% names(calib_wflw_tbl$.calibration_data[[1]]))

    fcast_tbl <- modeltime_forecast(calib_tbl, new_data = test_tbl, conf_by_id = TRUE)
    expect_true("id" %in% names(fcast_tbl))

    width_tbl <- fcast_tbl %>%
        dplyr::mutate(width = .conf_hi - .conf_lo) %>%
        dplyr::group_by(id) %>%
        dplyr::summarise(width = mean(width))
    expect_false(isTRUE(all.equal(width_tbl$width[1], width_tbl$width[2])))

    # Forecasting the calibration data (new_data = NULL) keeps the id
    fcast_null_tbl <- suppressMessages(modeltime_forecast(calib_tbl, conf_by_id = TRUE))
    expect_true("id" %in% names(fcast_null_tbl))
    expect_false(anyNA(fcast_null_tbl$.conf_lo))

    # Without an id in the calibration data, fall back to global intervals
    calib_global_tbl <- suppressMessages(modeltime_calibrate(model_fit, new_data = test_tbl))
    expect_warning(
        fcast_global_tbl <- modeltime_forecast(
            calib_global_tbl, new_data = test_tbl,
            conf_by_id = TRUE, conf_method = "conformal_split"
        ),
        "not detected"
    )
    expect_false(anyNA(fcast_global_tbl$.conf_lo))

})


test_that("conf_by_id falls back to global intervals when forecast rows have no id", {

    skip_on_cran()

    model_fit <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ as.numeric(date), data = rsample::training(splits))

    calib_tbl <- suppressMessages(
        modeltime_calibrate(model_fit, new_data = rsample::testing(splits), id = "id")
    )

    # With h, the forecast rows have no id; the actual rows from actual_data do
    warnings <- testthat::capture_warnings(
        fcast_tbl <- modeltime_forecast(calib_tbl, h = 6, actual_data = m750, conf_by_id = TRUE)
    )

    expect_length(warnings, 1)
    expect_match(warnings, "no 'id' values")

    pred_tbl <- dplyr::filter(fcast_tbl, .key == "prediction")
    expect_equal(nrow(pred_tbl), 6)
    expect_false(anyNA(pred_tbl$.conf_lo))
    expect_false(attr(fcast_tbl, "conf_by_id"))

})

test_that("in-sample calibration of grouped naive models matches rows by id and date", {

    skip_on_cran()

    panel_tbl <- timetk::m4_monthly %>%
        dplyr::filter(id %in% c("M1", "M750")) %>%
        dplyr::filter(date >= as.Date("2000-01-01"), date <= as.Date("2010-12-01")) %>%
        dplyr::mutate(id = as.character(id))

    model_fit <- naive_reg(id = "id") %>%
        parsnip::set_engine("naive") %>%
        parsnip::fit(value ~ date + id, data = panel_tbl)

    # Calibration rows in date-then-id order, unlike the id-then-date training order
    calib_rows <- panel_tbl %>%
        dplyr::filter(date >= as.Date("2010-01-01")) %>%
        dplyr::arrange(date, id)

    calib_tbl <- suppressMessages(modeltime_calibrate(model_fit, new_data = calib_rows, id = "id"))
    cal       <- calib_tbl$.calibration_data[[1]]

    expected <- panel_tbl %>%
        dplyr::group_by(id) %>%
        dplyr::arrange(date, .by_group = TRUE) %>%
        dplyr::mutate(prev = dplyr::lag(value)) %>%
        dplyr::ungroup() %>%
        dplyr::select(id, date, prev)
    expected <- dplyr::left_join(calib_rows, expected, by = c("id", "date"))

    expect_equal(calib_tbl$.type, "Fitted")
    expect_equal(cal$id, calib_rows$id)
    expect_equal(cal$.actual, calib_rows$value)
    expect_equal(cal$.prediction, expected$prev)

})

test_that("the window_reg mean fast path matches the general loop", {

    set.seed(1)
    v_full <- stats::rnorm(300)
    v_na   <- replace(v_full, c(10, 150, 151, 260), NA)
    v_inf  <- replace(v_full, c(20, 120), c(Inf, -Inf))
    idx    <- rep(as.Date("2020-01-01") + 0:99, 3)
    id     <- rep(c("a", "b", NA), each = 100)  # an NA id is its own series
    sh     <- sample(300)

    mean_wrapper <- function(x, ...) mean(x, ...)

    for (v in list(v_full, v_na, v_inf)) {
        for (w in c(Inf, 1, 5, 24)) {
            fast <- modeltime:::baseline_window_fitted(v[sh], idx[sh], id[sh], window = w, fun = mean)
            slow <- modeltime:::baseline_window_fitted(v[sh], idx[sh], id[sh], window = w, fun = mean_wrapper)
            expect_equal(fast, slow)

            fast_rm <- modeltime:::baseline_window_fitted(v[sh], idx[sh], id[sh], window = w, fun = mean, na.rm = TRUE)
            slow_rm <- modeltime:::baseline_window_fitted(v[sh], idx[sh], id[sh], window = w, fun = mean_wrapper, na.rm = TRUE)
            expect_equal(fast_rm, slow_rm)
        }
    }

})

test_that("in-sample calibration of grouped models handles unmatched, ragged and duplicated rows", {

    skip_on_cran()

    panel_tbl <- timetk::m4_monthly %>%
        dplyr::filter(id %in% c("M1", "M750")) %>%
        dplyr::filter(date >= as.Date("2000-01-01"), date <= as.Date("2010-12-01")) %>%
        dplyr::mutate(id = as.character(id))

    fit_naive <- function(data) {
        naive_reg(id = "id") %>%
            parsnip::set_engine("naive") %>%
            parsnip::fit(value ~ date + id, data = data)
    }

    calib_rows <- panel_tbl %>%
        dplyr::filter(date >= as.Date("2010-01-01")) %>%
        dplyr::arrange(date, dplyr::desc(id))

    # A fit without saved ids (as from an older version) must not get
    # positional ids or look-ahead predictions
    model_fit_old <- fit_naive(panel_tbl)
    model_fit_old$fit$extras$id_values <- NULL
    expect_warning(
        calib_old <- suppressMessages(modeltime_calibrate(model_fit_old, new_data = calib_rows, id = "id")),
        "could not be matched"
    )
    expect_true(all(is.na(calib_old$.calibration_data[[1]]$.prediction)))

    # Ragged panel: rows outside their own series' training data are predicted
    ragged_tbl <- panel_tbl %>% dplyr::filter(!(id == "M750" & date >= as.Date("2010-01-01")))
    hold_tbl   <- panel_tbl %>% dplyr::filter(id == "M750", date >= as.Date("2010-01-01"))
    calib_ragged <- suppressMessages(modeltime_calibrate(fit_naive(ragged_tbl), new_data = hold_tbl, id = "id"))
    cal_ragged   <- calib_ragged$.calibration_data[[1]]
    last_m750    <- ragged_tbl %>% dplyr::filter(id == "M750") %>% dplyr::slice_tail(n = 1) %>% dplyr::pull(value)

    expect_equal(calib_ragged$.type, "Test")
    expect_equal(cal_ragged$.prediction, rep(last_m750, nrow(hold_tbl)))
    expect_equal(cal_ragged$.actual, hold_tbl$value)

    # A duplicated training row does not break calibration
    dup_tbl   <- dplyr::bind_rows(panel_tbl, panel_tbl[1, ])
    calib_dup <- suppressMessages(modeltime_calibrate(fit_naive(dup_tbl), new_data = dup_tbl, id = "id"))
    expect_equal(nrow(calib_dup$.calibration_data[[1]]), nrow(dup_tbl))

    # Series with no shared dates are still matched by id
    disjoint_tbl <- dplyr::bind_rows(
        panel_tbl %>% dplyr::filter(id == "M1",   date <  as.Date("2005-01-01")),
        panel_tbl %>% dplyr::filter(id == "M750", date >= as.Date("2005-01-01"))
    )
    set.seed(3)
    disjoint_rows <- disjoint_tbl %>%
        dplyr::filter(date >= as.Date("2004-07-01"), date <= as.Date("2005-06-01")) %>%
        dplyr::slice_sample(prop = 1)
    calib_disjoint <- suppressMessages(
        modeltime_calibrate(fit_naive(disjoint_tbl), new_data = disjoint_rows, id = "id")
    )
    cal_disjoint <- calib_disjoint$.calibration_data[[1]]
    expect_equal(cal_disjoint$id, disjoint_rows$id)
    expect_equal(cal_disjoint$.actual, disjoint_rows$value)

})

test_that("grouped baseline calibration decides in-sample rows per series", {

    skip_on_cran()

    panel_tbl <- timetk::m4_monthly %>%
        dplyr::filter(id %in% c("M1", "M750")) %>%
        dplyr::filter(date >= as.Date("2000-01-01"), date <= as.Date("2010-12-01")) %>%
        dplyr::mutate(id = as.character(id))

    prev_tbl <- panel_tbl %>%
        dplyr::group_by(id) %>%
        dplyr::arrange(date, .by_group = TRUE) %>%
        dplyr::mutate(prev = dplyr::lag(value)) %>%
        dplyr::ungroup() %>%
        dplyr::select(id, date, prev)

    # A recipe that transforms a numeric id: rows are matched through the recipe
    store_tbl <- panel_tbl %>% dplyr::mutate(store = ifelse(id == "M1", 10, 20))
    rec <- recipes::recipe(value ~ date + store, data = store_tbl) %>%
        recipes::step_normalize(store)
    wflw_fit <- workflows::workflow() %>%
        workflows::add_recipe(rec) %>%
        workflows::add_model(naive_reg(id = "store") %>% parsnip::set_engine("naive")) %>%
        parsnip::fit(store_tbl)

    calib_rows <- store_tbl %>%
        dplyr::filter(date >= as.Date("2010-01-01")) %>%
        dplyr::arrange(date, store)
    calib_tbl <- suppressMessages(modeltime_calibrate(wflw_fit, new_data = calib_rows, id = "store"))
    expected  <- dplyr::left_join(calib_rows, prev_tbl, by = c("id", "date"))

    expect_equal(calib_tbl$.type, "Fitted")
    expect_equal(calib_tbl$.calibration_data[[1]]$.prediction, expected$prev)

    # A row dropped at fit (NA outcome) leaves the other rows in-sample
    gap_tbl <- panel_tbl %>% dplyr::mutate(value = ifelse(id == "M1" & date == as.Date("2010-03-01"), NA, value))
    gap_fit <- naive_reg(id = "id") %>%
        parsnip::set_engine("naive") %>%
        parsnip::fit(value ~ date + id, data = gap_tbl)
    gap_rows  <- gap_tbl %>% dplyr::filter(date >= as.Date("2010-06-01"))
    calib_gap <- suppressMessages(modeltime_calibrate(gap_fit, new_data = gap_rows, id = "id"))
    expected_gap <- dplyr::left_join(gap_rows, prev_tbl, by = c("id", "date"))

    expect_equal(calib_gap$.type, "Fitted")
    expect_equal(calib_gap$.calibration_data[[1]]$.prediction, expected_gap$prev)

    # An older fit without saved ids on a ragged panel: in-sample rows are NA,
    # rows after their own series' training data are predicted
    ragged_tbl <- panel_tbl %>% dplyr::filter(!(id == "M750" & date >= as.Date("2010-01-01")))
    old_fit <- naive_reg(id = "id") %>%
        parsnip::set_engine("naive") %>%
        parsnip::fit(value ~ date + id, data = ragged_tbl)
    old_fit$fit$extras$id_values <- NULL

    mixed_rows <- panel_tbl %>% dplyr::filter(date >= as.Date("2010-01-01"))
    expect_warning(
        calib_mixed <- suppressMessages(modeltime_calibrate(old_fit, new_data = mixed_rows, id = "id")),
        "could not be matched"
    )
    cal_mixed <- calib_mixed$.calibration_data[[1]]
    last_m750 <- ragged_tbl %>% dplyr::filter(id == "M750") %>% dplyr::slice_tail(n = 1) %>% dplyr::pull(value)

    expect_equal(calib_mixed$.type, "Test")
    expect_true(all(is.na(cal_mixed$.prediction[cal_mixed$id == "M1"])))
    expect_equal(cal_mixed$.prediction[cal_mixed$id == "M750"], rep(last_m750, 12))

})

test_that("grouped baseline calibration handles outcome steps, NA ids, fit_xy and snaive phase", {

    skip_on_cran()

    panel_tbl <- timetk::m4_monthly %>%
        dplyr::filter(id %in% c("M1", "M2", "M750")) %>%
        dplyr::filter(date >= as.Date("2000-01-01"), date <= as.Date("2010-12-01")) %>%
        dplyr::mutate(id = as.character(id))

    lag_check <- function(cal, id_col) {
        cal %>%
            dplyr::group_by(.data[[id_col]]) %>%
            dplyr::arrange(.index, .by_group = TRUE) %>%
            dplyr::mutate(prev_actual = dplyr::lag(.actual)) %>%
            dplyr::ungroup() %>%
            dplyr::filter(!is.na(prev_actual))
    }

    # A recipe that changes the outcome and the id: step_integer() maps the
    # string ids "1", "10", "2" to 1, 2, 3, so raw and processed ids overlap
    store_tbl <- panel_tbl %>%
        dplyr::mutate(store = c(M1 = "1", M2 = "10", M750 = "2")[id])
    rec <- recipes::recipe(value ~ date + store, data = store_tbl) %>%
        recipes::step_log(value) %>%
        recipes::step_integer(store)
    wflw_fit <- workflows::workflow() %>%
        workflows::add_recipe(rec) %>%
        workflows::add_model(naive_reg(id = "store") %>% parsnip::set_engine("naive")) %>%
        parsnip::fit(store_tbl)

    calib_rows <- store_tbl %>% dplyr::filter(date >= as.Date("2010-01-01"))
    calib_tbl  <- suppressMessages(modeltime_calibrate(wflw_fit, new_data = calib_rows, id = "store"))
    cal <- calib_tbl$.calibration_data[[1]] %>% dplyr::rename(.index = date)

    expect_equal(calib_tbl$.type, "Fitted")
    checked <- lag_check(cal, "store")
    expect_equal(checked$.prediction, checked$prev_actual)

    # An NA id is its own series
    na_tbl <- panel_tbl %>% dplyr::mutate(id = ifelse(id == "M750", NA_character_, id))
    na_fit <- workflows::workflow() %>%
        workflows::add_recipe(recipes::recipe(value ~ date + id, data = na_tbl)) %>%
        workflows::add_model(naive_reg(id = "id") %>% parsnip::set_engine("naive")) %>%
        parsnip::fit(na_tbl)
    calib_na <- suppressMessages(
        modeltime_calibrate(na_fit, new_data = dplyr::filter(na_tbl, date >= as.Date("2010-01-01")), id = "id")
    )
    expect_equal(calib_na$.type, "Fitted")
    expect_false(anyNA(calib_na$.calibration_data[[1]]$.prediction))

    # fit_xy() fits calibrate in-sample without the prediction path
    xy_fit <- naive_reg(id = "id") %>%
        parsnip::set_engine("naive") %>%
        parsnip::fit_xy(x = panel_tbl[, c("date", "id")], y = panel_tbl$value)
    calib_xy <- suppressMessages(
        modeltime_calibrate(xy_fit, new_data = dplyr::filter(panel_tbl, date >= as.Date("2010-01-01")), id = "id")
    )
    expect_equal(calib_xy$.type, "Fitted")

    # snaive rows after the training data keep their seasonal phase when mixed
    # with in-sample rows
    train_tbl <- panel_tbl %>% dplyr::filter(date <= as.Date("2010-06-01"))
    snaive_fit <- naive_reg(id = "id", seasonal_period = 12) %>%
        parsnip::set_engine("snaive") %>%
        parsnip::fit(value ~ date + id, data = train_tbl)
    mixed_rows <- panel_tbl %>% dplyr::filter(date >= as.Date("2010-01-01"))
    calib_snaive <- suppressMessages(modeltime_calibrate(snaive_fit, new_data = mixed_rows, id = "id"))
    cal_snaive   <- calib_snaive$.calibration_data[[1]]

    expected <- mixed_rows %>%
        dplyr::select(id, date) %>%
        dplyr::mutate(date_ago = as.Date(paste0(as.integer(format(date, "%Y")) - 1L, format(date, "-%m-%d")))) %>%
        dplyr::left_join(
            dplyr::select(panel_tbl, id, date_ago = date, expected = value),
            by = c("id", "date_ago")
        )
    expect_equal(cal_snaive$.prediction, expected$expected)

})

test_that("panel models without saved ids are predicted when ids are requested", {

    skip_on_cran()

    panel_tbl <- timetk::m4_monthly %>%
        dplyr::filter(id %in% c("M1", "M750")) %>%
        dplyr::filter(date >= as.Date("2000-01-01"), date <= as.Date("2010-12-01")) %>%
        dplyr::mutate(id = as.character(id)) %>%
        dplyr::arrange(date, id)

    model_fit <- prophet_reg() %>%
        parsnip::set_engine("prophet") %>%
        parsnip::fit(value ~ date + id, data = panel_tbl)

    # Same dates in the same order, ids reversed within each date
    calib_rows <- dplyr::arrange(panel_tbl, date, dplyr::desc(id))

    calib_tbl <- suppressMessages(modeltime_calibrate(model_fit, new_data = calib_rows, id = "id"))
    cal       <- calib_tbl$.calibration_data[[1]]

    expect_equal(calib_tbl$.type, "Test")
    expect_equal(cal$id, calib_rows$id)
    expect_equal(cal$.actual, calib_rows$value)
    expect_equal(cal$.prediction, predict(model_fit, calib_rows)$.pred)

})


test_that("modeltime_forecast rejects conf_interval outside (0, 1)", {

    skip_on_cran()

    calib_tbl <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ as.numeric(date), data = rsample::training(splits)) %>%
        modeltime_table() %>%
        modeltime_calibrate(rsample::testing(splits))

    expect_error(
        modeltime_forecast(calib_tbl, new_data = rsample::testing(splits), conf_interval = 95),
        "proportion"
    )
    expect_error(
        modeltime_forecast(calib_tbl, new_data = rsample::testing(splits), conf_interval = NA),
        "proportion"
    )

})


# FAILED MODELS ----

test_that("modeltime_forecast reports failed models and keeps the actual data", {

    skip_on_cran()

    set.seed(1)
    train_tbl <- rsample::training(splits) %>% dplyr::mutate(x = stats::rnorm(dplyr::n()))
    test_tbl  <- rsample::testing(splits)

    # Model 1 needs a column that test_tbl does not have
    fit_bad <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ x, data = train_tbl)

    fit_good <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ as.numeric(date), data = train_tbl)

    expect_warning(
        fcast_tbl <- modeltime_table(fit_bad, fit_good) %>%
            modeltime_forecast(new_data = test_tbl, actual_data = test_tbl),
        "Model 1"
    )

    expect_equal(sum(fcast_tbl$.model_desc == "ACTUAL"), nrow(test_tbl))
    expect_equal(sum(fcast_tbl$.model_id == 2, na.rm = TRUE), nrow(test_tbl))
    expect_equal(attr(fcast_tbl, "error_tbl")$.model_id, 1L)

    expect_error(
        modeltime_table(fit_bad) %>% modeltime_forecast(new_data = test_tbl),
        "All models failed"
    )

})


# STORED WORKFLOW MOLD ----

test_that("workflow forecasts use the stored mold, including formula workflows", {

    skip_on_cran()

    train_tbl <- rsample::training(splits)
    test_tbl  <- rsample::testing(splits)

    # Inline factor() could not forge a zero-row probe, which sent formula
    # workflows to a fallback that failed
    wflw_fit <- workflows::workflow() %>%
        workflows::add_formula(value ~ as.numeric(date) + factor(format(date, "%m"))) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        parsnip::fit(train_tbl)

    fcast_tbl <- modeltime_table(wflw_fit) %>%
        modeltime_forecast(new_data = test_tbl)

    expect_equal(fcast_tbl$.value, unname(predict(wflw_fit, test_tbl)$.pred))

    # A recipe defined on more data than the workflow is fit on: forecasts
    # must use the statistics from the fit data
    # step_ts_clean() cannot bake zero rows, which sent the old code to the
    # fallback that re-prepped the recipe on its template
    rec <- recipes::recipe(value ~ date, data = train_tbl) %>%
        recipes::step_mutate(t = as.numeric(date)) %>%
        timetk::step_ts_clean(t, period = 12) %>%
        recipes::step_normalize(t) %>%
        recipes::step_rm(date)

    wflw_rec_fit <- workflows::workflow() %>%
        workflows::add_recipe(rec) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        parsnip::fit(dplyr::filter(train_tbl, date >= as.Date("2005-01-01")))

    fcast_rec_tbl <- modeltime_table(wflw_rec_fit) %>%
        modeltime_forecast(new_data = test_tbl)

    expect_equal(fcast_rec_tbl$.value, unname(predict(wflw_rec_fit, test_tbl)$.pred))

    # add_variables() workflows
    wflw_var_fit <- workflows::workflow() %>%
        workflows::add_variables(outcomes = value, predictors = date) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        parsnip::fit(train_tbl)

    fcast_var_tbl <- modeltime_table(wflw_var_fit) %>%
        modeltime_forecast(new_data = test_tbl)

    expect_equal(fcast_var_tbl$.value, unname(predict(wflw_var_fit, test_tbl)$.pred))

})
