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

test_that("conformal intervals ignore NA residuals", {

    fcst  <- tibble::tibble(.value = c(10, 20))
    calib <- tibble::tibble(.residuals = c(stats::rnorm(24), NA))

    ci_default <- modeltime:::conformal_default_func(fcst, calib, conf_interval = 0.95)
    ci_split   <- modeltime:::conformal_split_func(fcst, calib, conf_interval = 0.95)

    expect_false(anyNA(ci_default$.conf_lo))
    expect_false(anyNA(ci_split$.conf_hi))

})

test_that("conformal_split uses the ceiling(level * (n + 1)) rank", {

    fcst  <- tibble::tibble(.value = 0)
    calib <- tibble::tibble(.residuals = 1:24)

    # ceiling(0.8 * 25) = 20, so the half-width is the 20th smallest |residual|
    ci <- modeltime:::conformal_split_func(fcst, calib, conf_interval = 0.8)
    expect_equal(ci$.conf_hi, 20)

    # 0.95 with 12 residuals asks for rank 13: use the largest residual
    calib_small <- tibble::tibble(.residuals = 1:12)
    ci_small <- modeltime:::conformal_split_func(fcst, calib_small, conf_interval = 0.95)
    expect_equal(ci_small$.conf_hi, 12)

    expect_warning(
        modeltime:::warn_conf_interval_residuals(
            list(calib_small), "model 1", conf_interval = 0.95, conf_method = "conformal_split"
        ),
        "at least 19"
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
    model_fit_user <- adam_reg(seasonal_period = 12) %>%
        parsnip::set_engine("adam", lags = 1, model = "ANN") %>%
        parsnip::fit(value ~ date, data = rsample::training(splits))

    expect_false(12 %in% model_fit_user$fit$models$model_1$lags)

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
    rec <- recipes::recipe(value ~ date, data = train_tbl) %>%
        recipes::step_mutate(t = as.numeric(date)) %>%
        recipes::step_normalize(t) %>%
        recipes::step_rm(date)

    wflw_rec_fit <- workflows::workflow() %>%
        workflows::add_recipe(rec) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        parsnip::fit(dplyr::filter(train_tbl, date >= as.Date("2005-01-01")))

    fcast_rec_tbl <- modeltime_table(wflw_rec_fit) %>%
        modeltime_forecast(new_data = test_tbl)

    expect_equal(fcast_rec_tbl$.value, unname(predict(wflw_rec_fit, test_tbl)$.pred))

})
