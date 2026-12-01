# ---- NAIVE_REG(): DRIFT ENGINE ----
#
# The drift method forecasts each series from its last value along the
# average change per time step: b = (y[n] - y[1]) / (steps from the first to
# the last value), forecast h steps ahead = y[n] + h * b, fitted value of a
# row = the value one step earlier + b. forecast::rwf(drift = TRUE) is the
# reference on complete series; the base-R lines below are a second one.

drift_m750   <- timetk::m4_monthly %>% dplyr::filter(id == "M750")
drift_splits <- rsample::initial_time_split(drift_m750, prop = 0.8)

# Four complete monthly series of different lengths (469, 469, 306, 330 rows)
drift_panel <- timetk::m4_monthly

# forecast::rwf(drift = TRUE): fitted values and h point forecasts
drift_rwf <- function(y, h) {
    r <- forecast::rwf(stats::ts(y), h = h, drift = TRUE)
    list(fitted = as.numeric(stats::fitted(r)), mean = as.numeric(r$mean))
}

# The drift method written out in base R, for a series without gaps
drift_base <- function(y, h) {
    n <- length(y)
    b <- (y[n] - y[1]) / (n - 1)
    list(fitted = c(NA, y[-n] + b), mean = y[n] + b * seq_len(h), slope = b)
}

drift_spec <- function(id = NULL) {
    naive_reg(id = id) %>% parsnip::set_engine("drift")
}

drift_bridge <- function(model_fit) {
    if (inherits(model_fit, "workflow")) model_fit$fit$fit$fit else model_fit$fit
}

# A daily or business-day series with a linear trend and noise
drift_days <- function(n = 90, start = "2023-01-02", business = FALSE, seed = 7) {
    set.seed(seed)
    dates <- seq(as.Date(start), by = "day", length.out = if (business) ceiling(n * 7 / 5) + 7 else n)
    if (business) {
        dates <- dates[!format(dates, "%u") %in% c("6", "7")][seq_len(n)]
    }
    tibble::tibble(date = dates, value = round(200 + 1.7 * seq_len(n) + stats::rnorm(n, sd = 4), 2))
}


# REFERENCE: FORECAST::RWF ----

test_that("drift matches forecast::rwf(drift = TRUE) on M750 within 1e-10", {

    train <- rsample::training(drift_splits)
    test  <- rsample::testing(drift_splits)

    model_fit <- drift_spec() %>% fit(value ~ date, data = train)

    ref  <- drift_rwf(train$value, nrow(test))
    base <- drift_base(train$value, nrow(test))

    bridge <- drift_bridge(model_fit)
    expect_s3_class(bridge, "drift_fit_impl")
    expect_equal(bridge$data$.fitted, ref$fitted, tolerance = 1e-10)
    expect_equal(bridge$data$.fitted, base$fitted, tolerance = 1e-10)
    expect_equal(bridge$data$.residuals, train$value - ref$fitted, tolerance = 1e-10)
    expect_equal(bridge$models$model_1$slope, base$slope, tolerance = 1e-10)

    pred <- predict(model_fit, test)$.pred
    expect_equal(pred, ref$mean, tolerance = 1e-10)
    expect_equal(pred, base$mean, tolerance = 1e-10)

    # The full series, forecast 24 months past its end
    full_fit <- drift_spec() %>% fit(value ~ date, data = drift_m750)
    future   <- timetk::future_frame(drift_m750, date, .length_out = 24)
    expect_equal(predict(full_fit, future)$.pred, drift_rwf(drift_m750$value, 24)$mean, tolerance = 1e-10)
})

test_that("drift by id matches forecast::rwf(drift = TRUE) on each series of a panel", {

    train <- drift_panel %>% dplyr::group_by(id) %>% dplyr::slice_head(n = -24) %>% dplyr::ungroup()
    test  <- drift_panel %>% dplyr::group_by(id) %>% dplyr::slice_tail(n = 24) %>% dplyr::ungroup()

    # Rows in no particular order
    set.seed(42)
    train_shuffled <- train[sample(nrow(train)), ]
    test_shuffled  <- test[sample(nrow(test)), ]

    model_fit <- drift_spec(id = "id") %>% fit(value ~ date + id, data = train_shuffled)
    bridge    <- drift_bridge(model_fit)
    pred      <- predict(model_fit, test_shuffled)$.pred

    for (series in levels(droplevels(train$id))) {
        y   <- train$value[train$id == series]
        ref <- drift_rwf(y, 24)

        # Fitted values come back in the row order of the training data
        rows   <- which(train_shuffled$id == series)
        fitted <- bridge$data$.fitted[rows][order(train_shuffled$date[rows])]
        expect_equal(fitted, ref$fitted, tolerance = 1e-10, info = series)

        rows <- which(test_shuffled$id == series)
        expect_equal(pred[rows][order(test_shuffled$date[rows])], ref$mean, tolerance = 1e-10, info = series)
    }

    expect_identical(bridge$extras$id_values, train_shuffled$id)
    expect_equal(nrow(bridge$models$model_1), 4)
})


# TABLE CYCLE: CALIBRATE, FORECAST, REFIT ----

test_that("drift calibrates, forecasts and refits a single series", {

    train <- rsample::training(drift_splits)
    test  <- rsample::testing(drift_splits)

    model_fit <- drift_spec() %>% fit(value ~ date, data = train)
    calib     <- fc_table(model_fit) %>% fc_calibrate(test)

    expect_identical(calib$.model_desc, "DRIFT")
    cal_data <- calib$.calibration_data[[1]]
    ref      <- drift_rwf(train$value, nrow(test))
    expect_equal(cal_data$.prediction, ref$mean, tolerance = 1e-10)
    expect_equal(cal_data$.residuals, test$value - ref$mean, tolerance = 1e-10)

    acc <- fc_accuracy(calib)
    expect_equal(acc$mae, mean(abs(test$value - ref$mean)), tolerance = 1e-10)

    fcast <- expect_no_warning(fc_forecast(calib, new_data = test, actual_data = drift_m750))
    expect_equal(fcast$.value[fcast$.key == "prediction"], ref$mean, tolerance = 1e-10)
    expect_false(anyNA(fcast$.conf_lo[fcast$.key == "prediction"]))

    # The refit uses all of M750 and the forecast continues after it
    refit <- fc_refit(calib, data = drift_m750)
    future_fcast <- fc_forecast(refit, h = 12, actual_data = drift_m750)
    pred_rows <- future_fcast$.key == "prediction"
    expect_equal(future_fcast$.value[pred_rows], drift_rwf(drift_m750$value, 12)$mean, tolerance = 1e-10)
    expect_equal(
        future_fcast$.index[pred_rows],
        seq(max(drift_m750$date), by = "month", length.out = 13)[-1]
    )
    expect_equal(
        drift_bridge(refit$.model[[1]])$models$model_1$slope,
        drift_base(drift_m750$value, 1)$slope,
        tolerance = 1e-10
    )
})

test_that("drift calibrated on its own training rows uses the in-sample fitted values", {

    train <- rsample::training(drift_splits)
    ref   <- drift_rwf(train$value, 1)

    model_fit <- drift_spec() %>% fit(value ~ date, data = train)
    cal_data  <- fc_table(model_fit) %>%
        fc_calibrate(train) %>%
        dplyr::pull(.calibration_data) %>%
        purrr::pluck(1)
    expect_equal(cal_data$.prediction, ref$fitted, tolerance = 1e-10)

    # Grouped: the last 6 training rows of each id
    panel_train <- drift_panel %>% dplyr::group_by(id) %>% dplyr::slice_head(n = -12) %>% dplyr::ungroup()
    inside      <- panel_train %>% dplyr::group_by(id) %>% dplyr::slice_tail(n = 6) %>% dplyr::ungroup()
    panel_fit   <- drift_spec(id = "id") %>% fit(value ~ date + id, data = panel_train)
    calib       <- fc_table(panel_fit) %>% fc_calibrate(inside, id = "id")
    cal_data    <- calib$.calibration_data[[1]]
    expect_identical(calib$.type, "Fitted")
    for (series in levels(droplevels(inside$id))) {
        expected <- utils::tail(drift_rwf(panel_train$value[panel_train$id == series], 1)$fitted, 6)
        expect_equal(cal_data$.prediction[cal_data$id == series], expected, tolerance = 1e-10, info = series)
    }

    # Rows partly inside and partly after the training data of each id
    mixed <- drift_panel %>%
        dplyr::group_by(id) %>%
        dplyr::slice_tail(n = 15) %>%
        dplyr::slice_head(n = 6) %>%
        dplyr::ungroup()
    cal_data <- fc_table(panel_fit) %>%
        fc_calibrate(mixed, id = "id") %>%
        dplyr::pull(.calibration_data) %>%
        purrr::pluck(1)
    for (series in levels(droplevels(mixed$id))) {
        y <- panel_train$value[panel_train$id == series]
        expected <- c(utils::tail(drift_rwf(y, 1)$fitted, 3), drift_rwf(y, 3)$mean)
        expect_equal(cal_data$.prediction[cal_data$id == series], expected, tolerance = 1e-10, info = series)
    }
})

test_that("drift by id calibrates, forecasts and refits a panel", {

    train  <- drift_panel %>% dplyr::group_by(id) %>% dplyr::slice_head(n = -24) %>% dplyr::ungroup()
    test   <- drift_panel %>% dplyr::group_by(id) %>% dplyr::slice_tail(n = 24) %>% dplyr::ungroup()
    future <- drift_panel %>%
        dplyr::group_by(id) %>%
        timetk::future_frame(date, .length_out = 12) %>%
        dplyr::ungroup()

    calib <- fc_table(drift_spec(id = "id") %>% fit(value ~ date + id, data = train)) %>%
        fc_calibrate(test, id = "id")

    acc <- fc_accuracy(calib, acc_by_id = TRUE)
    expect_equal(nrow(acc), 4)
    expect_false(anyNA(acc$mae))

    fcast <- fc_forecast(calib, new_data = test, actual_data = drift_panel, conf_by_id = TRUE, keep_data = TRUE)
    refit_fcast <- fc_refit(calib, data = drift_panel) %>%
        fc_forecast(new_data = future, actual_data = drift_panel, keep_data = TRUE)

    for (series in levels(droplevels(train$id))) {
        rows <- fcast$.key == "prediction" & fcast$id == series
        expect_equal(fcast$.value[rows], drift_rwf(train$value[train$id == series], 24)$mean, tolerance = 1e-10, info = series)
        expect_false(anyNA(fcast$.conf_lo[rows]), info = series)

        rows <- refit_fcast$.key == "prediction" & refit_fcast$id == series
        y    <- drift_panel$value[drift_panel$id == series]
        expect_equal(refit_fcast$.value[rows], drift_rwf(y, 12)$mean, tolerance = 1e-10, info = series)
    }
})

test_that("drift in a workflow with a recipe gives the same forecasts and keeps rows with a missing value", {

    train <- drift_panel %>% dplyr::group_by(id) %>% dplyr::slice_head(n = -12) %>% dplyr::ungroup()
    test  <- drift_panel %>% dplyr::group_by(id) %>% dplyr::slice_tail(n = 12) %>% dplyr::ungroup()

    model_fit <- drift_spec(id = "id") %>% fit(value ~ date + id, data = train)
    wflw_fit  <- workflows::workflow() %>%
        workflows::add_model(drift_spec(id = "id")) %>%
        workflows::add_recipe(recipes::recipe(value ~ date + id, data = train)) %>%
        fit(train)

    expect_equal(predict(wflw_fit, test)$.pred, predict(model_fit, test)$.pred, tolerance = 1e-10)

    # A recipe keeps a row with a missing outcome, which the formula drops.
    # A missing value inside a series leaves its drift unchanged.
    train_na <- train
    train_na$value[train_na$id == "M750"][100] <- NA
    wflw_na <- workflows::workflow() %>%
        workflows::add_model(drift_spec(id = "id")) %>%
        workflows::add_recipe(recipes::recipe(value ~ date + id, data = train_na)) %>%
        fit(train_na)
    expect_equal(predict(wflw_na, test)$.pred, predict(model_fit, test)$.pred, tolerance = 1e-10)
    fitted <- drift_bridge(wflw_na)$data$.fitted[train_na$id == "M750"]
    expect_true(is.na(fitted[101]))
    expect_false(is.na(fitted[100]))
})


# TIME STEPS ----

test_that("the drift counts calendar steps across missing rows and places forecasts by date", {

    data <- drift_days(90)
    ref  <- drift_rwf(data$value, 10)

    # Interior rows dropped (as the formula interface drops missing values)
    dropped <- c(10, 20, 35)
    model_fit <- drift_spec() %>% fit(value ~ date, data = data[-dropped, ])
    bridge    <- drift_bridge(model_fit)
    expect_equal(bridge$models$model_1$slope, drift_base(data$value, 1)$slope, tolerance = 1e-10)

    # Rows after a dropped row have no row one step earlier
    expected_fitted <- ref$fitted
    expected_fitted[dropped + 1] <- NA
    expect_equal(bridge$data$.fitted, expected_fitted[-dropped], tolerance = 1e-10)

    future <- tibble::tibble(date = max(data$date) + 1:10)
    expect_equal(predict(model_fit, future)$.pred, ref$mean, tolerance = 1e-10)

    # Rows out of date order, with gaps between them
    some <- future[c(7, 2, 10, 4), ]
    expect_no_warning(fcast <- fc_table(model_fit) %>% fc_forecast(new_data = some))
    expect_equal(fcast$.value, ref$mean[c(7, 2, 10, 4)], tolerance = 1e-10)
})

test_that("the drift of a business-day series follows the order of its dates", {

    data <- drift_days(60, business = TRUE)
    expect_false(any(format(data$date, "%u") %in% c("6", "7")))

    model_fit <- drift_spec() %>% fit(value ~ date, data = data)
    base      <- drift_base(data$value, 10)

    # One step per row, not per calendar day
    expect_equal(drift_bridge(model_fit)$models$model_1$slope, base$slope, tolerance = 1e-10)
    expect_equal(drift_bridge(model_fit)$data$.fitted, base$fitted, tolerance = 1e-10)

    fcast <- fc_table(model_fit) %>% fc_forecast(h = 10, actual_data = data)
    pred  <- fcast[fcast$.key == "prediction", ]
    expect_false(any(format(pred$.index, "%u") %in% c("6", "7")))
    expect_equal(pred$.value, base$mean, tolerance = 1e-10)

    # In a panel next to a daily series, each series keeps its own step
    daily <- drift_days(60, start = "2023-01-01", seed = 9)
    panel <- dplyr::bind_rows(
        dplyr::mutate(data, id = "business"),
        dplyr::mutate(daily, id = "daily")
    )
    panel_fit <- drift_spec(id = "id") %>% fit(value ~ date + id, data = panel)
    slopes    <- drift_bridge(panel_fit)$models$model_1$slope
    expect_equal(slopes, c(base$slope, drift_base(daily$value, 1)$slope), tolerance = 1e-10)
})


# MISSING AND SHORT SERIES ----

test_that("missing values are left out and a series that ends with them warns", {

    data <- drift_days(60)
    x    <- data[, "date"]
    y    <- data$value

    # Leading and interior missing values
    y_mid <- y
    y_mid[c(1, 30)] <- NA
    fit_mid <- expect_no_warning(parsnip::fit_xy(drift_spec(), x = x, y = y_mid))
    slope   <- (y[60] - y[2]) / 58
    expect_equal(drift_bridge(fit_mid)$models$model_1$slope, slope, tolerance = 1e-10)
    future <- tibble::tibble(date = max(data$date) + 1:5)
    expect_equal(predict(fit_mid, future)$.pred, y[60] + slope * 1:5, tolerance = 1e-10)
    fitted <- drift_bridge(fit_mid)$data$.fitted
    expect_true(all(is.na(fitted[c(1, 2, 31)])))
    expect_equal(fitted[3:30], y[2:29] + slope, tolerance = 1e-10)

    # Trailing missing values: the forecast starts from the last value
    y_end <- y
    y_end[59:60] <- NA
    expect_warning(
        fit_end <- parsnip::fit_xy(drift_spec(), x = x, y = y_end),
        "1 series ends with missing values"
    )
    slope <- (y[58] - y[1]) / 57
    expect_equal(predict(fit_end, future)$.pred, y[58] + slope * (1:5 + 2), tolerance = 1e-10)
})

test_that("a series with fewer than two dates with a value forecasts NA with a warning", {

    data <- drift_days(30)
    panel <- dplyr::bind_rows(
        dplyr::mutate(data, id = "long"),
        tibble::tibble(date = max(data$date), value = 5, id = "one")
    )
    expect_warning(
        model_fit <- drift_spec(id = "id") %>% fit(value ~ date + id, data = panel),
        "fewer than two dates with a value"
    )
    future <- tibble::tibble(date = rep(max(data$date) + 1:3, 2), id = rep(c("long", "one"), each = 3))
    pred   <- predict(model_fit, future)$.pred
    expect_equal(pred[1:3], drift_base(data$value, 3)$mean, tolerance = 1e-10)
    expect_true(all(is.na(pred[4:6])))

    expect_warning(
        one_fit <- drift_spec() %>% fit(value ~ date, data = data[1, ]),
        "fewer than two dates with a value"
    )
    expect_true(all(is.na(predict(one_fit, future[1:3, ])$.pred)))
})

test_that("a series without any value counts in the warning about short series", {

    data <- drift_days(5)
    x <- tibble::tibble(date = rep(data$date, 3), id = rep(c("a", "b", "c"), each = 5))
    y <- c(data$value, c(NA, NA, NA, NA, 7), rep(NA, 5))

    expect_warning(
        model_fit <- parsnip::fit_xy(drift_spec(id = "id"), x = x, y = y),
        "2 series have fewer than two dates with a value"
    )
    future <- tibble::tibble(date = rep(max(data$date) + 1, 3), id = c("a", "b", "c"))
    pred   <- predict(model_fit, future)$.pred
    expect_equal(pred[1], drift_base(data$value, 1)$mean, tolerance = 1e-10)
    expect_true(all(is.na(pred[2:3])))

    # Without b, the series without a value still warns
    keep <- x$id != "b"
    expect_warning(
        parsnip::fit_xy(drift_spec(id = "id"), x = x[keep, ], y = y[keep]),
        "1 series has fewer than two dates with a value"
    )
})

test_that("an id the drift was not trained on gets NA forecasts with a warning", {

    train  <- drift_panel %>% dplyr::filter(id %in% c("M1", "M2")) %>% droplevels()
    future <- tibble::tibble(
        date = rep(max(train$date) + c(31, 61), 2),
        id   = factor(rep(c("M1", "UNSEEN"), each = 2))
    )
    model_fit <- drift_spec(id = "id") %>% fit(value ~ date + id, data = train)

    expect_warning(
        fcast <- fc_table(model_fit) %>% fc_forecast(new_data = future, keep_data = TRUE),
        class = "fc_unknown_id"
    )
    expect_true(all(is.na(fcast$.value[fcast$id == "UNSEEN"])))
    expect_equal(
        fcast$.value[fcast$id == "M1"],
        drift_rwf(train$value[train$id == "M1"], 2)$mean,
        tolerance = 1e-10
    )
})

test_that("new data on or before the last training date warns for a single series", {

    train <- rsample::training(drift_splits)
    test  <- rsample::testing(drift_splits)
    model_fit <- drift_spec() %>% fit(value ~ date, data = train)

    overlap <- dplyr::bind_rows(utils::tail(train, 3), utils::head(test, 3))
    expect_warning(
        fc_table(model_fit) %>% fc_forecast(new_data = overlap),
        "on or before the last training date"
    )
})


# ARGUMENTS ----

test_that("a seasonal period aborts on every fitting path, and values without a season pass", {

    data <- drift_days(40)
    fit_path <- function(spec, path) {
        switch(path,
            fit    = fit(spec, value ~ date, data = data),
            fit_xy = parsnip::fit_xy(spec, x = data[, "date"], y = data$value),
            recipe_workflow = workflows::workflow() %>%
                workflows::add_model(spec) %>%
                workflows::add_recipe(recipes::recipe(value ~ date, data = data)) %>%
                fit(data)
        )
    }

    for (period in list(12, 7, "1 week", "weekly")) {
        spec <- naive_reg(seasonal_period = !!period) %>% parsnip::set_engine("drift")
        for (path in c("fit", "fit_xy", "recipe_workflow")) {
            expect_error(fit_path(spec, path), class = "fc_drift_args", info = paste(period, path))
        }
    }

    ref <- predict(fit_path(drift_spec(), "fit"), data)$.pred
    for (period in list("auto", "none", "None", 1)) {
        spec <- naive_reg(seasonal_period = !!period) %>% parsnip::set_engine("drift")
        expect_equal(predict(fit_path(spec, "fit"), data)$.pred, ref, info = period)
    }
})

test_that("seasonal_period is not a tunable argument of the drift engine", {

    skip_if_not_installed("tune")

    expect_false("seasonal_period" %in% tune::tunable(drift_spec())$name)
    expect_true("seasonal_period" %in% tune::tunable(naive_reg() %>% parsnip::set_engine("snaive"))$name)
})

test_that("the drift fit prints its slope and the period engine argument is used", {

    model_fit <- drift_spec() %>% fit(value ~ date, data = rsample::training(drift_splits))
    out <- utils::capture.output(print(model_fit$fit))
    expect_identical(out[1], "DRIFT")
    expect_true(any(grepl("slope", out)))

    # A daily series with about 15% of its rows missing at random: the
    # automatic (weekly) period keeps calendar steps, while a period of 1
    # takes the many gaps for a calendar of rows
    data <- drift_days(120)
    set.seed(5)
    data <- data[-sample(2:119, 18), ]
    auto_fit <- drift_spec() %>% fit(value ~ date, data = data)
    expect_identical(drift_bridge(auto_fit)$extras$step$unit, "secs")
    rows_fit <- naive_reg() %>% parsnip::set_engine("drift", period = 1) %>% fit(value ~ date, data = data)
    expect_identical(drift_bridge(rows_fit)$extras$step$unit, "rows")
})

test_that("id and date columns may be named value, offset or slope", {

    panel <- drift_panel %>%
        dplyr::filter(id %in% c("M1", "M2")) %>%
        droplevels() %>%
        dplyr::rename(y = value)
    future <- panel %>%
        dplyr::group_by(id) %>%
        timetk::future_frame(date, .length_out = 3) %>%
        dplyr::ungroup()
    ref <- predict(drift_spec(id = "id") %>% fit(y ~ date + id, data = panel), future)$.pred

    m1     <- dplyr::filter(panel, id == "M1") %>% dplyr::select(-id)
    m1_new <- dplyr::filter(future, id == "M1") %>% dplyr::select(-id)

    for (nm in c("value", "offset", "slope")) {
        # The id column
        model_fit <- drift_spec(id = nm) %>%
            fit(stats::as.formula(paste("y ~ date +", nm)), data = dplyr::rename(panel, !!nm := id))
        pred <- predict(model_fit, dplyr::rename(future, !!nm := id))$.pred
        expect_equal(pred, ref, tolerance = 1e-10, info = paste("id", nm))
        expect_true(paste0(".", nm) %in% names(drift_bridge(model_fit)$models$model_1), info = nm)

        # The date column, in a panel and for a single series
        model_fit <- drift_spec(id = "id") %>%
            fit(stats::as.formula(paste("y ~", nm, "+ id")), data = dplyr::rename(panel, !!nm := date))
        pred <- predict(model_fit, dplyr::rename(future, !!nm := date))$.pred
        expect_equal(pred, ref, tolerance = 1e-10, info = paste("date", nm))

        model_fit <- drift_spec() %>%
            fit(stats::as.formula(paste("y ~", nm)), data = dplyr::rename(m1, !!nm := date))
        pred <- predict(model_fit, dplyr::rename(m1_new, !!nm := date))$.pred
        expect_equal(pred, ref[future$id == "M1"], tolerance = 1e-10, info = paste("single date", nm))
    }
})

test_that("a missing id column aborts instead of fitting one series", {

    data <- drift_days(20)
    expect_error(parsnip::fit_xy(drift_spec(id = "store"), x = data[, "date"], y = data$value), "store")

    model_fit <- parsnip::fit_xy(drift_spec(id = "store"), x = dplyr::mutate(data[, "date"], store = "a"), y = data$value)
    expect_error(drift_predict_impl(model_fit$fit, data[, "date"]), "store")
})
