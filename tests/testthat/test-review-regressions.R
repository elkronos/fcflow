# Wrong results found in a full review. The expected values are computed by
# hand or by the engine packages.

quiet <- function(expr) suppressMessages(suppressWarnings(expr))

d_rr <- timetk::m4_monthly %>%
    dplyr::filter(id == "M750") %>%
    dplyr::select(date, value) %>%
    utils::tail(96)
lm_rr <- parsnip::linear_reg() %>% parsnip::set_engine("lm")

cv_rr <- function(data, assess, skip, n) {
    quiet(timetk::time_series_cv(
        data, date_var = date, initial = 48, assess = assess, skip = skip,
        cumulative = TRUE, slice_limit = n
    ))
}

# ACCURACY ----

test_that("MASE does not depend on the row order of new_data", {

    test <- utils::tail(d_rr, 24)
    fit  <- parsnip::fit(lm_rr, value ~ as.numeric(date), utils::head(d_rr, 72))
    mixed <- test[c(seq(2, 24, 2), seq(1, 23, 2)), ]
    error <- mean(abs(test$value - predict(fit, test)$.pred))
    mase  <- error / mean(abs(diff(test$value)))

    expect_equal(quiet(fc_accuracy(fc_table(fit), new_data = test))$mase, mase)
    expect_equal(quiet(fc_accuracy(fc_table(fit), new_data = mixed))$mase, mase)

    # By id, with the rows of two series interleaved. The scales differ.
    panel <- dplyr::bind_rows(
        dplyr::mutate(mixed, id = "b"),
        dplyr::mutate(mixed, id = "a", value = 2 * value)
    )[c(rbind(1:24, 48:25)), ]
    acc <- fc_table(fit) %>% fc_calibrate(panel, id = "id") %>% fc_accuracy(acc_by_id = TRUE)
    double_error <- mean(abs(2 * test$value - predict(fit, test)$.pred))
    expect_equal(acc$mase[acc$id == "b"], mase)
    expect_equal(acc$mase[acc$id == "a"], double_error / mean(abs(diff(2 * test$value))))
})

test_that("rows are only sorted within a series", {
    cal <- tibble::tibble(date = as.Date("2020-01-01") + c(1, 0, 1, 0), .actual = 1:4)
    expect_equal(sort_calibration_rows(cal)$.actual, 1:4)
    cal$id <- c("a", "a", "b", "b")
    expect_equal(sort_calibration_rows(cal, "id")$.actual, c(2, 1, 4, 3))
})

test_that("a metric that fails for one series is recomputed alone", {

    data <- tibble::tibble(
        id = rep(c("a", "b", "c"), c(4, 1, 4)), y = c(1, 3, 2, 5, 9, 4, 4, 7, 1), yhat = y + 1
    )
    set <- yardstick::metric_set(yardstick::mae, yardstick::mase, yardstick::rmse)
    res <- summarize_metrics(
        dplyr::group_by(data, id), rlang::quo(y), rlang::quo(yhat), set, per_group_fallback = TRUE
    )
    expect_equal(res$id, c("a", "b", "c"))
    expect_equal(res$mase, c(1 / 2, NA, 1 / 3))
    expect_equal(res$rmse, c(1, 1, 1))
    errors <- attr(res, "metric_errors")
    expect_length(errors, 1)
    expect_equal(errors[[1]]$group$id, "b")
    expect_equal(errors[[1]]$metric, "mase")
})

test_that("a metric that ignores the groups is computed by series", {
    ungrouped <- yardstick::new_numeric_metric(function(data, ...) {
        yardstick::mae(dplyr::ungroup(data), .actual, .prediction)
    }, direction = "minimize")
    data <- tibble::tibble(id = c("a", "a", "a", "b"), .actual = c(1, 2, 4, 5), .prediction = .actual + c(1, 1, 1, 3))
    res  <- summarize_metrics(
        dplyr::group_by(data, id), rlang::quo(.actual), rlang::quo(.prediction),
        yardstick::metric_set(ungrouped, yardstick::mase), per_group_fallback = TRUE
    )
    expect_equal(res$id, c("a", "b"))
    expect_equal(res$mae, c(1, 3))
})

# CALIBRATION ON RESAMPLES ----

test_that("the horizon counts the dates that a recipe made", {

    month_end <- dplyr::mutate(d_rr, date = lubridate::ceiling_date(date, "month") - 1)
    rec <- recipes::recipe(value ~ date, month_end) %>%
        recipes::step_mutate(date = lubridate::floor_date(date, "month"))
    wf <- workflows::workflow() %>%
        workflows::add_recipe(rec) %>%
        workflows::add_model(lm_rr) %>%
        parsnip::fit(month_end)
    cal <- quiet(fc_calibrate(wf, cv_rr(month_end, 12, 6, 4)))

    expect_equal(cal$.calibration_data[[1]]$.horizon, rep(1:12, 4))

    # `h` extends the dates of the data, not those of the recipe
    fc <- quiet(fc_forecast(cal, h = 12, conf_method = "normal_by_horizon"))
    expect_false(anyNA(fc$.conf_hi))
    cal_1 <- cal$.calibration_data[[1]]
    width <- stats::qnorm(0.975) * horizon_scale(cal_1$.residuals, cal_1$.horizon)
    expect_equal(fc$.conf_hi - fc$.value, width)
})

test_that("`h` has the frequency of the data after short assessment windows", {

    fit <- parsnip::fit(lm_rr, value ~ as.numeric(date), d_rr)
    cal <- quiet(fc_calibrate(fit, cv_rr(d_rr, 1, 3, 6)))
    expect_equal(quiet(fc_forecast(cal, h = 3))$.index, max(d_rr$date) + months(1:3))

    # Business days: the last two dates are a Friday and a Monday
    days <- tibble::tibble(date = seq(as.Date("2023-01-02"), as.Date("2023-12-18"), by = "day")) %>%
        dplyr::filter(lubridate::wday(date, week_start = 1) < 6) %>%
        dplyr::mutate(value = as.numeric(dplyr::row_number()) + sin(dplyr::row_number()))
    fit <- parsnip::fit(lm_rr, value ~ as.numeric(date), days)
    cal <- quiet(fc_calibrate(fit, cv_rr(days, 2, 2, 4)))
    expect_equal(
        quiet(fc_forecast(cal, h = 5))$.index,
        quiet(timetk::future_frame(days, date, 5))$date
    )
})

test_that("`h` follows the latest assessment rows that are left", {

    # Weekly, then daily data
    mixed <- tibble::tibble(
        date  = c(seq(as.Date("2020-01-01"), by = "week", length.out = 120), as.Date("2022-04-13") + 1:60),
        value = sin(1:180)
    )
    fit <- parsnip::fit(lm_rr, value ~ as.numeric(date), mixed)
    cal <- quiet(fc_calibrate(fit, cv_rr(mixed, 14, 10, 3)))
    expect_equal(quiet(fc_forecast(cal, h = 3))$.index, max(mixed$date) + 1:3)

    # The rows of the latest resample are removed
    fit <- parsnip::fit(lm_rr, value ~ as.numeric(date), d_rr)
    cal <- quiet(fc_calibrate(fit, cv_rr(d_rr, 12, 6, 3)))
    cal$.calibration_data[[1]] <- dplyr::filter(cal$.calibration_data[[1]], .resample != "Slice1")
    expect_equal(quiet(fc_forecast(cal, h = 2))$.index, max(d_rr$date) - months(6) + months(1:2))
})

test_that("a failed refit gives its reason, and verbose shows every resample", {

    rs <- cv_rr(d_rr, 12, 6, 3)
    n  <- nrow(rsample::analysis(rs$splits[[1]]))
    few_rows <- function(x) if (length(x) == n) stop("REASON") else as.numeric(x)^2
    rec <- recipes::recipe(value ~ date, d_rr) %>%
        recipes::step_mutate(date2 = (!!few_rows)(date))
    wf <- workflows::workflow() %>%
        workflows::add_recipe(rec) %>%
        workflows::add_model(lm_rr) %>%
        parsnip::fit(d_rr)
    failed <- rlang::catch_cnd(suppressMessages(fc_calibrate(fc_table(wf), rs)), "fc_models_failed")
    expect_match(gsub("\\s+", " ", conditionMessage(failed)), "The refit failed.*REASON")

    fit <- parsnip::fit(lm_rr, value ~ as.numeric(date), d_rr)
    expect_null(attr(quiet(fc_refit(fc_table(fit), d_rr)), "refit_errors"))
    text <- character()
    withCallingHandlers(
        fc_calibrate(fc_table(fit), rs, control = control_refit(verbose = TRUE)),
        message = function(m) {
            text <<- c(text, conditionMessage(m))
            rlang::cnd_muffle(m)
        }
    )
    expect_equal(sum(grepl("Refitting Model", text)), 3)
    expect_equal(sum(grepl("Resample Slice", text)), 3)
})

test_that("overlapping resamples in the residual time plot are pointed out", {
    fit <- parsnip::fit(lm_rr, value ~ as.numeric(date), d_rr)
    res <- quiet(fc_calibrate(fit, cv_rr(d_rr, 12, 6, 3))) %>% fc_residuals()
    expect_message(plot_fc_residuals(res, .interactive = FALSE), "resamples overlap")
    expect_no_message(plot_fc_residuals(dplyr::group_by(res, .resample), .interactive = FALSE))

    # Two series, resamples side by side: dates repeat, but not across resamples
    panel <- dplyr::arrange(dplyr::bind_rows(a = d_rr, b = d_rr, .id = "id"), date)
    cal   <- quiet(fc_calibrate(fit, cv_rr(panel, "6 months", "6 months", 3), id = "id"))
    for (by_id in c(TRUE, FALSE)) {
        expect_no_message(plot_fc_residuals(fc_residuals(cal), .interactive = FALSE, .by_id = by_id))
    }
})

# PERIODS ----

test_that("clock changes do not change the period of hourly data", {

    hourly <- function(start, n, tz = "Europe/Berlin", by = 3600) {
        tibble::tibble(date = as.POSIXct(start, tz = tz) + by * seq(0, n - 1))
    }
    period <- function(data, p) quiet(parse_period_from_index(data, p))

    # Clocks go forward on 2023-03-26 and back on 2023-10-29
    for (start in c("2023-03-14", "2023-10-17")) for (n in c(400, 600, 800)) {
        expect_equal(period(hourly(start, n), "weekly"), 168)
        expect_equal(period(hourly(start, n), "1 day"), 24)
        expect_equal(period(hourly(start, n), "2 weeks"), 336)
    }
    expect_equal(period(hourly("2023-03-14", 1200, by = 1800), "weekly"), 336)
    expect_equal(period(hourly("2023-03-14", 200, by = 6 * 3600), "weekly"), 28)
    # The day of the change itself
    expect_equal(period(hourly("2023-03-25", 71), "1 day"), 24)

    # Opening hours do not lose a row to the change
    open <- hourly("2023-03-06", 24 * 35)
    open <- open[lubridate::hour(open$date) %in% 9:17, ]
    expect_equal(period(open, "weekly"), 63)
    expect_equal(clock_change_rows(open$date), rep(1, nrow(open)))
})

# ENGINES ----

test_that("auto_arima engines keep their rows when the outcome starts with NA", {

    train <- d_rr
    set.seed(1)
    train$x1 <- stats::rnorm(96)
    test  <- utils::tail(train, 12)
    train <- utils::head(train, 84)
    train$value[1:3] <- NA
    fit_wf <- function(spec, data) {
        quiet(workflows::workflow() %>%
            workflows::add_recipe(recipes::recipe(value ~ date + x1, data)) %>%
            workflows::add_model(spec) %>%
            parsnip::fit(data))
    }

    arima <- arima_reg(seasonal_period = 12) %>% parsnip::set_engine("auto_arima")
    fit   <- fit_wf(arima, train)
    expect_equal(predict(fit, test), predict(fit_wf(arima, train[-(1:3), ]), test))
    expect_equal(pull_fc_residuals(fit)$.actual, train$value)

    skip_if_not_installed("xgboost")
    boost <- arima_boost(seasonal_period = 12) %>% parsnip::set_engine("auto_arima_xgboost")
    expect_equal(predict(fit_wf(boost, train), test), predict(fit_wf(boost, train[-(1:3), ]), test))
})

# RECURSIVE ----

lags_rr <- function(data) dplyr::mutate(data, l1 = dplyr::lag(value), l12 = dplyr::lag(value, 12))
full_rr <- lags_rr(dplyr::bind_rows(
    d_rr, tibble::tibble(date = max(d_rr$date) + months(1:5), value = NA_real_)
))
train_rr <- full_rr[13:96, ]
new_rr   <- full_rr[97:101, ]
rec_rr   <- parsnip::fit(lm_rr, value ~ l1 + l12, train_rr)

# One step at a time
by_hand_rr <- local({
    y <- train_rr$value
    b <- stats::coef(rec_rr$fit)
    for (i in 1:5) y <- c(y, b[[1]] + b[["l1"]] * y[length(y)] + b[["l12"]] * y[length(y) - 11])
    utils::tail(y, 5)
})

test_that("recursive() does not forecast rows that transform removes", {

    drops_all <- function(data) tidyr::drop_na(lags_rr(data))
    drops_old <- function(data) tidyr::drop_na(lags_rr(data), l1, l12)

    expect_error(
        predict(recursive(rec_rr, drops_all, utils::tail(train_rr, 24)), new_rr),
        class = "fc_recursive_rows_removed"
    )
    expect_equal(predict(recursive(rec_rr, drops_old, utils::tail(train_rr, 24)), new_rr)$.pred, by_hand_rr)

    # Panel: NA with a warning, where it was 0
    train <- dplyr::mutate(train_rr, id = "a")
    new   <- dplyr::mutate(new_rr, id = "a")
    model <- recursive(rec_rr, drops_all, utils::tail(train, 24), id = "id")
    expect_warning(preds <- predict(model, new), class = "fc_recursive_rows_removed")
    expect_equal(preds$.pred, c(by_hand_rr[1], NA, NA, NA, NA))
    model <- recursive(rec_rr, drops_old, utils::tail(train, 24), id = "id")
    expect_equal(predict(model, new)$.pred, by_hand_rr)
})

test_that("a transform that removes rows is judged by the rows, not by its columns", {

    tail_24 <- utils::tail(train_rr, 24)
    forecast <- function(f, tail = tail_24, ...) predict(recursive(rec_rr, f, tail, ...), new_rr)$.pred

    # Removes the rows to predict, and other columns
    expect_error(
        forecast(function(data) tidyr::drop_na(dplyr::select(lags_rr(data), date, value, l1, l12))),
        class = "fc_recursive_rows_removed"
    )
    rec <- recipes::recipe(value ~ date, train_rr) %>%
        recipes::step_lag(value, lag = c(1, 12), prefix = "l", skip = FALSE) %>%
        recipes::step_naomit(value, skip = FALSE)
    window <- dplyr::bind_rows(tail_24, new_rr[1:2, ])[c("date", "value")]
    window$l1_value <- window$l12_value <- NA_real_
    expect_error(
        .prepare_transform(rec)(window, 2),
        class = "fc_recursive_rows_removed"
    )

    # Remove old rows only. An extra column would stop or mislead these.
    old_only <- list(
        function(data) dplyr::filter(lags_rr(dplyr::mutate(data, dplyr::across(-date, ~ .x / 1))), !is.na(l12)),
        function(data) {
            stopifnot(ncol(data) == 4)
            lags_rr(data)[-(1:12), ]
        },
        function(data) dplyr::slice(dplyr::select(lags_rr(data), date, value, l1, l12), -(1:12))
    )
    for (f in old_only) expect_equal(forecast(f), by_hand_rr)

    # A random number per call: as many calls as chunks
    set.seed(1)
    noisy <- forecast(function(data) {
        data$value[1] <- data$value[1] + 0 * stats::rnorm(1)
        lags_rr(data)[-(1:12), ]
    })
    after <- stats::runif(1)
    set.seed(1)
    stats::rnorm(4)
    expect_equal(after, stats::runif(1))
    expect_equal(noisy, by_hand_rr)

    # A tail shorter than the longest lag: the rows before the window are used
    lags_6 <- function(data) dplyr::mutate(data, l1 = dplyr::lag(value, 3), l12 = dplyr::lag(value, 4))
    new_6  <- lags_6(dplyr::bind_rows(utils::tail(d_rr, 4), new_rr[c("date", "value")]))[-(1:4), ]
    keep   <- predict(recursive(rec_rr, lags_6, utils::tail(train_rr, 2), chunk_size = 3), new_6)
    drop   <- predict(recursive(
        rec_rr, function(data) tidyr::drop_na(lags_6(data), l12), utils::tail(train_rr, 2), chunk_size = 3
    ), new_6)
    expect_false(anyNA(keep$.pred))
    expect_equal(drop, keep)
})

test_that("recursive() works with grouped data", {
    by_year <- function(data) dplyr::group_by(dplyr::mutate(data, year = lubridate::year(date)), year)
    model   <- recursive(rec_rr, lags_rr, utils::tail(train_rr, 12))
    expect_equal(predict(model, by_year(new_rr))$.pred, by_hand_rr)
    refit <- quiet(fc_refit(fc_table(model), by_year(train_rr)))
    expect_equal(predict(refit$.model[[1]], new_rr)$.pred, by_hand_rr)
})

test_that("recursive() matches integer and double ids", {
    train <- dplyr::mutate(train_rr, id = 100000)
    new   <- dplyr::mutate(new_rr, id = 100000L)
    lags  <- function(data) dplyr::ungroup(lags_rr(data))
    expect_equal(predict(recursive(rec_rr, lags, utils::tail(train, 12), id = "id"), new)$.pred, by_hand_rr)
})

test_that("recursive() refuses a fit_xy() model", {
    fit <- parsnip::fit_xy(lm_rr, train_rr[c("l1", "l12")], train_rr$value)
    expect_error(recursive(fit, lags_rr, utils::tail(train_rr, 12)), "cannot tell which column")
})

test_that("fc_nested_refit() returns visibly", {
    expect_true(withVisible(fc_nested_refit.fc_nested_tbl(
        structure(list(), class = "fc_nested_tbl"), control = list(cores = 1, allow_par = FALSE)
    ))$visible) %>% testthat::with_mocked_bindings(
        fc_nested_refit_sequential = function(object, control) object
    )
})

test_that("models fit without set_engine(), with the engine their help page names", {
    engines <- c(
        arima_reg = "auto_arima", arima_boost = "auto_arima_xgboost", exp_smoothing = "ets",
        seasonal_reg = "tbats", nnetar_reg = "nnetar", naive_reg = "naive",
        window_reg = "window_function", prophet_reg = "prophet",
        prophet_boost = "prophet_xgboost", adam_reg = "adam", temporal_hierarchy = "thief"
    )
    for (model in names(engines)) {
        spec <- getExportedValue("fcflow", model)()
        expect_equal(spec$engine, engines[[model]], info = model)
        # The same engine that translate() falls back to
        spec$engine <- NULL
        expect_equal(suppressMessages(parsnip::translate(spec))$engine, engines[[model]], info = model)
    }
    # set_engine() still replaces it
    expect_equal(parsnip::set_engine(arima_reg(), "arima")$engine, "arima")

    fit <- suppressMessages(parsnip::fit(naive_reg(), value ~ date, data = tail(m750, 40)))
    expect_equal(predict(fit, tail(m750, 2))$.pred, rep(tail(m750$value, 1), 2))
    wf <- workflows::add_recipe(
        workflows::add_model(workflows::workflow(), naive_reg()),
        recipes::recipe(value ~ date, m750)
    )
    expect_s3_class(suppressMessages(parsnip::fit(wf, tail(m750, 40))), "workflow")
})
