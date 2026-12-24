# Cases that gave wrong numbers, or lost information, without saying so. The
# expected values are computed by hand or with the engine package directly.

m750_all <- timetk::m4_monthly %>%
    dplyr::filter(id == "M750") %>%
    dplyr::select(date, value)

lag_fun <- function(d) {
    dplyr::mutate(d, lag1 = dplyr::lag(value, 1), lag12 = dplyr::lag(value, 12))
}
m750_lags  <- lag_fun(m750_all)
lags_train <- m750_lags[13:294, ]
lags_new   <- m750_all
lags_new$value[295:306] <- NA
lags_new   <- utils::tail(lag_fun(lags_new), 12)

# Recursion by hand: b0 + b1 * lag1 + b2 * lag12
hand_recursion <- function(b, y, h) {
    for (i in seq_len(h)) {
        n <- length(y)
        y <- c(y, b[[1]] + b[[2]] * y[n] + b[[3]] * y[n - 11])
    }
    utils::tail(y, h)
}

lm_spec <- function() parsnip::linear_reg() %>% parsnip::set_engine("lm")

# RECURSION ----

test_that("recursive workflows preprocess every chunk", {

    b     <- stats::coef(stats::lm(value ~ lag1 + lag12, lags_train))
    truth <- hand_recursion(b, m750_all$value[1:294], 12)

    # Scaling a predictor does not change the predictions of lm()
    rec <- recipes::recipe(value ~ ., lags_train) %>%
        recipes::step_rm(date) %>%
        recipes::step_normalize(recipes::all_numeric_predictors())
    fit_rec <- workflows::workflow(rec, lm_spec()) %>%
        parsnip::fit(lags_train) %>%
        recursive(lag_fun, utils::tail(lags_train, 12))

    expect_equal(predict(fit_rec, lags_new)$.pred, truth)
    expect_equal(fc_forecast(fc_table(fit_rec), new_data = lags_new)$.value, truth)

    # A column that the recipe derives from a lag follows the recursion
    rec_int <- recipes::recipe(value ~ ., lags_train) %>%
        recipes::step_rm(date) %>%
        recipes::step_mutate(both = lag1 + lag12) %>%
        recipes::step_rm(lag12)
    fit_int <- workflows::workflow(rec_int, lm_spec()) %>%
        parsnip::fit(lags_train) %>%
        recursive(lag_fun, utils::tail(lags_train, 12))
    expect_equal(predict(fit_int, lags_new)$.pred, truth)
})

test_that("recursive panel workflows preprocess every chunk and the ids", {

    lag_panel <- function(d) {
        d %>%
            dplyr::group_by(id) %>%
            dplyr::mutate(lag1 = dplyr::lag(value, 1), lag12 = dplyr::lag(value, 12)) %>%
            dplyr::ungroup()
    }
    series <- list(m750_all$value[1:294] / 1000, rev(m750_all$value[1:294]) / 500)
    full <- dplyr::bind_rows(lapply(1:2, function(i) {
        tibble::tibble(id = i, date = m750_all$date, value = c(series[[i]], rep(NA, 12)))
    })) %>%
        lag_panel()
    train <- full[!is.na(full$value) & !is.na(full$lag12), ]
    # Rows of the two series alternate
    new   <- dplyr::arrange(full[is.na(full$value), ], date, dplyr::desc(id))

    b    <- stats::coef(stats::lm(value ~ lag1 + lag12, train))
    hand <- lapply(series, function(y) hand_recursion(b, y, 12))

    rec <- recipes::recipe(value ~ ., train) %>%
        recipes::step_rm(date) %>%
        recipes::step_normalize(recipes::all_numeric_predictors()) %>%
        recipes::step_rm(id)
    fit_panel <- workflows::workflow(rec, lm_spec()) %>%
        parsnip::fit(train) %>%
        recursive(lag_panel, panel_tail(train, id, 12), id = "id")

    pred <- fc_forecast(fc_table(fit_panel), new_data = new)$.value
    for (i in 1:2) expect_equal(pred[new$id == i], hand[[i]])
})

test_that("recursive() warns when the model transforms the outcome", {

    tail_12 <- utils::tail(lags_train, 12)

    fit_log <- lm_spec() %>% parsnip::fit(log(value) ~ lag1 + lag12, lags_train)
    expect_warning(recursive(fit_log, lag_fun, tail_12), class = "fc_recursive_outcome_transformed")

    for (skip in c(TRUE, FALSE)) {
        rec <- recipes::recipe(value ~ ., lags_train) %>%
            recipes::step_rm(date) %>%
            recipes::step_log(value, skip = skip)
        fit_wf <- workflows::workflow(rec, lm_spec()) %>% parsnip::fit(lags_train)
        expect_warning(recursive(fit_wf, lag_fun, tail_12), class = "fc_recursive_outcome_transformed")
    }

    fit_plain <- lm_spec() %>% parsnip::fit(value ~ lag1 + lag12, lags_train)
    expect_no_warning(recursive(fit_plain, lag_fun, tail_12))
    rec_plain <- recipes::recipe(value ~ ., lags_train) %>%
        recipes::step_rm(date) %>%
        recipes::step_normalize(recipes::all_numeric_predictors())
    fit_wf <- workflows::workflow(rec_plain, lm_spec()) %>% parsnip::fit(lags_train)
    expect_no_warning(recursive(fit_wf, lag_fun, tail_12))
})

test_that("recursive() finds outcome steps when train_tail has no lags", {

    raw_tail <- utils::tail(m750_all[1:294, ], 12)
    rec <- recipes::recipe(value ~ ., lags_train) %>% recipes::step_rm(date)
    fit_with <- function(rec) {
        workflows::workflow(rec, lm_spec()) %>% parsnip::fit(lags_train)
    }
    logged <- recipes::step_log(rec, value, skip = TRUE)
    scaled <- recipes::step_normalize(rec, recipes::all_numeric())
    expect_warning(recursive(fit_with(logged), lag_fun, raw_tail), class = "fc_recursive_outcome_transformed")
    expect_warning(recursive(fit_with(scaled), lag_fun, raw_tail), class = "fc_recursive_outcome_transformed")
    expect_no_warning(recursive(fit_with(recipes::step_naomit(rec, lag1)), lag_fun, raw_tail))

    dropping <- recursive(
        fit_with(recipes::step_naomit(rec, lag1, lag12, skip = FALSE)), lag_fun, raw_tail
    )
    expect_warning(predict(dropping, lags_new), class = "fc_recursive_rows_removed")
})

test_that("recursive() checks its arguments", {
    fit_plain <- lm_spec() %>% parsnip::fit(value ~ lag1 + lag12, lags_train)
    for (bad in list(c(1, 2), Inf, NA_real_, 0, 1.5, "1")) {
        expect_error(recursive(fit_plain, lag_fun, lags_train, chunk_size = bad), "chunk_size")
    }
    expect_error(recursive(fit_plain, "lag_fun", lags_train), "must be a function or a recipe")
    expect_error(recursive(fit_plain, "lag_fun", lags_train, id = "id"), "must be a function")
})

# SEASONAL PERIODS ----

test_that("periods do not depend on the month a series starts in", {

    period_of <- function(start, by, n, period) {
        tbl <- tibble::tibble(date = seq(as.Date(start), by = by, length.out = n))
        suppressMessages(parse_period_from_index(tbl, period))
    }

    for (m in 1:12) {
        start <- sprintf("2020-%02d-01", m)
        expect_equal(period_of(start, "month", 36, "auto"), 12)
        expect_equal(period_of(start, "month", 24, "1 year"), 12)
        expect_equal(period_of(start, "month", 41, "yearly"), 12)
    }
    expect_equal(period_of("2020-07-01", "quarter", 12, "auto"), 4)
    expect_equal(period_of("2020-07-01", "week", 156, "1 year"), 52)
    expect_equal(period_of("2021-07-01", "day", 730, "1 year"), 365)
    expect_equal(period_of("2021-07-01", "day", 100, "2 weeks"), 14)
    expect_equal(period_of("2020-07-01", "month", 36, "none"), 1)
})

test_that("auto falls back to a shorter period on short series", {

    auto <- function(...) suppressMessages(parse_period_from_index(tibble::tibble(date = seq(...)), "auto"))
    time <- as.POSIXct("2024-01-01", tz = "UTC")
    expect_equal(auto(time, by = 60, length.out = 600), 60)
    expect_equal(auto(time, by = 300, length.out = 300), 12)
    expect_equal(auto(time, by = 900, length.out = 200), 4)
    expect_equal(auto(as.Date("2020-01-01"), by = "month", length.out = 30), 3)
    expect_equal(auto(as.Date("2020-01-01"), by = "day", length.out = 15), 1)
})

test_that("periods of several days do not start again every month", {

    for (start in c("2024-01-03", "2024-03-01")) for (n in c(60, 90, 400)) {
        tbl <- tibble::tibble(date = seq(as.Date(start), by = "day", length.out = n))
        for (phrase in c("7 days", "2 weeks", "3 weeks", "4 weeks", "28 days", "30 days")) {
            days <- as.numeric(sub(" .*", "", phrase)) * if (grepl("week", phrase)) 7 else 1
            expect_equal(suppressMessages(parse_period_from_index(tbl, phrase)), days)
        }
    }
    hours <- tibble::tibble(date = as.POSIXct("2024-01-03 05:00", tz = "UTC") + 3600 * 0:499)
    expect_equal(suppressMessages(parse_period_from_index(hours, "2 weeks")), 336)
})

test_that("snaive_fit_impl() checks the seasonal period", {
    x <- m750_all["date"]
    for (bad in list(0, 0.5, -3, NA, c(1, 12))) {
        expect_error(snaive_fit_impl(x, m750_all$value, seasonal_period = bad), "seasonal_period")
    }
    expect_equal(snaive_fit_impl(x, m750_all$value, seasonal_period = 11.8)$extras$period, 12)
})

test_that("period-based models warn when the training data skips periods", {

    gaps <- m750_all
    gaps$value[200:203] <- NA
    spec <- arima_reg(non_seasonal_differences = 1) %>% parsnip::set_engine("arima")

    expect_warning(parsnip::fit(spec, value ~ date, gaps), "skips 4 period", class = "fc_skipped_periods")
    expect_no_warning(parsnip::fit(spec, value ~ date, m750_all))

    # Weekends recur, so business days are consecutive periods
    days <- seq(as.Date("2023-01-02"), by = "day", length.out = 300)
    days <- days[!format(days, "%u") %in% c("6", "7")]
    expect_no_warning(warn_skipped_periods(days, 5))
    expect_no_warning(warn_skipped_periods(days, 1))
    # Markets close at the weekend
    hours <- as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:479
    expect_no_warning(warn_skipped_periods(hours[!format(hours, "%u") %in% c("6", "7")], 24))
    expect_warning(warn_skipped_periods(hours[-(30:34)], 24), class = "fc_skipped_periods")
    # An outage counts at any hour
    expect_warning(warn_skipped_periods(hours[-49], 24), class = "fc_skipped_periods")
    expect_warning(warn_skipped_periods(hours[-(100:129)], 24), class = "fc_skipped_periods")
    # A daily break and closed weekends
    futures <- hours[format(hours, "%H") != "17" & !format(hours, "%u") %in% c("6", "7")]
    for (period in c(1, 23)) expect_no_warning(warn_skipped_periods(futures, period))
    # Two trading days
    bars <- as.POSIXct("2024-01-02 09:30", tz = "UTC") + 300 * 0:77
    expect_no_warning(warn_skipped_periods(c(bars, bars + 86400), 12))
    # Months have different numbers of days
    expect_no_warning(warn_skipped_periods(m750_all$date, 12))
})

# ENGINE ARGUMENTS ----

test_that("prophet_reg() passes holidays to prophet", {
    skip_if_not_installed("prophet")

    hol <- as.Date(c("2020-02-14", "2020-07-04", "2020-12-24"))
    set.seed(1)
    df <- tibble::tibble(ds = seq(as.Date("2020-01-01"), by = "day", length.out = 400))
    df$y <- 10 + stats::rnorm(400, sd = 0.1) + 40 * (df$ds %in% hol)
    holidays <- data.frame(holiday = "event", ds = c(hol, as.Date("2021-02-14")))
    new <- tibble::tibble(ds = as.Date(c("2021-02-13", "2021-02-14")))

    suppressMessages({
        fit_fc <- prophet_reg() %>%
            parsnip::set_engine("prophet", holidays = holidays) %>%
            parsnip::fit(y ~ ds, df)
        direct <- prophet::prophet(df, holidays = holidays)
    })
    expect_equal(predict(fit_fc, new)$.pred, stats::predict(direct, new)$yhat)
    expect_gt(diff(predict(fit_fc, new)$.pred), 30)
})

test_that("prophet predictions keep their rows when clocks go back", {
    # 01:15 EDT comes before 01:00 EST, but not by the clock
    ds <- as.POSIXct("2023-11-05 04:00", tz = "UTC") + 900 * (0:11)
    attr(ds, "tzone") <- "America/New_York"
    clock <- as.numeric(as.POSIXct(format(ds, "%Y-%m-%d %H:%M:%S"), tz = "GMT"))
    expect_equal(prophet_clock_time(ds), clock)
    expect_identical(prophet_clock_time(m750_all$date), m750_all$date)
})

test_that("smooth outliers do not return in the forecast", {
    skip_if_not_installed("smooth")

    df <- tibble::tibble(
        date  = seq(as.Date("1949-01-01"), by = "month", length.out = 144),
        value = as.numeric(datasets::AirPassengers)
    )
    df$value[143] <- 900
    new <- tibble::tibble(date = seq(as.Date("1961-01-01"), by = "month", length.out = 3))

    fit_adam <- adam_reg(outliers_treatment = "use", seasonal_period = 12) %>%
        parsnip::set_engine("adam") %>%
        parsnip::fit(value ~ date, df)
    expect_true(all(predict(fit_adam, new)$.pred < 600))

    # With regressors the model formula does not name the outliers
    set.seed(1)
    df$x  <- stats::rnorm(144)
    new$x <- 0
    fit_x <- adam_reg(outliers_treatment = "use", seasonal_period = 12) %>%
        parsnip::set_engine("adam") %>%
        parsnip::fit(value ~ date + x, df)
    expect_true(all(predict(fit_x, new)$.pred < 600))

    fit_es <- exp_smoothing(seasonal_period = 12) %>%
        parsnip::set_engine("smooth_es", outliers = "use") %>%
        parsnip::fit(value ~ date, df)
    expect_true(all(suppressWarnings(predict(fit_es, new)$.pred) < 600))
    fit_es_x <- exp_smoothing(seasonal_period = 12) %>%
        parsnip::set_engine("smooth_es", outliers = "use") %>%
        parsnip::fit(value ~ date + x, df)
    expect_true(all(suppressWarnings(predict(fit_es_x, new)$.pred) < 600))
})

test_that("smooth_es models forecast after saveRDS()", {
    skip_if_not_installed("smooth")

    fit_es <- exp_smoothing(seasonal_period = 12) %>%
        parsnip::set_engine("smooth_es") %>%
        parsnip::fit(value ~ date, utils::head(m750_all, 294))
    file <- withr::local_tempfile()
    saveRDS(fit_es, file)
    new <- utils::tail(m750_all, 12)
    expect_equal(predict(readRDS(file), new), predict(fit_es, new))
})

test_that("adam engines accept select_order and orders vectors", {
    skip_if_not_installed("smooth")

    set.seed(1)
    x <- tibble::tibble(date = m750_all$date[1:120])
    y <- 100 + cumsum(stats::rnorm(120))
    sel <- adam_fit_impl(x, y, period = 1, model = "NNN", select_order = TRUE)
    expect_equal(smooth::modelType(sel$models$model_1), "NNN")
    expect_match(sel$models$model_1$model, "ARIMA")

    vec <- auto_adam_fit_impl(x, y, period = 1, model = "NNN", orders = c(0, 1, 1))
    expect_s3_class(vec, "Auto_adam_fit_impl")
})

test_that("logical regressors work with the forecast engines", {
    df <- m750_all
    df$promo <- rep_len(c(TRUE, FALSE, FALSE, TRUE, FALSE), nrow(df))
    df_num <- dplyr::mutate(df, promo = as.numeric(promo))
    spec <- arima_reg(non_seasonal_differences = 1) %>% parsnip::set_engine("arima")
    fit_lgl <- parsnip::fit(spec, value ~ date + promo, df[1:294, ])
    fit_num <- parsnip::fit(spec, value ~ date + promo, df_num[1:294, ])
    expect_equal(predict(fit_lgl, df[295:306, ])$.pred, predict(fit_num, df_num[295:306, ])$.pred)
})

test_that("seasonal_reg() handles missing values and periods without a season", {
    x <- m750_all["date"]
    y <- m750_all$value

    y_gap <- replace(y, 200, NA)
    expect_error(tbats_fit_impl(x, y_gap, period_1 = 12), "longest stretch")
    # stlm() interpolates
    gap <- stlm_arima_fit_impl(x, y_gap, period_1 = 12)
    expect_equal(
        predict(gap, x[1:6, ])[1:6],
        as.numeric(forecast::forecast(forecast::stlm(forecast::msts(y_gap, 12), method = "arima"), h = 6)$mean)
    )

    y_lead <- replace(y, 1:3, NA)
    lead   <- stlm_arima_fit_impl(x, y_lead, period_1 = 12)
    direct <- stlm_arima_fit_impl(x[-(1:3), ], y[-(1:3)], period_1 = 12)
    # The decomposition sees the season at another phase, so the values are close
    expect_equal(is.na(lead$data$.fitted), is.na(y_lead))
    expect_equal(lead$data$.fitted[-(1:3)], direct$data$.fitted, tolerance = 1e-3)
    expect_equal(lead$data$.actual, y_lead)

    expect_equal(
        stlm_ets_fit_impl(x, y, period_1 = 12, period_2 = "none")$data,
        stlm_ets_fit_impl(x, y, period_1 = 12)$data
    )
})

# CALIBRATION ----

test_that("actual values use the variables of the formula, not new parameters", {

    train <- m750_all[1:282, ]
    test  <- m750_all[283:306, ]

    fit_scaled <- lm_spec() %>% parsnip::fit(timetk::standardize_vec(value) ~ date, train)
    fit_auto   <- suppressMessages(lm_spec() %>% parsnip::fit(timetk::box_cox_vec(value) ~ date, train))
    for (model in list(fit_scaled, fit_auto)) {
        cal <- NULL
        expect_warning(
            cal <- suppressMessages(fc_calibrate(fc_table(model), test)),
            class = "fc_outcome_transform_estimated"
        )
        expect_true(all(is.na(cal$.calibration_data[[1]]$.actual)))
        expect_false(anyNA(cal$.calibration_data[[1]]$.prediction))
    }

    # parsnip finds only variables of the workspace on the left-hand side
    lam <- 0.5
    rlang::local_bindings(lam = lam, my_log = function(x) log(x) / 0.5, .env = globalenv())
    fit_lam <- lm_spec() %>% parsnip::fit(timetk::box_cox_vec(value, lam) ~ date, train)
    fit_fun <- lm_spec() %>% parsnip::fit(my_log(value) ~ date, train)
    cal <- expect_no_warning(fc_calibrate(fc_table(fit_lam, fit_fun), test))
    expect_equal(cal$.calibration_data[[1]]$.actual, (test$value^lam - 1) / lam)
    expect_equal(cal$.calibration_data[[2]]$.actual, log(test$value) / lam)
})

test_that("estimated outcome transformations are found in every form", {

    train <- m750_all[1:282, ]
    test  <- m750_all[283:306, ]
    forms <- list(
        timetk::standardize_vec(value) ~ date,
        timetk::normalize_vec(value) ~ date,
        I(value / value[1]) ~ date,
        I(value / max(value)) ~ date,
        I(value - min(value)) ~ date,
        I(value - stats::median(value)) ~ date,
        I(log(value) - mean(log(value))) ~ date,
        timetk::box_cox_vec(value) ~ date
    )
    actuals <- function(model, data) {
        suppressMessages(fc_calibrate(fc_table(model), data))$.calibration_data[[1]]$.actual
    }
    for (form in forms) {
        fit_p <- suppressMessages(lm_spec() %>% parsnip::fit(form, train))
        models <- list(fit_p)
        # hardhat takes no operators on the left-hand side
        if (!identical(rlang::f_lhs(form)[[1]], quote(I))) {
            models[[2]] <- suppressMessages(
                workflows::workflow(form, lm_spec()) %>% parsnip::fit(train)
            )
        }
        truth <- suppressMessages(rlang::eval_tidy(rlang::f_lhs(form), train))
        for (model in models) {
            expect_warning(out <- actuals(model, test), class = "fc_outcome_transform_estimated")
            expect_true(all(is.na(out)))
            # One row (standardize_vec() and normalize_vec() give NaN anyway)
            expect_true(is.na(suppressWarnings(actuals(model, test[1, ]))))
            # On the training data the parameters are the right ones
            out <- expect_no_warning(actuals(model, train))
            expect_equal(as.numeric(out), as.numeric(truth))
        }
    }

    # The parameter can come from another column, and a series can be mostly zero
    zeros   <- dplyr::mutate(m750_all, value = value * (seq_along(value) %% 3 == 0), cpi = seq_along(value))
    from_zero <- lm_spec() %>% parsnip::fit(I(value / mean(value)) ~ date, zeros[1:282, ])
    from_cpi  <- lm_spec() %>% parsnip::fit(I(value / mean(cpi)) ~ date, zeros[1:282, ])
    for (model in list(from_zero, from_cpi)) {
        expect_warning(actuals(model, zeros[283:306, ]), class = "fc_outcome_transform_estimated")
    }

    # Lags by date do not estimate anything
    by_date <- list(
        I(value - dplyr::lag(value, order_by = date)) ~ date,
        I(value - value[match(date - lubridate::years(1), date)]) ~ date
    )
    for (form in by_date) {
        fit_lag <- lm_spec() %>% parsnip::fit(form, train)
        expect_equal(
            as.numeric(expect_no_warning(actuals(fit_lag, test))),
            as.numeric(rlang::eval_tidy(rlang::f_lhs(form), test))
        )
    }

    # Neither do these
    for (form in list(log(value) ~ date, I(value / 1000) ~ date, timetk::diff_vec(value, silent = TRUE) ~ date)) {
        fit_p <- suppressWarnings(lm_spec() %>% parsnip::fit(form, train))
        truth <- as.numeric(rlang::eval_tidy(rlang::f_lhs(form), test))
        expect_equal(as.numeric(expect_no_warning(actuals(fit_p, test))), truth)
        if (identical(rlang::f_lhs(form)[[1]], quote(I))) next
        fit_w <- suppressWarnings(workflows::workflow(form, lm_spec()) %>% parsnip::fit(train))
        expect_equal(as.numeric(expect_no_warning(actuals(fit_w, test))), truth)
    }
})

test_that("calibration pairs rows when the recipe removes some", {

    df   <- dplyr::mutate(m750_all, x = as.numeric(seq_along(value)))
    test <- df[283:306, ]
    test$x[5] <- NA
    rec <- recipes::recipe(value ~ ., df[1:282, ]) %>%
        recipes::step_naomit(x, skip = FALSE)
    wf <- workflows::workflow(rec, lm_spec()) %>% parsnip::fit(df[1:282, ])

    for (rows in list(1:24, 4:5)) {
        cal <- NULL
        expect_warning(
            cal <- fc_calibrate(fc_table(wf), test[rows, ]),
            class = "fc_calibration_rows_removed"
        )
        kept <- setdiff(rows, 5)
        cal  <- cal$.calibration_data[[1]]
        expect_equal(cal$date, test$date[kept])
        expect_equal(cal$.actual, test$value[kept])
        expect_equal(cal$.prediction, predict(wf, test[kept, ])$.pred)
    }
})

test_that("actual rows keep their dates when a recipe sorts and removes rows", {

    set.seed(1)
    df <- dplyr::mutate(m750_all, x = stats::rnorm(dplyr::n()))
    rec <- recipes::recipe(value ~ ., df[1:282, ]) %>%
        recipes::step_arrange(x) %>%
        recipes::step_naomit(x, skip = FALSE)
    wf <- workflows::workflow(rec, lm_spec()) %>% parsnip::fit(df[1:282, ])

    actual <- df[200:282, ]
    actual$x[10] <- NA
    fcst <- fc_forecast(fc_table(wf), new_data = df[283:306, ], actual_data = actual)
    rows <- fcst[fcst$.key == "actual", ]
    expect_equal(rows$.value, m750_all$value[match(rows$.index, m750_all$date)])
    expect_setequal(rows$.index, actual$date)
})

test_that("grouped data calibrates and forecasts like ungrouped data", {

    df    <- timetk::m4_monthly
    train <- dplyr::filter(df, date < "2013-07-01")
    test  <- dplyr::filter(df, date >= "2013-07-01")
    fit_lm <- lm_spec() %>% parsnip::fit(value ~ date + id, train)

    cal   <- fc_calibrate(fc_table(fit_lm), test, id = "id")
    cal_g <- fc_calibrate(fc_table(fit_lm), dplyr::group_by(test, id), id = "id")
    expect_equal(cal_g$.calibration_data, cal$.calibration_data)
    expect_equal(
        fc_forecast(cal, new_data = dplyr::group_by(test, id), actual_data = dplyr::group_by(df, id)),
        fc_forecast(cal, new_data = test, actual_data = df)
    )
})

test_that("in-sample calibration warns about another outcome", {

    train <- m750_all[1:282, ]
    spec  <- arima_reg(non_seasonal_differences = 1) %>% parsnip::set_engine("arima")
    fit_arima <- parsnip::fit(spec, log(value) ~ date, train)

    expect_no_warning(fc_calibrate(fc_table(fit_arima), train))
    expect_warning(
        fc_calibrate(fc_table(fit_arima), dplyr::mutate(train, value = value * 2)),
        class = "fc_other_actuals"
    )
})

test_that("fc_refit() says when it drops case weights", {
    train <- m750_all[1:282, ]
    fit_w <- parsnip::fit(
        lm_spec(), value ~ date, train,
        case_weights = hardhat::importance_weights(seq_len(282))
    )
    fit_p <- parsnip::fit(lm_spec(), value ~ date, train)
    expect_warning(fc_refit(fc_table(fit_p, fit_w), train), "Model\\(s\\) 2", class = "fc_refit_drops_weights")
    expect_no_warning(fc_refit(fc_table(fit_p), train))
})

# RESULTS ----

test_that("fc_accuracy() says when a model did not predict every row", {

    cal <- fc_calibrate(fc_table(parsnip::fit(lm_spec(), value ~ date, m750_all[1:282, ])), m750_all[283:306, ])
    expect_no_warning(fc_accuracy(cal))
    cal$.calibration_data[[1]]$.prediction[1:5] <- NA
    expect_warning(fc_accuracy(cal), "no prediction for 5 of 24", class = "fc_partial_predictions")
})

test_that("a metric that fails leaves the other metrics", {

    fit_lm <- parsnip::fit(lm_spec(), value ~ date, m750_all[1:305, ])
    test   <- m750_all[306, ]
    acc    <- suppressWarnings(fc_accuracy(fc_table(fit_lm), new_data = test))
    expect_equal(acc$mae, abs(test$value - predict(fit_lm, test)$.pred))
    expect_true(is.na(acc$mase))
})

test_that("fc_residuals_test() accepts an id column named data", {

    df <- timetk::m4_monthly %>% dplyr::mutate(id = as.character(id))
    residuals_for <- function(name) {
        df <- dplyr::rename(df, !!name := id)
        fit_lm <- parsnip::fit(lm_spec(), value ~ date, df)
        fc_table(fit_lm) %>%
            fc_calibrate(dplyr::filter(df, date >= "2013-07-01"), id = name) %>%
            fc_residuals()
    }
    expect_equal(
        dplyr::rename(fc_residuals_test(residuals_for("data")), series = data),
        fc_residuals_test(residuals_for("series"))
    )
    expect_error(fc_residuals_test(residuals_for("shapiro_wilk")), "shapiro_wilk")
})

test_that("combine_fc_tables() keeps the refit dates in either order", {
    fit_lm  <- parsnip::fit(lm_spec(), value ~ date, m750_all[1:282, ])
    plain   <- fc_table(fit_lm)
    refit   <- fc_refit(plain, m750_all)
    expect_false(is.null(attr(combine_fc_tables(plain, refit), "fc_refit")))
    expect_equal(
        attr(combine_fc_tables(plain, refit), "fc_refit"),
        attr(combine_fc_tables(refit, plain), "fc_refit")
    )
    expect_null(attr(combine_fc_tables(plain, plain), "fc_refit"))

    # Both refit, on different dates
    short <- fc_refit(plain, m750_all[1:100, ])
    for (tbl in list(combine_fc_tables(short, refit), combine_fc_tables(refit, short))) {
        expect_warning(fc_calibrate(tbl, m750_all[283:306, ]), "24 of 24 rows")
    }
    # Dates between the two refits were not used
    late <- fc_refit(plain, m750_all[200:306, ])
    expect_no_warning(fc_calibrate(combine_fc_tables(short, late), m750_all[120:150, ]))
})

# NESTED ----

nested_small <- timetk::m4_monthly %>%
    dplyr::filter(id %in% c("M1", "M2")) %>%
    extend_timeseries(.id_var = id, .date_var = date, .length_future = 6) %>%
    nest_timeseries(.id_var = id, .length_future = 6)

test_that("nested accuracy problems are logged", {

    wf <- workflows::workflow(recipes::recipe(value ~ date, timetk::m4_monthly), lm_spec())
    nested <- split_nested_timeseries(nested_small, .length_test = 1)
    expect_warning(
        fits <- fc_nested_fit(nested, wf, control = control_nested_fit(allow_par = FALSE, verbose = FALSE)),
        "accuracy"
    )
    log <- extract_nested_error_report(fits)
    expect_equal(log$.stage, rep("accuracy", 2))
    expect_match(log$.error_desc, "mase", all = TRUE)
    expect_false(anyNA(extract_nested_test_accuracy(fits)$rmse))
})

test_that("fc_nested_select_best() stops when the best model was dropped before", {

    wf_lm  <- workflows::workflow(recipes::recipe(value ~ date, timetk::m4_monthly), lm_spec())
    wf_nai <- workflows::workflow(
        recipes::recipe(value ~ date, timetk::m4_monthly),
        naive_reg() %>% parsnip::set_engine("naive")
    )
    fits <- nested_small %>%
        split_nested_timeseries(.length_test = 6) %>%
        fc_nested_fit(wf_lm, wf_nai, control = control_nested_fit(allow_par = FALSE, verbose = FALSE))
    best  <- fc_nested_select_best(fits, "rmse", minimize = TRUE)
    worst <- suppressWarnings(fc_nested_select_best(fits, "rmse", minimize = FALSE))
    expect_false(any(is.na(worst$.model_tables[[1]]$.model_desc)))
    expect_error(suppressWarnings(fc_nested_select_best(best, "rmse", minimize = FALSE)), "already used")
    expect_no_error(fc_nested_select_best(best, "rmse"))
})

test_that("nested preparation takes quoted names and reports unused arguments", {

    df <- dplyr::filter(timetk::m4_monthly, id %in% c("M1", "M2"))
    expect_equal(
        extend_timeseries(df, "id", "date", 6),
        extend_timeseries(df, id, date, 6)
    )
    expect_warning(split_nested_timeseries(nested_small, 6, slice = 2), class = "fc_unused_dots")
    expect_error(split_nested_timeseries(nested_small, "6 months"), "number of rows")
})
