# ---- BROWN ENGINE: MISSING VALUES AND MISSING PERIODS ----
#
# Brown's method needs one observation per period, in date order. A missing
# outcome aborts in the engine (it gets there through fit_xy() and recipe
# workflows); the formula interface drops such rows first, and the missing
# periods they leave abort too. Rows without a date, rows out of date order
# and repeated dates abort. Calendars that are regular in rows but not in
# calendar time are not missing periods.

brown_in_data <- function(n = 36, start = "2015-01-01", by = "month", seed = 3) {
    set.seed(seed)
    tibble::tibble(
        date  = seq(as.Date(start), by = by, length.out = n),
        value = 50 + 1.5 * seq_len(n) + stats::rnorm(n, sd = 2)
    )
}

brown_in_fit <- function(spec, data, path) {
    switch(path,
        fit     = fit(spec, value ~ date, data = data),
        fit_xy  = parsnip::fit_xy(spec, x = data[, "date"], y = data$value),
        formula_workflow = workflows::workflow() %>%
            workflows::add_model(spec) %>%
            workflows::add_formula(value ~ date) %>%
            fit(data),
        recipe_workflow = workflows::workflow() %>%
            workflows::add_model(spec) %>%
            workflows::add_recipe(recipes::recipe(value ~ date, data = data)) %>%
            fit(data)
    )
}


# MISSING VALUES AND MISSING PERIODS ----

test_that("brown aborts on a missing outcome through fit_xy(), a recipe workflow and the formula interface", {

    data <- brown_in_data()
    data$value[c(10, 20)] <- NA
    spec <- exp_smoothing() %>% parsnip::set_engine("brown")

    expect_error(brown_in_fit(spec, data, "fit_xy"), class = "fc_brown_missing_values")
    expect_error(brown_in_fit(spec, data, "fit_xy"), "2\\s+of\\s+36")
    expect_error(brown_in_fit(spec, data, "recipe_workflow"), class = "fc_brown_missing_values")

    # The formula interface drops the rows first, which leaves missing periods
    expect_error(brown_in_fit(spec, data, "fit"), class = "fc_brown_missing_periods")

    # Infinite values abort too
    data <- brown_in_data()
    data$value[5] <- Inf
    expect_error(brown_in_fit(spec, data, "fit_xy"), class = "fc_brown_data")
    expect_error(brown_in_fit(spec, data, "fit"), "1\\s+of\\s+36")
})

test_that("brown aborts on missing periods in the date index", {

    spec <- exp_smoothing() %>% parsnip::set_engine("brown")

    monthly <- brown_in_data(36)
    expect_error(fit(spec, value ~ date, data = monthly[-c(5, 6), ]), class = "fc_brown_missing_periods")
    expect_error(fit(spec, value ~ date, data = monthly[-c(5, 6), ]), "2\\s+missing")
    expect_error(
        parsnip::fit_xy(spec, x = monthly[-12, "date"], y = monthly$value[-12]),
        class = "fc_brown_missing_periods"
    )

    daily <- brown_in_data(120, by = "day")
    expect_error(fit(spec, value ~ date, data = daily[-c(30, 70, 71), ]), class = "fc_brown_missing_periods")

    weekly <- brown_in_data(60, by = "week")
    expect_error(fit(spec, value ~ date, data = weekly[-40, ]), class = "fc_brown_missing_periods")
})

test_that("brown aborts on rows missing at random, also on more than half of them", {

    # Many gaps are not a calendar: only gaps on weekdays or hours that the
    # series never uses are. Every third daily value missing, dropped by
    # the formula interface and by a recipe step.
    spec  <- exp_smoothing() %>% parsnip::set_engine("brown")
    daily <- tibble::tibble(
        date  = seq(as.Date("2024-01-01"), by = "day", length.out = 120),
        value = 100 + 0.5 * (1:120)
    )
    daily$value[seq(3, 120, by = 3)] <- NA
    err <- expect_error(fit(spec, value ~ date, data = daily), class = "fc_brown_missing_periods")
    expect_match(conditionMessage(err), "skip\\s+39\\s+periods")
    expect_error(
        workflows::workflow() %>%
            workflows::add_model(spec) %>%
            workflows::add_recipe(
                recipes::recipe(value ~ date, data = daily) %>% recipes::step_naomit(value, skip = FALSE)
            ) %>%
            fit(daily),
        class = "fc_brown_missing_periods"
    )

    # 30% of the days, and of the hours of three weeks, missing at random
    set.seed(6)
    days <- brown_in_data(300, by = "day")
    expect_error(fit(spec, value ~ date, data = days[sort(sample(300, 210)), ]), class = "fc_brown_missing_periods")
    hourly <- tibble::tibble(
        date  = as.POSIXct("2024-03-04", tz = "UTC") + 3600 * (0:503),
        value = 10 + 0.2 * (1:504)
    )
    expect_error(fit(spec, value ~ date, data = hourly[sort(sample(504, 353)), ]), class = "fc_brown_missing_periods")

    # 60% of the days, weeks and months missing: the median spacing is two
    # periods or more, and the step is still one period
    for (by in c("day", "week", "month")) {
        set.seed(7)
        data <- brown_in_data(200, by = by)
        data$value[sort(sample(2:199, 120))] <- NA
        expect_error(fit(spec, value ~ date, data = data), class = "fc_brown_missing_periods", info = by)
    }

    # Business days, which skip about as many days, fit: weekends are closed
    business <- days[!format(days$date, "%u") %in% c("6", "7"), ]
    expect_identical(fit(spec, value ~ date, data = business)$fit$models$model_1$n, nrow(business))
})

test_that("brown aborts on rows out of date order and on repeated dates", {

    spec    <- exp_smoothing() %>% parsnip::set_engine("brown")
    monthly <- brown_in_data(36)
    expect_identical(fit(spec, value ~ date, data = monthly)$fit$models$model_1$n, 36L)

    # Shuffled and reversed rows
    set.seed(4)
    shuffled <- monthly[sample(nrow(monthly)), ]
    for (path in c("fit", "fit_xy", "recipe_workflow")) {
        expect_error(brown_in_fit(spec, shuffled, path), class = "fc_brown_dates", info = path)
    }
    expect_error(brown_in_fit(spec, shuffled, "fit"), class = "fc_brown_data")
    expect_error(brown_in_fit(spec, shuffled, "fit"), "in\\s+date\\s+order")
    reversed <- monthly[36:1, ]
    expect_error(brown_in_fit(spec, reversed, "fit_xy"), class = "fc_brown_dates")
    expect_error(brown_in_fit(spec, reversed, "fit_xy"), format(monthly$date[35]), fixed = TRUE)

    # One repeated row, named in the message
    repeated <- monthly[c(1:20, 20, 21:36), ]
    expect_error(brown_in_fit(spec, repeated, "fit"), class = "fc_brown_dates")
    expect_error(brown_in_fit(spec, repeated, "fit"), format(monthly$date[20]), fixed = TRUE)

    # Two series stacked without an id, as they are and sorted by date
    stacked <- dplyr::bind_rows(monthly, brown_in_data(36, seed = 5))
    expect_error(brown_in_fit(spec, stacked, "fit"), class = "fc_brown_dates")
    expect_error(brown_in_fit(spec, stacked, "fit"), "fc_nested_fit", fixed = TRUE)
    stacked_sorted <- dplyr::arrange(stacked, date)
    expect_error(brown_in_fit(spec, stacked_sorted, "fit_xy"), class = "fc_brown_dates")

    # Date-times too
    hourly <- tibble::tibble(
        date  = as.POSIXct("2024-01-01 00:00:00", tz = "UTC") + 3600 * (0:47),
        value = 10 + 0.2 * (1:48)
    )
    expect_identical(fit(spec, value ~ date, data = hourly)$fit$models$model_1$n, 48L)
    expect_error(brown_in_fit(spec, hourly[c(1:10, 12, 11, 13:48), ], "fit"), class = "fc_brown_dates")
    expect_error(brown_in_fit(spec, hourly[c(1:10, 10, 11:48), ], "fit"), class = "fc_brown_dates")
})

test_that("brown aborts on rows without a date through fit_xy() and a recipe workflow", {

    spec    <- exp_smoothing(smooth_level = 0.3) %>% parsnip::set_engine("brown")
    monthly <- brown_in_data(36)

    # A spreadsheet total row at the bottom: no date, the column sum as value
    total <- dplyr::bind_rows(monthly, tibble::tibble(date = as.Date(NA), value = sum(monthly$value)))
    for (path in c("fit_xy", "recipe_workflow")) {
        expect_error(brown_in_fit(spec, total, path), class = "fc_brown_dates", info = path)
    }
    expect_error(brown_in_fit(spec, total, "fit_xy"), class = "fc_brown_data")
    expect_error(brown_in_fit(spec, total, "fit_xy"), "1\\s+of\\s+37\\s+dates\\s+is\\s+missing")

    # The formula interface drops the row before the engine
    expect_identical(brown_in_fit(spec, total, "fit")$fit$models$model_1$n, 36L)

    # An extra row without a date in the middle, and periods whose dates are
    # missing (not reported as skipped periods)
    extra <- monthly[c(1:20, 20, 21:36), ]
    extra$date[21] <- NA
    expect_error(brown_in_fit(spec, extra, "fit_xy"), class = "fc_brown_dates")
    expect_error(brown_in_fit(spec, extra, "recipe_workflow"), class = "fc_brown_dates")
    lost <- monthly
    lost$date[c(1, 12)] <- NA
    expect_error(brown_in_fit(spec, lost, "fit_xy"), class = "fc_brown_dates")
    expect_error(brown_in_fit(spec, lost, "fit_xy"), "2\\s+of\\s+36\\s+dates\\s+are\\s+missing")

    # Date-times too
    hourly <- tibble::tibble(
        date  = as.POSIXct("2024-01-01 00:00:00", tz = "UTC") + 3600 * (0:47),
        value = 10 + 0.2 * (1:48)
    )
    hourly$date[48] <- NA
    expect_error(brown_in_fit(spec, hourly, "fit_xy"), class = "fc_brown_dates")
})

test_that("brown accepts calendars that are regular in rows", {

    spec  <- exp_smoothing() %>% parsnip::set_engine("brown")
    days  <- function(from, n) seq(as.Date(from), by = "day", length.out = n)
    wday  <- function(d) as.POSIXlt(d)$wday

    calendars <- list(
        business_day = { d <- days("2023-01-02", 140); d[!wday(d) %in% c(0, 6)][1:90] },
        six_day_week = { d <- days("2023-01-02", 120); d[wday(d) != 0][1:90] },
        semi_monthly = sort(c(seq(as.Date("2020-01-01"), by = "month", length.out = 24),
                              seq(as.Date("2020-01-15"), by = "month", length.out = 24))),
        dekadal      = sort(c(seq(as.Date("2019-01-01"), by = "month", length.out = 24),
                              seq(as.Date("2019-01-11"), by = "month", length.out = 24),
                              seq(as.Date("2019-01-21"), by = "month", length.out = 24))),
        month_end    = seq(as.Date("2018-02-01"), by = "month", length.out = 48) - 1,
        quarterly    = seq(as.Date("2000-01-01"), by = "quarter", length.out = 40),
        intraday_sessions = {
            d <- days("2023-03-06", 21); d <- d[!wday(d) %in% c(0, 6)][1:15]
            as.POSIXct(paste(rep(format(d), each = 8), sprintf("%02d:00:00", 9:16)), tz = "UTC")
        },
        hourly_21_bars = {
            h <- as.POSIXct("2023-03-06 00:00:00", tz = "UTC") + 3600 * (0:(24 * 20 - 1))
            h[as.POSIXlt(h)$hour %in% 0:20]
        }
    )

    for (kind in names(calendars)) {
        idx  <- calendars[[kind]]
        n    <- length(idx)
        data <- tibble::tibble(date = idx, value = 20 + 0.3 * seq_len(n) + sin(seq_len(n)))
        model_fit <- fit(spec, value ~ date, data = data)
        expect_s3_class(model_fit$fit, "brown_fit_impl")
        expect_identical(model_fit$fit$models$model_1$n, n, info = kind)
    }
})

test_that("brown accepts calendars whose time stamps are a second off", {
    # Hourly bars from 09:00 to 16:00 and business days at 16:00, each time
    # stamp up to a second off: still calendars, not missing periods
    spec <- exp_smoothing() %>% parsnip::set_engine("brown")
    d    <- seq(as.Date("2024-03-04"), by = "day", length.out = 56)
    d    <- d[!format(d, "%u") %in% c("6", "7")]
    set.seed(8)
    jitter <- function(x) x + round(stats::runif(length(x), -1, 1), 1)
    calendars <- list(
        sessions = as.POSIXct(paste(rep(format(d), each = 8), sprintf("%02d:00:00", 9:16)), tz = "UTC"),
        closes   = as.POSIXct(paste(format(d), "16:00:00"), tz = "UTC")
    )
    for (kind in names(calendars)) {
        idx  <- jitter(calendars[[kind]])
        n    <- length(idx)
        data <- tibble::tibble(date = idx, value = 20 + 0.3 * seq_len(n) + sin(seq_len(n)))
        expect_identical(fit(spec, value ~ date, data = data)$fit$models$model_1$n, n, info = kind)
    }
})
