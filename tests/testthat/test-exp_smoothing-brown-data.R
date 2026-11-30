# ---- BROWN ENGINE: MISSING VALUES AND MISSING PERIODS ----
#
# Brown's method needs one observation per period. A missing outcome aborts
# in the engine (it gets there through fit_xy() and recipe workflows); the
# formula interface drops such rows first, and the missing periods they leave
# abort too. Calendars that are regular in rows but not in calendar time are
# not missing periods.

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
