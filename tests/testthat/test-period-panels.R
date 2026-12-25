# Seasonal period of a model of several series

panel_of <- function(a, b) {
    tibble::tibble(
        id    = rep(c("A", "B"), c(length(a), length(b))),
        date  = c(a, b),
        value = c(seq_along(a), seq_along(b)) + 0
    )
}
snaive_period <- function(d, period) {
    spec <- parsnip::set_engine(naive_reg(id = "id", seasonal_period = period), "snaive")
    suppressMessages(parsnip::fit(spec, value ~ date + id, d))$fit$extras$period
}
window_period <- function(d, size) {
    spec <- parsnip::set_engine(window_reg(id = "id", window_size = size), "window_function")
    suppressMessages(parsnip::fit(spec, value ~ date + id, d))$fit$extras$period
}

test_that("series on different dates have the period of one series", {
    monday <- as.Date("2020-01-06") + 7 * 0:155
    starts <- seq(as.Date("2018-01-01"), by = "month", length.out = 48)
    ends   <- seq(as.Date("2018-02-01"), by = "month", length.out = 48) - 1
    hours  <- as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:335
    expect_no_warning({
        expect_equal(snaive_period(panel_of(monday, monday + 1), "1 year"), 52)
        expect_equal(snaive_period(panel_of(monday, monday + 1), "auto"), 13)
        expect_equal(snaive_period(panel_of(starts, ends), "1 year"), 12)
        expect_equal(snaive_period(panel_of(starts, ends), "auto"), 12)
        expect_equal(window_period(panel_of(starts, ends), "1 year"), 12)
        expect_equal(snaive_period(panel_of(hours, hours + 1800), "1 day"), 24)
    })
})

test_that("series that share dates are counted together", {
    daily    <- as.Date("2023-01-02") + 0:139
    business <- daily[!format(daily, "%u") %in% c("6", "7")]
    expect_no_warning({
        expect_equal(snaive_period(panel_of(business, daily), "1 week"), 7)
        expect_equal(snaive_period(panel_of(business, business), "1 week"), 5)
        # Every second day, with a link to the other days
        expect_equal(snaive_period(panel_of(daily[c(TRUE, FALSE)], daily[-1]), "1 week"), 7)
    })
})

test_that("series that share a calendar are counted together", {
    monthly <- seq(as.Date("2018-01-01"), by = "month", length.out = 60)
    daily   <- as.Date("2023-01-02") + 0:139
    set.seed(1)
    expect_no_warning(class = "fc_mixed_periods", {
        expect_equal(snaive_period(panel_of(monthly, monthly), "auto"), 12)
        expect_equal(snaive_period(panel_of(monthly, monthly[40:60]), "1 year"), 12)
        # Short series complete each other
        expect_equal(snaive_period(panel_of(monthly[1:24], monthly[25:48]), "auto"), 12)
        # Rows on some days only
        expect_equal(snaive_period(panel_of(daily[stats::runif(140) < 0.6], daily[stats::runif(140) < 0.6]), "1 week"), 7)
    })
})

test_that("series on different weekdays have the period of one series", {
    daily   <- as.Date("2020-01-06") + 0:279
    on      <- function(days) daily[format(daily, "%u") %in% days]
    expect_no_warning(expect_equal(snaive_period(panel_of(on(c(1, 3, 5)), on(c(2, 4, 6))), "1 week"), 3))
    d <- panel_of(on(c(1, 3, 5)), on(c(2, 4)))
    expect_warning(expect_equal(snaive_period(d, "1 week"), 3), "per season: 2, 3.", fixed = TRUE, class = "fc_mixed_periods")
    expect_warning(expect_equal(window_period(d, "1 week"), 3), class = "fc_mixed_periods")
    expect_no_warning(snaive_period(d, 7))
})

test_that("rows missing at random do not change the period of a panel", {
    panel <- function(dates, n_series, missing) {
        set.seed(1)
        rows <- lapply(seq_len(n_series), function(i) dates[stats::runif(length(dates)) >= missing])
        tibble::tibble(id = rep(paste0("S", seq_len(n_series)), lengths(rows)), date = do.call(c, rows), value = 1)
    }
    weekly  <- as.Date("2020-01-06") + 7 * 0:155
    daily   <- as.Date("2020-01-01") + 0:1095
    monthly <- seq(as.Date("2018-01-01"), by = "month", length.out = 48)
    expect_no_warning(class = "fc_mixed_periods", for (missing in c(0.05, 0.1, 0.2, 0.5)) {
        expect_equal(window_period(panel(weekly, 20, missing), "1 year"), 52)
        expect_equal(window_period(panel(daily, 20, missing), "1 year"), 365)
        expect_equal(window_period(panel(daily, 20, missing), "1 month"), 31)
        expect_equal(window_period(panel(daily[1:90], 200, missing), "1 week"), 7)
        expect_equal(window_period(panel(monthly, 20, missing), "1 year"), 12)
    })
})

test_that("missing dates and months of several series are accepted", {
    monthly <- c(NA, 2018 + 1:47 / 12, 2018 + 0:47 / 12)
    x <- tibble::tibble(id = rep(c("A", "B"), each = 48), date = structure(monthly, class = "yearmon"))
    spec <- parsnip::set_engine(naive_reg(id = "id", seasonal_period = "1 year"), "snaive")
    fit  <- suppressWarnings(suppressMessages(parsnip::fit_xy(spec, x[c("date", "id")], seq_len(96) + 0)))
    expect_equal(fit$fit$extras$period, 12)
})

test_that("series on different anchors that share some dates have the period of one series", {
    ends     <- seq(as.Date("2018-02-01"), by = "month", length.out = 60) - 1
    starts   <- seq(as.Date("2018-01-01"), by = "month", length.out = 60)
    weekday  <- function(x) as.integer(format(x, "%u"))
    last     <- ends - pmax(weekday(ends) - 5, 0)
    first    <- starts + c(0, 0, 0, 0, 0, 2, 1)[weekday(starts)]
    monday   <- as.Date("2019-01-07") + 7 * 0:207
    # Holidays move four Mondays to Tuesday
    moved    <- replace(monday, c(16, 69, 120, 172), monday[c(16, 69, 120, 172)] + 1)
    expect_no_warning({
        for (period in c("auto", "1 year")) {
            expect_equal(snaive_period(panel_of(ends, last), period), 12)
            expect_equal(snaive_period(panel_of(starts, first), period), 12)
            expect_equal(snaive_period(panel_of(ends[-20], last[-35]), period), 12)
        }
        expect_equal(window_period(panel_of(ends, last), "1 year"), 12)
        expect_equal(snaive_period(panel_of(moved, monday + 1), "1 year"), 52)
    })
    # A series on some dates of a denser one is part of its calendar
    expect_no_warning(expect_equal(window_period(panel_of(starts, as.Date("2018-01-01") + 0:1825), "1 year"), 365))
    expect_no_warning(expect_equal(window_period(panel_of(starts, starts[c(TRUE, FALSE, FALSE)]), "1 year"), 12))
    # Rows missing at random
    set.seed(1)
    some <- function(x, missing) x[stats::runif(length(x)) >= missing]
    expect_no_warning(class = "fc_mixed_periods", for (missing in c(0.1, 0.3)) {
        dates <- lapply(rep(list(ends, last), 10), some, missing)
        d     <- tibble::tibble(id = rep(paste0("S", 1:20), lengths(dates)), date = do.call(c, dates), value = 1)
        expect_equal(window_period(d, "1 year"), 12)
        # Mondays, a few of them a day late, and Tuesdays
        dates <- lapply(1:20, function(i) some(if (i > 10) monday + 1 else monday + (stats::runif(208) < 0.02), missing / 2))
        d     <- tibble::tibble(id = rep(paste0("S", 1:20), lengths(dates)), date = do.call(c, dates), value = 1)
        expect_equal(window_period(d, "1 year"), 52)
    })
})

test_that("a short series does not change the automatic season of a panel", {
    starts <- function(from, n) seq(as.Date(from), by = "month", length.out = n)
    ends   <- function(from, n) starts(from, n + 1)[-1] - 1
    panel  <- function(long, short, n) {
        rows <- c(list(long), rep(list(short), n))
        tibble::tibble(id = rep(paste0("S", seq_along(rows)), lengths(rows)), date = do.call(c, rows), value = 1)
    }
    times <- as.POSIXct("2024-01-01", tz = "UTC") + 900 * 0:1343
    expect_no_warning({
        expect_equal(snaive_period(panel(starts("2019-01-01", 60), ends("2022-01-01", 24), 5), "auto"), 12)
        expect_equal(snaive_period(panel(ends("2019-01-01", 60), starts("2022-01-01", 24), 5), "auto"), 12)
        expect_equal(snaive_period(panel(starts("2020-01-01", 48), ends("2021-07-01", 30), 1), "auto"), 12)
        expect_equal(snaive_period(panel(times, times[1153:1344] + 60, 10), "auto"), 96)
    })
})

test_that("weekly and monthly series in one panel give a warning", {
    monthly <- seq(as.Date("2018-01-01"), by = "month", length.out = 60)
    d       <- panel_of(monthly, as.Date("2018-01-02") + 7 * 0:259)
    expect_warning(expect_equal(snaive_period(d, "auto"), 13), "per season: 12, 13.", fixed = TRUE, class = "fc_mixed_periods")
})

test_that("series with a few rows keep the period of all dates", {
    dates <- function(from, n, by = "day") seq(as.Date(from), by = by, length.out = n)
    daily <- dates("2023-01-02", 210)
    hours <- as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:499
    of    <- function(...) {
        rows <- list(...)
        tibble::tibble(id = rep(paste0("S", seq_along(rows)), lengths(rows)), date = do.call(c, rows), value = 1)
    }
    singles <- function(x) do.call(of, lapply(seq_along(x), function(i) x[i]))
    panels  <- list(
        # New products: one row on a date that the other series do not have
        of(daily, daily, max(daily) + 1, max(daily) + 1),
        of(dates("2022-01-03", 104, "week"), as.Date("2023-12-26"), as.Date("2023-12-26")),
        of(daily[format(daily, "%u") < "6"], as.Date("2023-07-01"), as.Date("2023-07-01"), as.Date("2023-07-02")),
        of(hours, hours[400] + 1800, hours[400] + 1800),
        # Nothing but short series
        singles(as.Date("2024-01-01") + c(1:19, 1)),
        singles(dates("2024-01-01", 24, "month")),
        of(daily[1:2], daily[2:3] + 40, daily[5]),
        of(daily[1:3], daily[1:3] + 30, daily[1:3] + 90),
        of(daily[c(1, 40, 80)], daily[c(5, 50, 100)])
    )
    expect_no_warning(class = "fc_mixed_periods", for (d in panels) for (period in c("auto", "1 week", "1 month", "1 year")) {
        joint <- max(round(suppressMessages(parse_period_from_index(d["date"], period))), 1)
        expect_equal(suppressWarnings(snaive_period(d, period)), joint)
    })
    # Missing dates
    expect_equal(suppressWarnings(window_period(of(rep(daily, 2), c(NA, daily[1])), "1 week")), 7)
})

test_that("a model of a panel can be refitted with new series", {
    daily <- as.Date("2023-01-02") + 0:199
    d     <- panel_of(daily, daily)
    new   <- rbind(d, tibble::tibble(id = c("C", "D"), date = max(daily) + 1, value = 5))
    spec  <- parsnip::set_engine(naive_reg(id = "id"), "snaive")
    table <- fc_table(suppressMessages(parsnip::fit(spec, value ~ date + id, d)))
    refit <- suppressWarnings(suppressMessages(fc_refit(table, new)))
    expect_equal(refit$.model[[1]]$fit$extras$period, 7)
})
