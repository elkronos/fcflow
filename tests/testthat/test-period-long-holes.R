# Seasonal periods of series, and of panels, whose dates have a long hole

rows_per <- function(idx, phrase = "1 year") {
    suppressMessages(parse_period_from_index(tibble::tibble(date = idx), phrase))
}
months_from <- function(from, n) seq(as.Date(from), by = "month", length.out = n)
days_from   <- function(from, n) as.Date(from) + seq_len(n) - 1
panel_of    <- function(...) {
    rows <- list(...)
    tibble::tibble(id = rep(paste0("S", seq_along(rows)), lengths(rows)), date = do.call(c, rows), value = 1)
}
snaive_period <- function(d, period) {
    spec <- parsnip::set_engine(naive_reg(id = "id", seasonal_period = period), "snaive")
    suppressMessages(parsnip::fit(spec, value ~ date + id, d))$fit$extras$period
}

test_that("a long hole does not change the period of a series", {
    long <- months_from("2010-01-01", 60)
    expect_equal(rows_per(long[-(25:42)]), 12)
    expect_equal(rows_per(long[-(25:42)], "auto"), 12)
    # Two years from July, 18 months without rows, and two more years
    expect_equal(rows_per(months_from("2010-07-01", 66)[-(25:42)]), 12)
    for (start in 1:12) for (n in c(12, 14, 18, 24)) for (hole in c(6, 9, 12, 18, 30)) {
        idx <- months_from(sprintf("2010-%02d-01", start), 2 * n + hole)[-(n + seq_len(hole))]
        expect_equal(rows_per(idx), 12)
    }
    quarters <- seq(as.Date("2010-01-01"), by = "quarter", length.out = 16)
    expect_equal(rows_per(quarters[c(1:6, 11:16)]), 4)
    expect_equal(rows_per(c(days_from("2020-01-06", 10), days_from("2020-01-29", 10)), "1 week"), 7)
    expect_equal(rows_per(c(days_from("2020-01-01", 45), days_from("2020-03-10", 45)), "1 month"), 31)
    # Several holes, and a row that is missing next to one
    expect_equal(rows_per(months_from("2010-01-01", 88)[c(1:24, 33:56, 65:88)]), 12)
    expect_equal(rows_per(months_from("2010-01-01", 40)[c(1:4, 6:14, 27:40)]), 12)
    # Business days
    business <- days_from("2015-01-01", 2500)
    business <- business[!format(business, "%u") %in% c("6", "7")]
    expect_equal(rows_per(business[c(1:300, 701:1000)]), 261)
})

test_that("a long hole between the series of a panel does not change its period", {
    a <- months_from("2010-01-01", 14)
    expect_equal(snaive_period(panel_of(a, months_from("2012-03-01", 14)), "1 year"), 12)
    for (n in c(14, 18, 24)) for (from in months_from("2011-01-01", 36)) {
        d <- panel_of(months_from("2010-01-01", n), months_from(as.Date(from, origin = "1970-01-01"), n))
        expect_equal(snaive_period(d, "1 year"), 12)
    }
    # A new series every second year
    cohorts <- do.call(panel_of, lapply(2010 + 2 * 0:4, function(year) months_from(paste0(year, "-03-01"), 14)))
    expect_equal(snaive_period(cohorts, "1 year"), 12)
    expect_equal(snaive_period(cohorts, "auto"), 12)
    weeks <- panel_of(days_from("2020-01-06", 10), days_from("2020-01-29", 10))
    expect_equal(snaive_period(weeks, "1 week"), 7)
})

test_that("gaps that recur are no holes", {
    daily   <- days_from("2016-01-01", 2192)
    weekday <- format(daily, "%u")
    month   <- format(daily, "%m")
    year    <- format(daily, "%Y")
    august  <- daily[month != "08"]
    expect_equal(rows_per(august), 334)
    expect_equal(rows_per(august, "1 week"), 7)
    # and next to a hole
    expect_equal(rows_per(august[!(august >= "2018-02-01" & august < "2019-05-01")]), 334)
    # Closed for a week at Easter, which moves
    easter <- as.Date(c("2016-03-27", "2017-04-16", "2018-04-01", "2019-04-21", "2020-04-12", "2021-04-04"))
    closed <- daily %in% (rep(easter, each = 7) + 0:6)
    expect_equal(rows_per(daily[!closed]), 358)
    # Every second weekend closed
    hourly    <- as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:1343
    alternate <- hourly[!(format(hourly, "%u") %in% c("6", "7") & as.integer(format(hourly, "%V")) %% 2 == 0)]
    expect_equal(rows_per(alternate, "2 weeks"), 288)
    # Ten days open, four days closed
    rota <- daily[(as.integer(daily) - 16801) %% 14 < 10]
    expect_equal(rows_per(rota, "2 weeks"), 10)
    expect_true(rows_per(rota, "1 week") < 7)
    # Longer days on Monday, Tuesday and Friday: the median of the week stays
    hours  <- as.POSIXlt(hourly)$hour
    market <- hourly[format(hourly, "%u") < "6" & hours >= 9 & hours < ifelse(format(hourly, "%u") %in% c("3", "4"), 15, 17)]
    expect_equal(rows_per(market, "1 day"), 8)
    # Stretches shorter than the period do not tell
    summer <- daily[month %in% c("06", "07", "08") & year %in% c("2016", "2017")]
    expect_equal(rows_per(summer), 92)
})

test_that("months next to a hole that are complete count", {
    # January 2021 is the only full month between the holes and the ends
    idx <- c(days_from("2020-12-20", 43), days_from("2021-04-10", 45))
    expect_equal(rows_per(idx, "1 month"), 31)
    # Data with one row per period or less has nothing to count
    expect_equal(rows_per(days_from("2020-01-01", 60)[-(20:40)], "1 day"), 1)
    expect_equal(rows_per(days_from("2020-01-01", 60)[c(1:20, 40, 60)], "1 day"), 1)
})

test_that("a hole of quarters does not change the period, at any length and start", {
    quarters <- seq(as.Date("2000-01-01"), by = "quarter", length.out = 40)
    # A year from April on is not complete, and one until October is
    expect_equal(rows_per(quarters[c(1:8, 14:21)]), 4)
    expect_equal(rows_per(quarters[c(1:8, 14:21)], "auto"), 4)
    expect_equal(snaive_period(panel_of(quarters[1:8], quarters[14:21]), "1 year"), 4)
    for (start in 0:3) for (n in c(5, 6, 7, 8, 12)) for (m in c(5, 7, 8)) for (hole in c(3, 4, 5, 7, 12)) {
        expect_equal(rows_per(quarters[start + c(seq_len(n), n + hole + seq_len(m))]), 4)
    }
})

test_that("a hole in data with weekends does not change the week", {
    daily    <- days_from("2015-01-01", 200)
    business <- daily[!format(daily, "%u") %in% c("6", "7")]
    six_days <- daily[format(daily, "%u") != "7"]
    # Two series without a missing row. The Fridays do not fill the hole.
    expect_equal(rows_per(business[c(2:19, 60:77)], "1 week"), 5)
    expect_equal(rows_per(business[c(2:19, 60:77)], "auto"), 5)
    expect_equal(rows_per(six_days[c(2:22, 72:92)], "1 week"), 6)
    for (start in 0:4) for (n in c(10, 15, 18)) for (hole in c(10, 20, 33)) {
        expect_equal(rows_per(business[start + c(seq_len(n), n + hole + seq_len(n))], "1 week"), 5)
    }
    hourly <- as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:1500
    shop   <- hourly[format(hourly, "%u") < "6" & as.POSIXlt(hourly)$hour %in% 9:17]
    for (start in c(0, 9, 18, 45)) expect_equal(rows_per(shop[start + c(1:100, 201:300)], "1 week"), 45)
})

test_that("several closed seasons a year, or closed days every month, are no holes", {
    daily  <- days_from("2014-01-01", 2922)
    month  <- format(daily, "%m")
    day    <- format(daily, "%m%d")
    monday <- format(daily, "%u") == "1"
    work   <- format(daily, "%u") < "6"
    xmas   <- day >= "1224" | day <= "0102"
    expect_equal(rows_per(daily[month != "08" & !xmas], "1 quarter"), 86)
    expect_equal(rows_per(daily[month != "08" & !xmas], "6 months"), 162)
    expect_equal(rows_per(daily[month != "08" & !xmas & work], "1 month"), 21)
    expect_equal(rows_per(daily[month != "08" & !xmas & work], "1 quarter"), 61)
    two_months <- !month %in% c("02", "08")
    expect_equal(rows_per(daily[two_months], "1 quarter"), 76)
    expect_equal(rows_per(daily[two_months & monday], "1 quarter"), 11)
    expect_equal(rows_per(daily[two_months & monday], "auto"), 11)
    # Rows on the first days of each month only
    expect_equal(rows_per(daily[format(daily, "%d") <= "07"], "1 week"), 4)
})
