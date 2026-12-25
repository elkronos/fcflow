# Seasonal periods of series with missing rows

rows_per <- function(idx, phrase = "auto") {
    suppressMessages(parse_period_from_index(tibble::tibble(date = idx), phrase))
}
quietly <- function(expr) suppressWarnings(suppressMessages(expr))

# Every period after one interior row is dropped
drop_one <- function(idx, phrase) {
    unique(vapply(2:(length(idx) - 1), function(i) rows_per(idx[-i], phrase), numeric(1)))
}

test_that("a missing row does not change the period of a short series", {
    for (month in c(1, 2, 7)) {
        monthly <- seq(as.Date(sprintf("2020-%02d-01", month)), by = "month", length.out = 48)
        for (n in c(24, 36, 48)) expect_equal(drop_one(monthly[1:n], "1 year"), 12)
        for (n in c(36, 48)) expect_equal(drop_one(monthly[1:n], "auto"), 12)
    }
    quarterly <- seq(as.Date("2015-01-01"), by = "quarter", length.out = 16)
    for (n in c(8, 12, 16)) expect_equal(drop_one(quarterly[1:n], "1 year"), 4)
    daily <- as.Date("2024-01-01") + 0:27
    for (n in c(14, 21, 28)) expect_equal(drop_one(daily[1:n], "1 week"), 7)
    hourly <- as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:71
    for (n in c(48, 72)) expect_equal(drop_one(hourly[1:n], "1 day"), 24)
    weekly <- as.Date("2020-01-06") + 7 * 0:155
    expect_equal(rows_per(weekly[-c(30, 70, 71, 110)], "1 year"), 52)
    # Business days: the weekend is not missing
    business <- daily[!format(daily, "%u") %in% c("6", "7")]
    expect_equal(drop_one(business[1:15], "1 week"), 5)
})

test_that("several missing rows do not change the period", {
    monthly <- seq(as.Date("2020-01-01"), by = "month", length.out = 48)
    expect_equal(rows_per(monthly[-c(4, 15, 18, 29, 40)], "1 year"), 12)
    daily <- as.Date("2020-01-01") + 0:1095
    expect_equal(rows_per(daily[-(500:511)], "1 year"), 365)
})

test_that("gaps that recur stay out of the period", {
    monthly <- seq(as.Date("2020-01-01"), by = "month", length.out = 48)
    expect_equal(rows_per(monthly[!format(monthly, "%m") %in% c("07", "08")], "1 year"), 10)

    daily   <- as.Date("2020-01-01") + 0:1460
    weekday <- format(daily, "%u")
    expect_equal(rows_per(daily[weekday != "7"][1:12], "1 week"), 6)
    expect_equal(rows_per(daily[!weekday %in% c("6", "7")][1:15], "auto"), 5)
    expect_equal(rows_per(daily[format(daily, "%m-%d") != "12-25"], "1 year"), 364)
    expect_equal(rows_per(daily[format(daily, "%m") %in% c("05", "06", "07", "08", "09")], "1 year"), 153)

    # February 29 is in a closed season
    summer <- seq(as.Date("2023-05-01"), as.Date("2025-09-30"), by = "day")
    summer <- summer[format(summer, "%m") %in% c("05", "06", "07", "08", "09")]
    expect_equal(rows_per(summer, "1 year"), 153)

    # Holidays, one of which moves
    holiday <- format(daily, "%m-%d") %in% c("01-01", "12-25") |
        (format(daily, "%m") == "11" & weekday == "4" & as.integer(format(daily, "%d")) %in% 22:28)
    expect_equal(rows_per(daily[!holiday], "1 year"), 362)
    expect_equal(rows_per(daily[!holiday & !weekday %in% c("6", "7")], "1 year"), 259)

    # Open every second weekend
    alternate <- daily[!(weekday %in% c("6", "7") & as.integer(daily - daily[1]) %/% 7 %% 2 == 0)]
    for (n in c(20, 40, 100)) expect_equal(rows_per(alternate[1:n], "2 weeks"), 12)

    hourly <- as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:671
    market <- hourly[as.POSIXlt(hourly)$hour %in% 9:16 & !format(hourly, "%u") %in% c("6", "7")]
    expect_equal(rows_per(market, "1 day"), 8)
    expect_equal(rows_per(market, "1 week"), 40)
    expect_equal(rows_per(market[-12], "1 day"), 8)
})

test_that("snaive keeps a season of 12 when a missing outcome is dropped", {
    d <- tibble::tibble(date = seq(as.Date("2020-01-01"), by = "month", length.out = 48), value = 1:48 + 0)
    d$value[30] <- NA
    spec <- parsnip::set_engine(naive_reg(seasonal_period = "1 year"), "snaive")
    fit  <- quietly(parsnip::fit(spec, value ~ date, d))
    expect_equal(fit$fit$extras$period, 12)
})
