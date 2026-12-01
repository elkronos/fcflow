# fc_check_data(): one report of data problems per series
#
# Business days, 6-day weeks, Mon/Wed/Fri, intraday sessions, month ends and
# fixed days of the month (semi-monthly, dekadal) are calendars, not missing
# periods. The calendar rules follow the shared time helpers in
# R/utils-time-step.R.

cd_days <- function(from, n) seq(as.Date(from), by = "day", length.out = n)
cd_wday <- function(d) as.POSIXlt(d)$wday  # 0 = Sunday

cd_cols <- c(
    "n_obs", "start", "end", "step", "calendar", "irregular",
    "n_duplicated_dates", "n_missing_periods", "n_na_date", "n_na_value",
    "constant", "short", "n_future", "future_overlap", "future_gap",
    "xregs_missing", "issues"
)

# Five daily series of 30 days: a is clean, b misses 3 days, c has 2
# duplicated dates, 2 missing values and a missing date, d is constant and e
# is short
cd_panel <- function() {
    d <- cd_days("2023-01-01", 30)
    dplyr::bind_rows(
        tibble::tibble(id = "a", date = d, value = as.numeric(1:30)),
        tibble::tibble(id = "b", date = d[-c(10, 11, 20)], value = as.numeric(1:27)),
        tibble::tibble(
            id    = "c",
            date  = c(d[1:28], d[5], d[6], NA),
            value = c(1:26, NA, NA, 1, 2, 3)
        ),
        tibble::tibble(id = "d", date = d, value = 5),
        tibble::tibble(id = "e", date = d[1:5], value = as.numeric(1:5))
    )
}

cd_index <- function(kind) {
    ny <- "America/New_York"
    switch(kind,
        business_day = { d <- cd_days("2023-01-02", 140); d[!cd_wday(d) %in% c(0, 6)][1:90] },
        six_day_week = { d <- cd_days("2023-01-02", 120); d[cd_wday(d) != 0][1:90] },
        mon_wed_fri  = { d <- cd_days("2023-01-02", 200); d[cd_wday(d) %in% c(1, 3, 5)][1:78] },
        tue_thu      = { d <- cd_days("2023-01-02", 250); d[cd_wday(d) %in% c(2, 4)][1:60] },
        semi_monthly = sort(c(seq(as.Date("2020-01-01"), by = "month", length.out = 24),
                              seq(as.Date("2020-01-15"), by = "month", length.out = 24))),
        mid_month_end = sort(c(seq(as.Date("2020-01-15"), by = "month", length.out = 24),
                               seq(as.Date("2020-02-01"), by = "month", length.out = 24) - 1)),
        dekadal      = sort(c(seq(as.Date("2019-01-01"), by = "month", length.out = 24),
                              seq(as.Date("2019-01-11"), by = "month", length.out = 24),
                              seq(as.Date("2019-01-21"), by = "month", length.out = 24))),
        month_end    = seq(as.Date("2020-02-01"), by = "month", length.out = 36) - 1,
        quarterly    = seq(as.Date("2015-01-01"), by = "quarter", length.out = 20),
        yearly       = seq(as.Date("2000-01-01"), by = "year", length.out = 12),
        weekly       = seq(as.Date("2021-01-03"), by = "week", length.out = 60),
        daily        = cd_days("2023-01-01", 90),
        intraday_sessions = {
            d <- cd_days("2023-03-06", 21); d <- d[!cd_wday(d) %in% c(0, 6)][1:15]
            as.POSIXct(paste(rep(format(d), each = 8), sprintf("%02d:00:00", 9:16)), tz = "UTC")
        },
        # Half-hour bars from 9:30 to 15:30 in New York, across the clock change of
        # 12 March 2023
        intraday_ny = {
            d <- cd_days("2023-03-01", 24); d <- d[!cd_wday(d) %in% c(0, 6)]
            bars <- sprintf("%02d:%02d:00", rep(9:15, each = 2), c(0, 30))[-1]
            as.POSIXct(paste(rep(format(d), each = 13), bars), tz = ny)
        },
        daily_ny = as.POSIXct(paste(format(cd_days("2023-02-20", 60)), "00:00:00"), tz = ny),
        business_day_ny = {
            d <- cd_days("2023-02-20", 60); d <- d[!cd_wday(d) %in% c(0, 6)]
            as.POSIXct(paste(format(d), "00:00:00"), tz = ny)
        },
        hourly_ny      = seq(as.POSIXct("2023-03-10 00:00:00", tz = ny), by = "hour", length.out = 96),
        hourly_ny_fall = seq(as.POSIXct("2023-11-03 00:00:00", tz = ny), by = "hour", length.out = 96)
    )
}

cd_calendars <- tibble::tribble(
    ~kind,               ~calendar,         ~step,
    "business_day",      "weekly closures", "1 day",
    "six_day_week",      "weekly closures", "1 day",
    "mon_wed_fri",       "weekly closures", "1 day",
    "tue_thu",           "weekly closures", "1 day",
    "semi_monthly",      "days of month",   "2 per month",
    "mid_month_end",     "days of month",   "2 per month",
    "dekadal",           "days of month",   "3 per month",
    "month_end",         "regular",         "1 month",
    "quarterly",         "regular",         "3 months",
    "yearly",            "regular",         "1 year",
    "weekly",            "regular",         "1 week",
    "daily",             "regular",         "1 day",
    "intraday_sessions", "weekly closures", "1 hour",
    "intraday_ny",       "weekly closures", "30 minutes",
    "daily_ny",          "regular",         "1 day",
    "business_day_ny",   "weekly closures", "1 day",
    "hourly_ny",         "regular",         "1 hour",
    "hourly_ny_fall",    "regular",         "1 hour"
)

cd_series <- function(kind) {
    idx <- cd_index(kind)
    tibble::tibble(date = idx, value = seq_along(idx) + 0.5)
}


# ONE SERIES ----

test_that("fc_check_data() reports one clean series without an id", {
    data <- tibble::tibble(date = cd_days("2023-01-01", 30), value = as.numeric(1:30))
    x    <- fc_check_data(data, date, .value = value)

    expect_s3_class(x, "fc_data_check")
    expect_s3_class(x, "tbl_df")
    expect_identical(names(x), cd_cols)
    expect_identical(nrow(x), 1L)
    expect_identical(x$n_obs, 30L)
    expect_identical(x$start, as.Date("2023-01-01"))
    expect_identical(x$end, as.Date("2023-01-30"))
    expect_identical(x$step, "1 day")
    expect_identical(x$calendar, "regular")
    expect_identical(x$irregular, FALSE)
    expect_identical(x$n_duplicated_dates, 0L)
    expect_identical(x$n_missing_periods, 0L)
    expect_identical(x$n_na_date, 0L)
    expect_identical(x$n_na_value, 0L)
    expect_identical(x$constant, FALSE)
    expect_identical(x$short, FALSE)
    expect_identical(x$n_future, NA_integer_)
    expect_identical(x$future_overlap, NA)
    expect_identical(x$future_gap, NA)
    expect_identical(x$xregs_missing, NA_character_)
    expect_identical(x$issues, "")

    expect_identical(attr(x, "date_var"), "date")
    expect_null(attr(x, "id_var"))
    expect_identical(attr(x, "value_var"), "value")
    expect_identical(attr(x, "xregs"), character())
    expect_identical(attr(x, "min_n"), 10L)
    expect_identical(attr(x, "future"), FALSE)

    # Without .value the value checks are NA
    y <- fc_check_data(data, date)
    expect_identical(y$n_na_value, NA_integer_)
    expect_identical(y$constant, NA)
    expect_identical(y$issues, "")
    expect_null(attr(y, "value_var"))
})

test_that("fc_check_data() accepts column names as strings", {
    data <- cd_panel()
    expect_identical(
        fc_check_data(data, "date", "id", "value"),
        fc_check_data(data, date, id, value)
    )
})


# PANELS AND IDS ----

test_that("fc_check_data() reports the problems of each series of a panel", {
    x <- fc_check_data(cd_panel(), date, id, value)

    expect_identical(names(x), c("id", cd_cols))
    expect_identical(x$id, c("a", "b", "c", "d", "e"))
    expect_identical(x$n_obs, c(30L, 27L, 31L, 30L, 5L))
    expect_identical(x$start, rep(as.Date("2023-01-01"), 5))
    expect_identical(x$end, as.Date(c("2023-01-30", "2023-01-30", "2023-01-28", "2023-01-30", "2023-01-05")))
    expect_identical(x$step, rep("1 day", 5))
    expect_identical(x$calendar, rep("regular", 5))
    expect_identical(x$irregular, rep(FALSE, 5))
    expect_identical(x$n_duplicated_dates, c(0L, 0L, 2L, 0L, 0L))
    expect_identical(x$n_missing_periods, c(0L, 3L, 0L, 0L, 0L))
    expect_identical(x$n_na_date, c(0L, 0L, 1L, 0L, 0L))
    expect_identical(x$n_na_value, c(0L, 0L, 2L, 0L, 0L))
    expect_identical(x$constant, c(FALSE, FALSE, FALSE, TRUE, FALSE))
    expect_identical(x$short, c(FALSE, FALSE, FALSE, FALSE, TRUE))
    expect_identical(x$issues, c(
        "", "missing periods", "NA dates, duplicated dates, NA values", "constant", "short"
    ))
    expect_identical(attr(x, "id_var"), "id")
})

test_that("fc_check_data() compares min_n with the dates that have a value", {
    x <- fc_check_data(cd_panel(), date, id, value, min_n = 27)
    # c has 28 dates, 26 of them with a value
    expect_identical(x$short, c(FALSE, FALSE, TRUE, FALSE, TRUE))

    # Without .value every date counts
    y <- fc_check_data(cd_panel(), date, id, min_n = 28)
    expect_identical(y$short, c(FALSE, TRUE, FALSE, FALSE, TRUE))
    expect_identical(attr(y, "min_n"), 28)
})

test_that("fc_check_data() keeps the type of character, factor and numeric ids", {
    cd_ids <- function(ids) {
        tibble::tibble(
            id    = rep(ids, each = 12),
            date  = rep(cd_days("2023-01-01", 12), length(ids)),
            value = as.numeric(seq_len(12 * length(ids)))
        )
    }

    # Strings sort in the C locale
    x <- fc_check_data(cd_ids(c("b", "B", "a")), date, id, value)
    expect_identical(x$id, c("B", "a", "b"))

    # Factors keep their levels and sort by them; unused levels have no row
    f <- factor(c("z", "y", "x"), levels = c("w", "z", "y", "x"))
    x <- fc_check_data(cd_ids(f), date, id, value)
    expect_identical(x$id, factor(c("z", "y", "x"), levels = c("w", "z", "y", "x")))

    x <- fc_check_data(cd_ids(c(3L, 1L, 2L)), date, id, value)
    expect_identical(x$id, 1:3)

    x <- fc_check_data(cd_ids(c(2.5, 1)), date, id, value)
    expect_identical(x$id, c(1, 2.5))

    # A missing id is one series, sorted last
    x <- fc_check_data(cd_ids(c("b", NA, "a")), date, id, value)
    expect_identical(x$id, c("a", "b", NA))
    expect_identical(x$n_obs, rep(12L, 3))
    expect_identical(x$issues, rep("", 3))
})

test_that("fc_check_data() uses the grouping column of grouped data as the id", {
    data <- cd_panel()
    expect_identical(
        fc_check_data(dplyr::group_by(data, id), date, .value = value),
        fc_check_data(data, date, id, value)
    )
    expect_error(
        fc_check_data(dplyr::group_by(dplyr::mutate(data, k = 1), id, k), date),
        "one grouping column"
    )
})

test_that("fc_check_data() reports series without dates, values or enough rows", {
    data <- tibble::tibble(
        id    = c("one", rep("allna", 3), rep("nadate", 3)),
        date  = c(as.Date("2023-01-01"), cd_days("2023-01-01", 3), as.Date(rep(NA, 3))),
        value = c(1, NA, NA, NA, 1, 2, 3)
    )
    x <- fc_check_data(data, date, id, value)

    expect_identical(x$id, c("allna", "nadate", "one"))
    expect_identical(x$n_obs, c(3L, 3L, 1L))
    expect_identical(x$start, as.Date(c("2023-01-01", NA, "2023-01-01")))
    expect_identical(x$end, as.Date(c("2023-01-03", NA, "2023-01-01")))
    expect_identical(x$step, c("1 day", NA, NA))
    expect_identical(x$calendar, c("regular", NA, NA))
    expect_identical(x$irregular, c(FALSE, NA, NA))
    expect_identical(x$n_missing_periods, c(0L, NA, NA))
    expect_identical(x$n_na_date, c(0L, 3L, 0L))
    expect_identical(x$n_na_value, c(3L, 0L, 0L))
    expect_identical(x$constant, c(NA, FALSE, NA))
    expect_identical(x$short, c(TRUE, TRUE, TRUE))
    expect_identical(x$issues, c("NA values, short", "NA dates, short", "short"))
})


# CALENDARS ----

test_that("fc_check_data() does not count calendar gaps as missing periods", {
    for (i in seq_len(nrow(cd_calendars))) {
        kind <- cd_calendars$kind[i]
        x    <- fc_check_data(cd_series(kind), date, .value = value)
        info <- paste("calendar:", kind)
        expect_identical(x$calendar, cd_calendars$calendar[i], info = info)
        expect_identical(x$step, cd_calendars$step[i], info = info)
        expect_identical(x$n_missing_periods, 0L, info = info)
        expect_identical(x$n_duplicated_dates, 0L, info = info)
        expect_identical(x$irregular, FALSE, info = info)
        expect_identical(x$issues, "", info = info)
    }
})

test_that("fc_check_data() counts a missing row on every calendar", {
    for (i in seq_len(nrow(cd_calendars))) {
        kind <- cd_calendars$kind[i]
        data <- cd_series(kind)
        data <- data[-floor(nrow(data) / 2), ]
        x    <- fc_check_data(data, date, .value = value)
        info <- paste("calendar:", kind)
        expect_identical(x$calendar, cd_calendars$calendar[i], info = info)
        expect_identical(x$n_missing_periods, 1L, info = info)
        expect_identical(x$issues, "missing periods", info = info)
    }
})

test_that("fc_check_data() checks a panel that mixes calendars", {
    kinds <- c("business_day", "semi_monthly", "month_end", "daily", "dekadal")
    data  <- dplyr::bind_rows(lapply(kinds, function(k) dplyr::mutate(cd_series(k), id = k)))
    x     <- fc_check_data(data, date, id, value)
    want  <- cd_calendars[match(sort(kinds), cd_calendars$kind), ]

    expect_identical(x$id, sort(kinds))
    expect_identical(x$calendar, want$calendar)
    expect_identical(x$step, want$step)
    expect_identical(x$n_missing_periods, rep(0L, 5))
    expect_identical(x$issues, rep("", 5))

    # Shuffled rows give the same report
    set.seed(3)
    y <- fc_check_data(data[sample(nrow(data)), ], date, id, value)
    expect_identical(y, x)
})

test_that("fc_check_data() keeps the time zone of date-times", {
    x <- fc_check_data(cd_series("intraday_ny"), date)
    expect_identical(attr(x$start, "tzone"), "America/New_York")
    expect_identical(x$start, as.POSIXct("2023-03-01 09:30:00", tz = "America/New_York"))
    expect_identical(x$end, as.POSIXct("2023-03-24 15:30:00", tz = "America/New_York"))
})

test_that("fc_check_data() counts long gaps and holidays on calendars with closures", {
    # A two-week shutdown of a business-day series: 10 business days
    d    <- cd_index("business_day")
    shut <- d >= as.Date("2023-02-06") & d <= as.Date("2023-02-17")
    x    <- fc_check_data(tibble::tibble(date = d[!shut]), date)
    expect_identical(x$calendar, "weekly closures")
    expect_identical(x$n_missing_periods, 10L)

    # A holiday on a Wednesday of an intraday series: 8 hourly bars
    d   <- cd_index("intraday_sessions")
    hol <- as.Date(d) == as.Date("2023-03-15")
    x   <- fc_check_data(tibble::tibble(date = d[!hol]), date)
    expect_identical(x$calendar, "weekly closures")
    expect_identical(x$n_missing_periods, 8L)
})

test_that("fc_check_data() learns the nights of intraday sessions from two nights", {
    # Tuesday to Thursday: each night is skipped twice, no weekend
    d   <- cd_days("2023-03-07", 3)
    idx <- as.POSIXct(paste(rep(format(d), each = 8), sprintf("%02d:00:00", 9:16)), tz = "UTC")
    x   <- fc_check_data(tibble::tibble(date = idx), date)
    expect_identical(x$calendar, "weekly closures")
    expect_identical(x$n_missing_periods, 0L)

    # A missing bar is still missing
    x <- fc_check_data(tibble::tibble(date = idx[-12]), date)
    expect_identical(x$n_missing_periods, 1L)

    # One night is not enough to tell a closure from missing rows
    x <- fc_check_data(tibble::tibble(date = idx[1:16]), date)
    expect_identical(x$calendar, "regular")
    expect_identical(x$n_missing_periods, 16L)

    # Nor is one outage of two or three days: each time of day counts once
    # per gap
    b <- as.POSIXct("2024-03-04 08:00:00", tz = "UTC")
    for (days in 1:3) {
        x <- fc_check_data(tibble::tibble(date = b + c(0:49, days * 1440 + 50:99) * 60), date)
        expect_identical(x$calendar, "regular", info = days)
        expect_identical(x$n_missing_periods, as.integer(days * 1440), info = days)
    }
    h <- as.POSIXct("2024-03-04 09:00:00", tz = "UTC")
    x <- fc_check_data(tibble::tibble(date = h + 3600 * c(0:9, 58 + 0:9)), date)
    expect_identical(x$calendar, "regular")
    expect_identical(x$n_missing_periods, 48L)
})

test_that("fc_check_data() finds weekly closures in time stamps with some jitter", {
    days <- seq(as.Date("2024-01-01"), as.Date("2024-12-31"), by = "day")
    bd   <- days[!cd_wday(days) %in% c(0, 6)]
    set.seed(2)
    utc <- as.POSIXct(paste(bd, "06:00:00"), tz = "UTC") + sample(0:600, length(bd), TRUE)
    set.seed(5)
    ny  <- as.POSIXct(paste(bd, "16:00:00"), tz = "America/New_York") + sample(0:3, length(bd), TRUE)
    for (idx in list(utc, ny)) {
        x <- fc_check_data(tibble::tibble(date = idx), date)
        expect_identical(x$calendar, "weekly closures")
        expect_identical(x$step, "1 day")
        expect_identical(x$n_missing_periods, 0L)
        expect_identical(x$issues, "")
    }

    # Four Monday holidays are missing periods, also when the series starts
    # on a Tuesday, so that its first date does not set the grid on a Monday
    hol <- as.Date(c("2024-01-15", "2024-02-19", "2024-05-27", "2024-09-02"))
    for (from in c("2024-01-01", "2024-01-02")) {
        keep <- bd >= as.Date(from) & !bd %in% hol
        x    <- fc_check_data(tibble::tibble(date = utc[keep]), date)
        expect_identical(x$calendar, "weekly closures", info = from)
        expect_identical(x$n_missing_periods, 4L, info = from)
    }

    # Future rows: Monday after the last Friday continues the calendar,
    # Tuesday skips a day
    hist <- tibble::tibble(date = utc[bd <= as.Date("2024-12-27")])
    mon  <- as.POSIXct("2024-12-30 06:04:00", tz = "UTC")
    x    <- fc_check_data(hist, date, new_data = tibble::tibble(date = mon))
    expect_identical(x$future_gap, FALSE)
    x    <- fc_check_data(hist, date, new_data = tibble::tibble(date = mon + 86400))
    expect_identical(x$future_gap, TRUE)

    # Mon/Wed/Fri at 09:00, each time stamp up to a second off, and at
    # midnight, where a time stamp can fall on the day before
    mwf <- days[cd_wday(days) %in% c(1, 3, 5)]
    set.seed(6)
    for (clock in c("09:00:00", "00:00:00")) {
        idx <- as.POSIXct(paste(mwf, clock), tz = "UTC") + round(stats::runif(length(mwf), -1, 1), 2)
        x   <- fc_check_data(tibble::tibble(date = idx), date)
        expect_identical(x$calendar, "weekly closures", info = clock)
        expect_identical(x$step, "1 day", info = clock)
        expect_identical(x$irregular, FALSE, info = clock)
        expect_identical(x$n_missing_periods, 0L, info = clock)
    }

    # Step labels round before they choose the plural
    expect_identical(check_data_step_label("secs", c(3602, 86400, 2 * 86400)), c("1 hour", "1 day", "2 days"))
})

test_that("fc_check_data() takes a jittered step under a day as the divisor of the day it is near", {
    # A month of 1-minute rows with up to 2 seconds of jitter: the median
    # spacing misses the minute a little, and a grid from it would drift
    t <- as.POSIXct("2024-03-04", tz = "UTC") + (0:43199) * 60
    for (seed in 1:2) {
        set.seed(seed)
        x <- fc_check_data(tibble::tibble(date = t + stats::runif(length(t), 0, 2)), date)
        expect_identical(x$step, "1 minute", info = seed)
        expect_identical(x$calendar, "regular", info = seed)
        expect_identical(x$n_missing_periods, 0L, info = seed)
        expect_identical(x$issues, "", info = seed)
    }

    # Sessions with jitter: nights and weekends stay closures
    session <- function(days, from, step, n) {
        days <- days[!cd_wday(days) %in% c(0, 6)]
        as.POSIXct(rep(paste(days, "00:00:00"), each = n), tz = "UTC") + rep(from + step * (seq_len(n) - 1), length(days))
    }
    set.seed(1)
    m1 <- session(cd_days("2024-03-04", 19), 9.5 * 3600, 60, 390)
    m1 <- m1 + stats::runif(length(m1), 0, 0.2)
    set.seed(1)
    m5 <- session(cd_days("2024-01-01", 84), 9 * 3600, 300, 96)
    m5 <- m5 + stats::runif(length(m5), 0, 1)
    set.seed(5)
    m30 <- session(cd_days("2024-03-04", 28), 9 * 3600, 1800, 14)
    m30 <- m30 + sample(0:20, length(m30), TRUE)
    for (idx in list(m1, m5, m30)) {
        x <- fc_check_data(tibble::tibble(date = idx), date)
        info <- x$step
        expect_identical(x$calendar, "weekly closures", info = info)
        expect_identical(x$irregular, FALSE, info = info)
        expect_identical(x$n_missing_periods, 0L, info = info)
        drop <- c(10, length(idx) %/% 2, length(idx) - 10)
        x <- fc_check_data(tibble::tibble(date = idx[-drop]), date)
        expect_identical(x$n_missing_periods, 3L, info = info)
    }
    expect_identical(fc_check_data(tibble::tibble(date = m1), date)$step, "1 minute")

    # Hourly sessions with up to a minute of jitter: a future row at the next
    # open leaves no gap
    set.seed(3)
    h <- session(cd_days("2024-01-01", 348), 9 * 3600, 3600, 8)
    h <- h + stats::runif(length(h), 0, 60)
    expect_identical(cd_wday(as.Date(max(h))), 5L)
    open <- as.POSIXct(paste(as.Date(max(h)) + 3, "09:00:20"), tz = "UTC")
    x    <- fc_check_data(tibble::tibble(date = h), date, new_data = tibble::tibble(date = open))
    expect_identical(x$calendar, "weekly closures")
    expect_identical(x$n_missing_periods, 0L)
    expect_identical(x$future_gap, FALSE)

    # Exact steps that are not near a divisor of the day keep their size
    for (step in c(101, 420, 1490, 1500)) {
        idx <- as.POSIXct("2024-03-04", tz = "UTC") + step * (0:3999)
        x   <- fc_check_data(tibble::tibble(date = idx[-c(10, 2000)]), date)
        expect_identical(x$calendar, "regular", info = step)
        expect_identical(x$n_missing_periods, 2L, info = step)
    }
    expect_identical(time_snap_day(c(59.99, 1799.2, 3600.4, 101, 1500, 0.5, 86400, NA)),
                     c(60, 1800, 3600, 101, 1500, 0.5, 86400, NA))
})

test_that("fc_check_data() moves dates half a step off the grid all the same way", {
    # Daily rows with an extra row 12 hours before the first: every other
    # row is half a step off that first row, and no day is missing
    d   <- seq(as.POSIXct("2024-01-01", tz = "UTC"), by = "day", length.out = 200)
    odd <- c(d[1] - 43200, d)
    x   <- fc_check_data(tibble::tibble(date = odd), date, new_data = tibble::tibble(date = d[200] + 86400))
    expect_identical(x$step, "1 day")
    expect_identical(x$calendar, "regular")
    expect_identical(x$n_missing_periods, 0L)
    expect_identical(x$future_gap, FALSE)
    expect_identical(x$issues, "irregular steps")
    panel <- dplyr::bind_rows(tibble::tibble(id = "a", date = d), tibble::tibble(id = "b", date = odd))
    expect_identical(fc_check_data(panel, date, id)$n_missing_periods, c(0L, 0L))

    # Daily rows at midnight, then at noon: the day and a half between them
    # skips one step, not every second day
    noon <- c(d[1:100], d[101:200] + 43200)
    expect_identical(fc_check_data(tibble::tibble(date = noon), date)$n_missing_periods, 1L)

    # Hourly rows with an extra row 30 minutes before the first: dropped rows
    # are missing periods, not closures
    h <- seq(as.POSIXct("2024-01-01", tz = "UTC"), by = "hour", length.out = 500)
    h <- c(h[1] - 1800, h)
    x <- fc_check_data(tibble::tibble(date = h), date)
    expect_identical(x$calendar, "regular")
    expect_identical(x$n_missing_periods, 0L)
    x <- fc_check_data(tibble::tibble(date = h[-c(101, 201, 302)]), date)
    expect_identical(x$calendar, "regular")
    expect_identical(x$n_missing_periods, 3L)

    # 15-minute sessions with a stray first bar 7.5 minutes early: the grid
    # goes through a later bar, so the closures stay and dropped bars count
    days <- cd_days("2024-01-01", 91)
    days <- days[!cd_wday(days) %in% c(0, 6)]
    s    <- as.POSIXct(rep(paste(days, "00:00:00"), each = 26), tz = "UTC") + rep(9.5 * 3600 + 900 * 0:25, length(days))
    s    <- c(s[1] - 450, s)
    x    <- fc_check_data(tibble::tibble(date = s), date)
    expect_identical(x$calendar, "weekly closures")
    expect_identical(x$n_missing_periods, 0L)
    x    <- fc_check_data(tibble::tibble(date = s[-c(101, 901)]), date)
    expect_identical(x$calendar, "weekly closures")
    expect_identical(x$n_missing_periods, 2L)

    # Positions round half up
    expect_identical(check_data_grid_pos(c(-1.5, -0.5, 0.5, 1.5, 2.49), 0, 1), c(-1, 0, 1, 2, 2))
})

test_that("fc_check_data() follows the wall clock for rows at fixed local times every few hours", {
    ny   <- "America/New_York"
    days <- seq(as.Date("2024-01-01"), as.Date("2024-12-31"), by = "day")
    at   <- function(d, times) as.POSIXct(paste(rep(format(d), each = length(times)), times), tz = ny)

    # 3- and 6-hourly rows at fixed New York times: 5 or 7 hours of elapsed
    # time at the clock changes, whole steps on the wall clock
    for (hrs in list(seq(0, 21, by = 3), seq(0, 18, by = 6))) {
        x <- fc_check_data(tibble::tibble(date = at(days, sprintf("%02d:00:00", hrs))), date)
        info <- paste(length(hrs), "rows a day")
        expect_identical(x$calendar, "regular", info = info)
        expect_identical(x$irregular, FALSE, info = info)
        expect_identical(x$issues, "", info = info)
    }

    # Two-hour bars of business days: a bar missing in summer and one in
    # winter are two missing periods
    bd   <- days[!cd_wday(days) %in% c(0, 6)]
    bars <- at(bd, c("09:30", "11:30", "13:30", "15:30"))
    x    <- fc_check_data(tibble::tibble(date = bars), date)
    expect_identical(x$calendar, "weekly closures")
    expect_identical(x$step, "2 hours")
    expect_identical(x$irregular, FALSE)
    expect_identical(x$n_missing_periods, 0L)
    drop <- as.POSIXct(c("2024-07-05 11:30", "2024-11-12 13:30"), tz = ny)
    x    <- fc_check_data(tibble::tibble(date = bars[!bars %in% drop]), date)
    expect_identical(x$n_missing_periods, 2L)
    x    <- fc_check_data(tibble::tibble(date = bars[bars != drop[1]]), date)
    expect_identical(x$n_missing_periods, 1L)

    # Hourly instants still follow elapsed time across both clock changes
    hourly <- seq(as.POSIXct("2024-01-01", tz = ny), by = "hour", length.out = 24 * 366)
    x <- fc_check_data(tibble::tibble(date = hourly), date)
    expect_identical(x$step, "1 hour")
    expect_identical(x$calendar, "regular")
    expect_identical(x$issues, "")
})

test_that("fc_check_data() counts a month end on the 30th only as the month end", {
    # The 15th and the last day of each month over a few months: the 30th of
    # April, June, September and November are month ends, not a 30th to
    # expect in the other months
    mid_end <- function(from, to) {
        first <- seq(as.Date(from), as.Date(to), by = "month")
        ends  <- seq(first[1], by = "month", length.out = length(first) + 1)[-1] - 1
        sort(c(first + 14, ends))
    }
    for (span in list(c("2024-04-01", "2024-11-01"), c("2024-04-01", "2024-06-01"))) {
        x <- fc_check_data(tibble::tibble(date = mid_end(span[1], span[2])), date)
        info <- paste(span, collapse = " to ")
        expect_identical(x$calendar, "days of month", info = info)
        expect_identical(x$step, "2 per month", info = info)
        expect_identical(x$n_missing_periods, 0L, info = info)
        expect_identical(x$irregular, FALSE, info = info)
    }
    d <- mid_end("2024-04-01", "2024-11-01")
    x <- fc_check_data(tibble::tibble(date = d[d != as.Date("2024-07-31")]), date)
    expect_identical(x$n_missing_periods, 1L)

    # A future row on the next month end leaves no gap; one a month later does
    d <- mid_end("2024-09-01", "2024-12-01")
    d <- d[d <= as.Date("2024-12-15")]
    x <- fc_check_data(tibble::tibble(date = d), date, new_data = tibble::tibble(date = as.Date("2024-12-31")))
    expect_identical(x$n_missing_periods, 0L)
    expect_identical(x$future_gap, FALSE)
    x <- fc_check_data(tibble::tibble(date = d), date, new_data = tibble::tibble(date = as.Date("2025-01-15")))
    expect_identical(x$future_gap, TRUE)
})

test_that("fc_check_data() puts a day after the 28th on the month end of shorter months", {
    # Fixed days of each month of 2023 and 2024, on the month end when the
    # month is shorter
    on_days <- function(days) {
        first <- seq(as.Date("2023-01-01"), by = "month", length.out = 24)
        last  <- seq(as.Date("2023-02-01"), by = "month", length.out = 24) - 1
        sort(unique(do.call(c, lapply(days, function(k) pmin(first + k - 1, last)))))
    }
    feb <- as.Date(c("2023-02-28", "2024-02-29"))

    # Payroll on the 15th and the 30th, paid on the last day of February
    pay <- on_days(c(15, 30))
    expect_length(pay, 48)
    x <- fc_check_data(tibble::tibble(date = pay), date)
    expect_identical(x$calendar, "days of month")
    expect_identical(x$step, "2 per month")
    expect_identical(x$irregular, FALSE)
    expect_identical(x$n_missing_periods, 0L)
    expect_identical(x$issues, "")
    expect_identical(fc_check_data(tibble::tibble(date = pay[pay != feb[1]]), date)$n_missing_periods, 1L)
    x <- fc_check_data(tibble::tibble(date = pay[!pay %in% feb]), date)
    expect_identical(x$n_missing_periods, 2L)
    expect_identical(x$issues, "missing periods")

    # A future row on 15 March skips 29 February; one on 29 February does not
    hist <- tibble::tibble(date = pay[pay <= as.Date("2024-02-15")])
    x <- fc_check_data(hist, date, new_data = tibble::tibble(date = as.Date("2024-03-15")))
    expect_identical(x$future_gap, TRUE)
    x <- fc_check_data(hist, date, new_data = tibble::tibble(date = as.Date("2024-02-29")))
    expect_identical(x$future_gap, FALSE)

    # The 15th and 29th, and dekads on the 10th, 20th and 30th
    for (days in list(c(15, 29), c(10, 20, 30))) {
        d    <- on_days(days)
        info <- paste(days, collapse = ", ")
        x    <- fc_check_data(tibble::tibble(date = d), date)
        expect_identical(x$step, paste(length(days), "per month"), info = info)
        expect_identical(x$issues, "", info = info)
        x <- fc_check_data(tibble::tibble(date = d[d != feb[1]]), date)
        expect_identical(x$n_missing_periods, 1L, info = info)
    }
})

test_that("fc_check_data() agrees with baseline_time_step() on the step of each calendar", {
    regular <- c("month_end", "quarterly", "yearly", "weekly", "daily", "daily_ny", "hourly_ny")
    for (kind in regular) {
        idx  <- cd_index(kind)
        step <- baseline_time_step(idx)
        x    <- fc_check_data(tibble::tibble(date = idx), date)
        expect_identical(x$step, check_data_step_label(step$unit, step$size), info = kind)
    }
    # The calendars that the baseline engines place by row order
    rows <- c(
        "business_day", "six_day_week", "mon_wed_fri", "tue_thu", "intraday_sessions",
        "semi_monthly", "mid_month_end", "dekadal"
    )
    for (kind in rows) {
        expect_identical(baseline_time_step(cd_index(kind))$unit, "rows", info = kind)
        x <- fc_check_data(tibble::tibble(date = cd_index(kind)), date)
        expect_true(x$calendar %in% c("weekly closures", "days of month"), info = kind)
    }
})

test_that("fc_check_data() flags irregular steps", {
    # Spacing with no pattern: no calendar, so missing periods are not counted
    offs <- cumsum(c(0, 3, 5, 1, 7, 6, 7, 2, 9, 4, 1, 8, 3, 6, 2, 5))
    x    <- fc_check_data(tibble::tibble(date = as.Date("2023-01-01") + offs), date)
    expect_identical(x$calendar, NA_character_)
    expect_identical(x$step, "5 days")
    expect_identical(x$irregular, TRUE)
    expect_identical(x$n_missing_periods, NA_integer_)
    expect_identical(x$issues, "irregular steps")

    # One time stamp off the grid of a daily series
    d     <- as.POSIXct(paste(format(cd_days("2023-01-01", 30)), "00:00:00"), tz = "UTC")
    d[15] <- d[15] + 6 * 3600
    x     <- fc_check_data(tibble::tibble(date = d), date)
    expect_identical(x$calendar, "regular")
    expect_identical(x$step, "1 day")
    expect_identical(x$irregular, TRUE)
    expect_identical(x$n_missing_periods, 0L)
    expect_identical(x$issues, "irregular steps")
})

test_that("fc_check_data() steps by one day only for weekdays that recur", {
    # Weekly data with one row on another weekday: no daily grid
    weekly <- seq(as.Date("2021-01-03"), by = "week", length.out = 15)
    weekly[8] <- weekly[8] + 3
    x <- fc_check_data(tibble::tibble(date = weekly), date)
    expect_identical(x$step, "1 week")
    expect_identical(x$irregular, TRUE)

    # Mon/Wed/Fri data with a missing Wednesday
    d   <- cd_index("mon_wed_fri")[-20]
    x   <- fc_check_data(tibble::tibble(date = d), date)
    expect_identical(x$calendar, "weekly closures")
    expect_identical(x$step, "1 day")
    expect_identical(x$n_missing_periods, 1L)
})

test_that("fc_check_data() keeps the week of weekly data with dates moved for holidays", {
    # Martin Luther King Jr. Day, Presidents' Day, Memorial Day, Labor Day
    # and Columbus Day
    monday_holidays <- function(d) {
        lt  <- as.POSIXlt(d)
        nth <- (lt$mday - 1) %/% 7 + 1
        d[lt$wday == 1 & ((lt$mon %in% c(0, 1) & nth == 3) | (lt$mon == 4 & lt$mday > 24) |
                              (lt$mon == 8 & nth == 1) | (lt$mon == 9 & nth == 2))]
    }
    mon <- as.Date("2022-01-03") + 7 * (0:149)

    # Two Mondays moved to Tuesday: a weekly calendar with irregular steps
    x <- fc_check_data(tibble::tibble(date = mon + (mon %in% as.Date(c("2022-09-05", "2023-09-04")))), date)
    expect_identical(x$step, "1 week")
    expect_identical(x$calendar, "regular")
    expect_identical(x$n_missing_periods, 0L)
    expect_identical(x$issues, "irregular steps")

    # 15 moved: too many spacings off the week for a calendar, and no
    # Monday and Tuesday calendar with weekly closures
    x <- fc_check_data(tibble::tibble(date = mon + (mon %in% monday_holidays(mon))), date)
    expect_identical(x$step, "1 week")
    expect_identical(x$calendar, NA_character_)
    expect_identical(x$n_missing_periods, NA_integer_)
    expect_identical(x$issues, "irregular steps")

    # Mon/Thu data with 15 Mondays moved: Tuesday is no open weekday, so the
    # Tuesdays of the other weeks are not missing periods
    d <- cd_days("2022-01-03", 1094)
    d <- d[cd_wday(d) %in% c(1, 4)]
    moved <- d %in% monday_holidays(d)
    d[moved] <- d[moved] + 1
    x <- fc_check_data(tibble::tibble(date = d), date)
    expect_identical(x$calendar, NA_character_)
    expect_identical(x$n_missing_periods, NA_integer_)
    expect_identical(x$issues, "irregular steps")
    # Without the moved dates it is a calendar of one-day steps
    x <- fc_check_data(tibble::tibble(date = d[!moved]), date)
    expect_identical(x$calendar, "weekly closures")
    expect_identical(x$step, "1 day")
    expect_identical(x$n_missing_periods, 15L)
})

test_that("fc_check_data() flags two dates less than half a step apart", {
    # A second row for one month, quarter or day is not on the calendar
    months   <- seq(as.Date("2024-01-01"), by = "month", length.out = 12)
    quarters <- seq(as.Date("2015-01-01"), by = "quarter", length.out = 24)
    days_ny  <- seq(as.POSIXct("2024-01-01", tz = "America/New_York"), by = "day", length.out = 100)
    cases <- list(
        monthly   = sort(c(months, as.Date("2024-03-31"))),
        quarterly = sort(c(quarters, as.Date("2017-04-02"))),
        daily_ny  = sort(c(days_ny, days_ny[40] + 180))
    )
    for (nm in names(cases)) {
        x <- fc_check_data(tibble::tibble(date = cases[[nm]]), date)
        expect_identical(x$irregular, TRUE, info = nm)
        expect_identical(x$issues, "irregular steps", info = nm)
    }

    # The 1st and the last day of each month: a missing 1st is a missing period
    first <- seq(as.Date("2024-04-01"), as.Date("2024-11-01"), by = "month")
    d     <- sort(c(first, seq(as.Date("2024-05-01"), by = "month", length.out = 8) - 1))
    x     <- fc_check_data(tibble::tibble(date = d), date)
    expect_identical(x$calendar, "days of month")
    expect_identical(x$step, "2 per month")
    expect_identical(x$n_missing_periods, 0L)
    x <- fc_check_data(tibble::tibble(date = d[d != as.Date("2024-07-01")]), date)
    expect_identical(x$n_missing_periods, 1L)
    expect_identical(x$issues, "missing periods")
})


# FUTURE ROWS ----

cd_history <- function() {
    tibble::tibble(
        id    = rep(c("a", "b", "c", "d"), each = 30),
        date  = rep(cd_days("2023-01-01", 30), 4),
        value = as.numeric(seq_len(120)),
        x     = 1
    )
}

cd_future <- function() {
    tibble::tibble(
        id   = c(rep("a", 5), rep("b", 5), rep("c", 5), "z"),
        date = c(cd_days("2023-01-31", 5), cd_days("2023-01-30", 5), cd_days("2023-02-02", 5),
                 as.Date("2023-01-31")),
        x    = c(rep(1, 12), NA, 1, 1, 1)
    )
}

test_that("fc_check_data() checks future rows for overlap, gaps and regressors", {
    x <- fc_check_data(cd_history(), date, id, value, new_data = cd_future())

    expect_identical(x$n_future, c(5L, 5L, 5L, 0L))
    expect_identical(x$future_overlap, c(FALSE, TRUE, FALSE, FALSE))
    expect_identical(x$future_gap, c(FALSE, FALSE, TRUE, FALSE))
    expect_identical(x$xregs_missing, c("", "", "x", ""))
    expect_identical(x$issues, c(
        "", "future overlap", "future gap, missing regressors", "no future rows"
    ))
    expect_identical(attr(x, "xregs"), "x")
    expect_identical(attr(x, "future"), TRUE)
    expect_identical(attr(x, "unknown_ids"), "z")

    # A regressor absent from new_data is missing for every series
    hist <- dplyr::mutate(cd_history(), x2 = 2)
    y    <- fc_check_data(hist, date, id, value, new_data = cd_future())
    expect_identical(y$xregs_missing, c("x2", "x2", "x, x2", "x2"))

    # .xregs selects the regressors to check
    y <- fc_check_data(hist, date, id, value, new_data = cd_future(), .xregs = x)
    expect_identical(y$xregs_missing, c("", "", "x", ""))

    # Without .value the regressors are not told apart from the outcome
    y <- fc_check_data(hist, date, id, new_data = cd_future())
    expect_identical(y$xregs_missing, rep(NA_character_, 4))
    expect_identical(y$issues, c("", "future overlap", "future gap", "no future rows"))
})

test_that("fc_check_data() selects .xregs among the columns other than the date, id and value", {
    hist <- dplyr::mutate(cd_history(), x2 = 2, label = "a")
    fut  <- dplyr::mutate(cd_future(), x2 = 2)
    xregs_of <- function(...) {
        y <- fc_check_data(hist, date, id, value, new_data = fut, ...)
        list(xregs = attr(y, "xregs"), missing = y$xregs_missing)
    }

    expect_identical(xregs_of(.xregs = everything()), xregs_of())
    expect_identical(xregs_of(.xregs = everything())$xregs, c("x", "x2", "label"))
    expect_identical(xregs_of(.xregs = -label), list(xregs = c("x", "x2"), missing = c("", "", "x", "")))
    expect_identical(xregs_of(.xregs = where(is.numeric)), xregs_of(.xregs = c(x, x2)))
    expect_identical(xregs_of(.xregs = c(-x, -label))$xregs, "x2")

    # Leaving the date, id or value column out by name works too
    expect_identical(xregs_of(.xregs = -c(id, date, value)), xregs_of())
    expect_identical(xregs_of(.xregs = !c(date, id, value))$xregs, c("x", "x2", "label"))
    expect_identical(xregs_of(.xregs = -all_of(c("date", "id", "value")))$xregs, c("x", "x2", "label"))
    expect_identical(xregs_of(.xregs = -c(id, date, value, label)), xregs_of(.xregs = -label))
    expect_identical(xregs_of(.xregs = c(x, -date))$xregs, "x")

    # Without .value the value column is one of the others
    y <- fc_check_data(hist, date, id, new_data = fut, .xregs = where(is.numeric))
    expect_identical(attr(y, "xregs"), c("value", "x", "x2"))

    # Naming the date, id or value column still aborts with the same message
    for (sel in rlang::quos(c(x, date), id, value, all_of(c("x", "id")))) {
        err <- tryCatch(
            fc_check_data(hist, date, id, value, new_data = fut, .xregs = !!sel),
            error = identity
        )
        expect_s3_class(err, "error")
        expect_match(conditionMessage(err), "must not include the date, id or value column", info = rlang::as_label(sel))
        expect_identical(rlang::call_name(conditionCall(err)), "fc_check_data")
    }

    # Positions count every column of the data (id, date, value, x, x2,
    # label): the first is the id column, the fourth is x
    for (sel in rlang::quos(1, c(1, 4), 2:3, -6)) {
        err <- tryCatch(
            fc_check_data(hist, date, id, value, new_data = fut, .xregs = !!sel),
            error = identity
        )
        expect_s3_class(err, "error")
        expect_match(conditionMessage(err), "must not include the date, id or value column", info = rlang::as_label(sel))
    }
    expect_identical(xregs_of(.xregs = 4)$xregs, "x")
    expect_identical(xregs_of(.xregs = 4:5)$xregs, c("x", "x2"))
    expect_identical(xregs_of(.xregs = c(-1, -2, -3)), xregs_of())

    # A column that does not exist is named in the error
    err <- tryCatch(fc_check_data(hist, date, id, value, .xregs = c(x, xx)), error = identity)
    expect_match(conditionMessage(err), "xx")
    expect_identical(rlang::call_name(conditionCall(err)), "fc_check_data")

    # Nested data select among the columns of .actual_data in the same way
    nested <- hist[, c("id", "date", "value", "x", "x2")] %>%
        extend_timeseries(.id_var = id, .date_var = date, .length_future = 2) %>%
        nest_timeseries(.id_var = id, .length_future = 2)
    y <- fc_check_data(nested, date, .value = value, .xregs = -x2)
    expect_identical(attr(y, "xregs"), "x")
    expect_identical(y$xregs_missing, rep("x", 4))
    expect_error(fc_check_data(nested, date, .value = value, .xregs = c(x, date)), "must not include")
})

test_that("fc_check_data() counts future rows without a date as NA dates", {
    m    <- seq(as.Date("2015-01-01"), by = "month", length.out = 24)
    hist <- tibble::tibble(id = rep(c("a", "b"), each = 24), date = rep(m, 2), value = as.numeric(1:48))
    fut  <- tibble::tibble(id = c("a", "a", "b"), date = as.Date(c(NA, NA, "2017-01-01")))
    x    <- fc_check_data(hist, date, id, value, new_data = fut)

    expect_identical(x$n_future, c(2L, 1L))
    expect_identical(x$n_na_date, c(2L, 0L))
    expect_identical(x$future_overlap, c(FALSE, FALSE))
    expect_identical(x$issues, c("NA dates", ""))
    out <- utils::capture.output(print(x))
    expect_match(out, "NA dates: 1 series \\(a\\)", all = FALSE)
})

test_that("fc_check_data() finds future gaps on the calendar of each series", {
    cases <- list(
        list(kind = "business_day", ok = as.Date("2023-05-08"), gap = as.Date("2023-05-09")),
        list(kind = "semi_monthly", ok = as.Date("2022-01-01"), gap = as.Date("2022-01-15")),
        list(kind = "month_end",    ok = as.Date("2023-01-31"), gap = as.Date("2023-02-28")),
        list(kind = "daily",        ok = as.Date("2023-04-01"), gap = as.Date("2023-04-03")),
        list(kind = "intraday_sessions",
             ok  = as.POSIXct("2023-03-27 09:00:00", tz = "UTC"),
             gap = as.POSIXct("2023-03-27 10:00:00", tz = "UTC"))
    )
    for (case in cases) {
        data <- cd_series(case$kind)
        x <- fc_check_data(data, date, .value = value, new_data = tibble::tibble(date = case$ok))
        expect_identical(x$future_gap, FALSE, info = case$kind)
        expect_identical(x$future_overlap, FALSE, info = case$kind)
        expect_identical(x$issues, "", info = case$kind)

        x <- fc_check_data(data, date, .value = value, new_data = tibble::tibble(date = case$gap))
        expect_identical(x$future_gap, TRUE, info = case$kind)
        expect_identical(x$issues, "future gap", info = case$kind)
    }
})

test_that("the help of fc_check_data() names the columns that are NA without future rows", {
    x <- fc_check_data(cd_history(), date, id, value)
    future_cols <- c("n_future", "future_overlap", "future_gap", "xregs_missing")
    expect_identical(names(x)[match("issues", names(x)) - 4:1], future_cols)
    expect_true(all(vapply(future_cols, function(col) all(is.na(x[[col]])), logical(1))))
    expect_false(anyNA(x$short))

    # With future rows and no regressors to check, xregs_missing is NA
    y <- fc_check_data(dplyr::select(cd_history(), -x), date, id, value, new_data = cd_future())
    expect_identical(y$xregs_missing, rep(NA_character_, 4))

    # The help page says so
    rd_file <- system.file("man", "fc_check_data.Rd", package = "fcflow")
    rd <- if (nzchar(rd_file)) tools::parse_Rd(rd_file) else tools::Rd_db("fcflow")[["fc_check_data.Rd"]]
    skip_if(is.null(rd), "no help page of fc_check_data()")
    txt <- gsub("\\s+", " ", paste(utils::capture.output(tools::Rd2txt(rd)), collapse = " "))
    expect_true(grepl("the last four columns before", txt, fixed = TRUE))
    expect_true(grepl("when no regressors are checked", txt, fixed = TRUE))

    # future_gap is TRUE or FALSE, and NA without a calendar, as the help says
    expect_true(grepl("whether steps of the calendar are skipped", txt, fixed = TRUE))
    expect_true(grepl("first later future date \\(\\S*NA\\S* without a calendar\\)", txt))
    z <- fc_check_data(cd_history(), date, id, value, new_data = cd_future())
    expect_type(z$future_gap, "logical")
    one <- fc_check_data(
        tibble::tibble(date = as.Date("2024-01-01")), date,
        new_data = tibble::tibble(date = as.Date("2024-01-09"))
    )
    expect_identical(one$calendar, NA_character_)
    expect_identical(one$future_gap, NA)
})

# NESTED DATA ----

cd_nested <- function() {
    d <- seq(as.Date("2020-01-01"), by = "month", length.out = 24)
    tibble::tibble(
        id    = rep(c("a", "b"), each = 24),
        date  = rep(d, 2),
        value = as.numeric(1:48),
        x     = as.numeric(rep(1:24, 2))
    ) %>%
        extend_timeseries(.id_var = id, .date_var = date, .length_future = 6) %>%
        nest_timeseries(.id_var = id, .length_future = 6)
}

test_that("fc_check_data() checks nested data from nest_timeseries()", {
    nested <- cd_nested()
    x      <- fc_check_data(nested, date, .value = value)

    expect_s3_class(x, "fc_data_check")
    expect_identical(x$id, c("a", "b"))
    expect_identical(x$n_obs, c(24L, 24L))
    expect_identical(x$step, c("1 month", "1 month"))
    expect_identical(x$n_future, c(6L, 6L))
    expect_identical(x$future_overlap, c(FALSE, FALSE))
    expect_identical(x$future_gap, c(FALSE, FALSE))
    # extend_timeseries() leaves the regressor empty in the future rows
    expect_identical(x$xregs_missing, c("x", "x"))
    expect_identical(x$issues, rep("missing regressors", 2))

    # The same report as for the unnested data
    actual <- tidyr::unnest(nested[, c("id", ".actual_data")], .actual_data)
    future <- tidyr::unnest(nested[, c("id", ".future_data")], .future_data)
    expect_identical(fc_check_data(actual, date, id, value, new_data = future), x)

    # Filled regressors, and an id without future rows
    nested$.future_data <- lapply(nested$.future_data, function(f) dplyr::mutate(f, x = 1))
    nested$.future_data[2] <- list(NULL)
    x <- fc_check_data(nested, date, id, value)
    expect_identical(x$n_future, c(6L, 0L))
    expect_identical(x$xregs_missing, c("", ""))
    expect_identical(x$issues, c("", "no future rows"))
})

test_that("fc_check_data() takes the id and future rows of nested data from the nesting", {
    nested <- cd_nested()
    expect_error(
        fc_check_data(nested, date, .value = value, new_data = cd_future()),
        "nested"
    )
    expect_error(fc_check_data(nested, date, .id_var = value), "nested id")
})

test_that("fc_check_data() takes the nested id from .id_var when the nesting lost it", {
    nested <- cd_nested()
    want   <- fc_check_data(nested, date, id, value)

    # Nested data joined onto metadata: the id is no longer the first column
    joined <- dplyr::left_join(tibble::tibble(store = "s1", id = c("a", "b")), nested, by = "id")
    attr(joined, "id") <- NULL
    expect_identical(fc_check_data(joined, date, id, value), want)
    expect_identical(fc_check_data(joined, date, "id", value), want)

    # Without .id_var the error names fc_check_data() and .id_var
    err <- tryCatch(fc_check_data(joined, date, .value = value), error = identity)
    expect_s3_class(err, "error")
    expect_identical(rlang::call_name(conditionCall(err)), "fc_check_data")
    expect_match(conditionMessage(err), "no nested id column")
    expect_match(conditionMessage(err), ".id_var", fixed = TRUE)

    # An id that repeats is not a nested id
    err <- tryCatch(fc_check_data(joined, date, store, value), error = identity)
    expect_match(conditionMessage(err), "one row per series")
    expect_identical(rlang::call_name(conditionCall(err)), "fc_check_data")
})


# ERRORS ----

test_that("fc_check_data() stops with clear messages on bad input", {
    hist <- cd_history()

    expect_error(fc_check_data(1:3, date), "data frame")
    expect_error(fc_check_data(hist), "\\.date_var")
    expect_error(fc_check_data(hist[0, ], date), "no rows")
    expect_error(fc_check_data(hist, value), "Date or POSIXct")
    expect_error(fc_check_data(hist, date, c(id, x)), "one column")
    expect_error(fc_check_data(dplyr::mutate(hist, v = "a"), date, id, v), "numeric")
    expect_error(fc_check_data(hist, date, id, date), "differ")
    expect_error(fc_check_data(hist, date, id, value, .xregs = c(x, date)), "\\.xregs")
    expect_error(fc_check_data(dplyr::rename(hist, issues = id), date, issues), "issues")

    for (bad in list(-1, NA, "a", c(1, 2))) {
        expect_error(fc_check_data(hist, date, id, value, min_n = bad), "min_n")
    }

    expect_error(fc_check_data(hist, date, id, value, new_data = 1), "new_data")
    expect_error(
        fc_check_data(hist, date, id, value, new_data = dplyr::select(cd_future(), -date)),
        "date"
    )
    expect_error(
        fc_check_data(hist, date, id, value, new_data = dplyr::select(cd_future(), -id)),
        "id"
    )
    future <- dplyr::mutate(cd_future(), date = as.POSIXct(date))
    expect_error(fc_check_data(hist, date, id, value, new_data = future), "class")
})

test_that("fc_check_data() names itself in errors and resolves renaming selections", {
    hist   <- cd_history()
    errors <- list(
        tryCatch(fc_check_data(hist, value), error = identity),
        tryCatch(fc_check_data(hist, datee), error = identity),
        tryCatch(fc_check_data(hist, date, c(id, x)), error = identity),
        tryCatch(fc_check_data(dplyr::mutate(hist, v = "a"), date, id, v), error = identity),
        tryCatch(fc_check_data(hist, date, id, date), error = identity),
        tryCatch(fc_check_data(hist, date, id, value, .xregs = c(x, date)), error = identity),
        tryCatch(fc_check_data(hist, date, id, value, new_data = dplyr::select(cd_future(), -id)), error = identity),
        tryCatch(fc_check_data(dplyr::group_by(hist, id, x), date), error = identity),
        tryCatch(fc_check_data(cd_nested(), date, .id_var = value), error = identity)
    )
    for (i in seq_along(errors)) {
        expect_s3_class(errors[[i]], "error")
        expect_identical(rlang::call_name(conditionCall(errors[[i]])), "fc_check_data", info = i)
    }

    # Renaming selections select the columns they name
    expect_identical(
        fc_check_data(hist, c(d = date), c(key = id), c(v = value)),
        fc_check_data(hist, date, id, value)
    )
    y <- fc_check_data(hist, date, id, value, new_data = cd_future(), .xregs = c(reg = x))
    expect_identical(attr(y, "xregs"), "x")
    expect_identical(y$xregs_missing, c("", "", "x", ""))
})

# PRINT ----

test_that("print.fc_data_check() summarises the issues and returns the object", {
    x   <- fc_check_data(cd_panel(), date, id, value, new_data = cd_future())
    out <- utils::capture.output(res <- withVisible(print(x)))

    expect_false(res$visible)
    expect_identical(res$value, x)
    expect_match(out, "Data check", all = FALSE)
    expect_match(out, "5 series, 123 rows", all = FALSE)
    expect_match(out, "1 day", all = FALSE)
    expect_match(out, "missing periods: 1 series \\(b\\)", all = FALSE)
    expect_match(out, "NA values: 1 series \\(c\\)", all = FALSE)
    expect_match(out, "no future rows: 2 series \\(d, e\\)", all = FALSE)
    expect_match(out, "1 id in the future data has no history: z", all = FALSE)
    expect_match(out, "A tibble: 5", all = FALSE)

    # Many ids are cut short
    d    <- cd_days("2023-01-01", 20)[-5]
    many <- tibble::tibble(id = rep(sprintf("s%02d", 1:12), each = 19), date = rep(d, 12))
    out  <- utils::capture.output(print(fc_check_data(many, date, id)))
    expect_match(out, "missing periods: 12 series \\(s01, s02, s03, s04, s05, and 7 more\\)", all = FALSE)

    # dplyr verbs keep the class; a table without the report columns prints as a tibble
    y <- dplyr::filter(x, issues != "")
    expect_s3_class(y, "fc_data_check")
    expect_match(utils::capture.output(print(y)), "series without issues|series with issues", all = FALSE)
    z <- dplyr::select(x, id, n_obs)
    expect_no_error(out <- utils::capture.output(print(z)))
    expect_match(out, "A tibble", all = FALSE)

    # A clean series
    data <- tibble::tibble(date = cd_days("2023-01-01", 30), value = as.numeric(1:30))
    out  <- utils::capture.output(print(fc_check_data(data, date, .value = value)))
    expect_match(out, "1 series without issues", all = FALSE)
    expect_match(out, "1 series, 30 rows (date: date, value: value)", fixed = TRUE, all = FALSE)

    # One row
    out <- utils::capture.output(print(fc_check_data(tibble::tibble(date = as.Date("2024-01-01")), date)))
    expect_match(out, "1 series, 1 row (date: date)", fixed = TRUE, all = FALSE)
})

test_that("print.fc_data_check() summarises many series quickly", {
    skip_on_cran()
    n <- 200000
    x <- tibble::new_tibble(list(
        id       = sprintf("s%06d", seq_len(n)),
        n_obs    = rep(4L, n),
        step     = rep("1 day", n),
        calendar = rep("regular", n),
        issues   = rep(c("", "missing periods", "NA values, short", "short"), length.out = n)
    ), nrow = n, class = "fc_data_check")
    attr(x, "date_var") <- "date"
    attr(x, "id_var")   <- "id"
    attr(x, "future")   <- FALSE

    elapsed <- system.time(out <- utils::capture.output(print(x)))[["elapsed"]]
    expect_match(out, "150000 series with issues", all = FALSE)
    expect_match(out, "missing periods: 50000 series", all = FALSE)
    expect_match(out, "NA values: 50000 series", all = FALSE)
    expect_match(out, "short: 100000 series", all = FALSE)
    expect_lt(elapsed, 2)
})

# PANELS AND SINGLE SERIES ----

# Copies of each calendar with different damage: missing rows, a duplicated
# date and a missing value
cd_damaged_panel <- function(kinds, copies = 4) {
    dplyr::bind_rows(lapply(kinds, function(k) {
        dplyr::bind_rows(lapply(seq_len(copies), function(j) {
            s <- cd_series(k)
            if (j > 1) s <- s[-seq(j + 2, nrow(s), by = 15 + j), ]
            if (j == 3) s <- dplyr::bind_rows(s, s[5, ])
            if (j == 4) s$value[7] <- NA
            dplyr::mutate(s, id = paste(k, j))
        }))
    }))
}

test_that("fc_check_data() gives each series of a large panel its report as a single series", {
    panels <- list(
        dates = c("business_day", "six_day_week", "semi_monthly", "dekadal", "month_end", "daily", "weekly"),
        ny    = c("intraday_ny", "daily_ny", "business_day_ny", "hourly_ny", "hourly_ny_fall")
    )
    for (nm in names(panels)) {
        data <- cd_damaged_panel(panels[[nm]])
        expect_gt(nrow(data), 1000)
        set.seed(5)
        x <- fc_check_data(data[sample(nrow(data)), ], date, id, value)
        for (i in seq_len(nrow(x))) {
            one  <- data[data$id == x$id[i], c("date", "value")]
            want <- fc_check_data(one, date, .value = value)
            got  <- lapply(stats::setNames(nm = names(want)), function(col) x[[col]][i])
            expect_identical(got, as.list(unclass(want))[names(want)], info = x$id[i])
        }
    }
})

test_that("closed positions counted as intervals match a count of each position", {
    set.seed(11)
    covered <- function(z, s, e) vapply(z, function(v) sum(s <= v & v < e), numeric(1))
    for (rep in 1:40) {
        n_p  <- sample(0:12, 1)
        n_b  <- sample(0:6, 1)
        ps   <- sample(0:39, n_p, replace = TRUE)
        pe   <- ps + sample(1:15, n_p, replace = TRUE)
        bs   <- sample(0:39, n_b, replace = TRUE)
        be   <- bs + sample(1:3, n_b, replace = TRUE)
        need <- sample(1:3, 1)
        res  <- check_data_cover(as.numeric(ps), as.numeric(pe), as.numeric(bs), as.numeric(be), need)

        # The rule, position by position
        z    <- 0:60
        want <- z[covered(z, ps, pe) >= need & covered(z, bs, be) == 0]
        got  <- unlist(Map(function(a, b) seq(a, b - 1), res$s, res$e))
        expect_identical(as.numeric(sort(got)), as.numeric(want))
        expect_false(is.unsorted(res$s, strictly = TRUE))

        # Closed positions in runs on a cycle of 10 positions, for two series
        if (length(res$s) == 0) next
        closed <- list(s = res$s, e = res$e, len = res$e - res$s, cum = cumsum(res$e - res$s), base = c(0, 70))
        key <- sample(1:2, 20, replace = TRUE)
        q   <- sample(0:30, 20, replace = TRUE)
        len <- sample(1:10, 20, replace = TRUE)
        got <- check_data_closed_in(closed, key, q, len, period = rep(10, 20))
        want <- mapply(function(k, a, n) {
            p <- closed$base[k] + (a + seq_len(n) - 1) %% 10
            sum(covered(p, closed$s, closed$e) > 0)
        }, key, q, len)
        expect_identical(got, as.numeric(want))
    }

    # The union of the intervals of each group
    for (rep in 1:20) {
        n   <- sample(1:15, 1)
        grp <- sample(1:4, n, replace = TRUE)
        s   <- as.numeric(sample(0:30, n, replace = TRUE))
        e   <- s + sample(1:8, n, replace = TRUE)
        u   <- check_data_union(grp, s, e)
        expect_false(any(u$e <= u$s))
        for (k in unique(grp)) {
            z    <- 0:45
            want <- z[covered(z, s[grp == k], e[grp == k]) > 0]
            # The union keeps every position of the group, and its total
            # length below counts each position of a group once
            expect_true(all(covered(want, u$s, u$e) > 0))
        }
        expect_identical(sum(u$e - u$s), sum(vapply(unique(grp), function(k) {
            sum(covered(0:45, s[grp == k], e[grp == k]) > 0)
        }, numeric(1))))
    }
})

test_that("fc_check_data() counts a gap across the fall clock change once for each position", {
    # Hourly rows in New York with two outages; the first skips 01:00 twice
    # on the Sunday of the change. One gap does not close that hour.
    ny  <- "America/New_York"
    idx <- seq(as.POSIXct("2023-11-02 00:00:00", tz = ny), as.POSIXct("2023-11-07 00:00:00", tz = ny), by = "hour")
    out <- (idx > as.POSIXct("2023-11-04 21:00:00", tz = ny) & idx < as.POSIXct("2023-11-05 04:00:00", tz = ny)) |
        (idx > as.POSIXct("2023-11-06 09:00:00", tz = ny) & idx < as.POSIXct("2023-11-06 12:00:00", tz = ny))
    expect_identical(sum(out), 9L)
    x <- fc_check_data(tibble::tibble(date = idx[!out]), date)
    expect_identical(x$calendar, "regular")
    expect_identical(x$n_missing_periods, 9L)
})

test_that("fc_check_data() counts closures without listing the skipped steps", {
    # One-second steps: series with one long outage cannot have closures, and
    # series with two outages at the same times of day have nights closed
    b   <- as.POSIXct("2024-03-04 08:00:00", tz = "UTC")
    one <- tibble::tibble(
        id   = rep(sprintf("a%03d", 1:250), each = 20),
        date = rep(b + c(0:9, 86400 + 0:9), 250)
    )
    two <- tibble::tibble(
        id   = rep(sprintf("b%03d", 1:130), each = 30),
        date = rep(b + c(0:9, 86400 + 0:9, 2 * 86400 + 0:9), 130)
    )
    expect_no_warning(x <- fc_check_data(dplyr::bind_rows(one, two), date, id))
    a <- substr(x$id, 1, 1) == "a"
    expect_identical(x$step, rep("1 second", 380))
    expect_identical(x$calendar, ifelse(a, "regular", "weekly closures"))
    expect_identical(x$n_missing_periods, ifelse(a, 86390L, 0L))

    # A missing second in the second day of one series is still missing
    y <- fc_check_data(two[-(10 * 30 + 15), ], date, id)
    expect_identical(y$n_missing_periods, c(rep(0L, 10), 1L, rep(0L, 119)))
})

# HINTS IN OTHER MESSAGES ----

# Warnings about the rows of new data name fc_check_data(), which reports the
# same problems for every series before modelling. Nothing calls it.

cd_monthly <- function() {
    d <- seq(as.Date("2015-01-01"), by = "month", length.out = 48)
    tibble::tibble(date = d, value = as.numeric(seq_along(d)) + sin(seq_along(d)))
}

test_that("the warning about new data that does not continue the training data names fc_check_data()", {
    tbl   <- cd_monthly()
    train <- tbl[1:36, ]
    # Forecasts the rows of new_data in date order after the training data
    fit <- window_reg(window_size = 12) %>%
        parsnip::set_engine("window_function", window_function = function(x) x) %>%
        parsnip::fit(value ~ date, data = train)
    model_tbl <- fc_table(fit)
    hint      <- "fc_check_data\\(\\) with `new_data` reports future rows"

    gap     <- tbl[41:48, ]
    overlap <- tbl[31:42, ]
    expect_warning(fc_forecast(model_tbl, new_data = gap), hint)
    expect_warning(fc_forecast(model_tbl, new_data = overlap), hint)
    expect_true(fc_check_data(train, date, .value = value, new_data = gap)$future_gap)
    expect_true(fc_check_data(train, date, .value = value, new_data = overlap)$future_overlap)

    # fc_check_data() does not look for repeated dates in new data
    w <- tryCatch(fc_forecast(model_tbl, new_data = tbl[c(37:42, 42), ]), warning = function(w) w)
    expect_match(conditionMessage(w), "Dates repeat")
    expect_false(grepl("fc_check_data", conditionMessage(w), fixed = TRUE))

    # Nor for gaps between the rows of new data
    between <- tbl[c(37, 38, 41, 42), ]
    w <- tryCatch(fc_forecast(model_tbl, new_data = between), warning = function(w) w)
    expect_match(conditionMessage(w), "skip periods")
    expect_false(grepl("fc_check_data", conditionMessage(w), fixed = TRUE))
    expect_false(fc_check_data(train, date, .value = value, new_data = between)$future_gap)
})

test_that("the warning about calibration data inside the refit data names fc_check_data()", {
    tbl   <- cd_monthly()
    train <- tbl[1:36, ]
    test  <- tbl[37:48, ]
    fit   <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ as.numeric(date), data = train)
    refit_tbl <- fc_table(fit) %>% fc_calibrate(test) %>% fc_refit(tbl)
    expect_warning(
        fc_calibrate(refit_tbl, test),
        "with the calibration data as `new_data`, reports the overlap"
    )
    expect_true(fc_check_data(tbl, date, .value = value, new_data = test)$future_overlap)
})


# SPEED ----

test_that("fc_check_data() checks 10,000 series of 100 rows in a few seconds", {
    skip_on_cran()
    skip_if_quick()

    n_id <- 10000
    d    <- cd_days("2020-01-01", 100)
    data <- tibble::tibble(
        id    = rep(sprintf("id%05d", seq_len(n_id)), each = 100),
        date  = rep(d, n_id),
        value = as.numeric(seq_len(n_id * 100))
    )
    elapsed <- system.time(x <- fc_check_data(data, date, id, value))[["elapsed"]]
    expect_identical(nrow(x), as.integer(n_id))
    expect_identical(sum(x$n_missing_periods), 0L)
    expect_lt(elapsed, 20)
})

test_that("fc_check_data() stacks the rows of many nested series without a loop in R", {
    skip_on_cran()

    # 200,000 nested series: one without rows, one without the regressor
    rows <- tibble::tibble(date = cd_days("2020-01-01", 10), value = as.numeric(1:10), x = 1)
    lst  <- rep(list(rows), 200000)
    lst[2]   <- list(NULL)
    lst[[3]] <- rows[c("date", "value")]
    elapsed <- system.time(out <- check_data_unnest(lst, c("value", "x", "z")))[["elapsed"]]

    expect_identical(out$n, c(10L, 0L, rep(10L, 199998)))
    expect_identical(out$cols$value, rep(as.numeric(1:10), 199999))
    expect_identical(out$cols$x[1:30], c(rep(1, 10), rep(NA_real_, 10), rep(1, 10)))
    expect_null(out$cols$z)
    # About 0.5 s; a closure per series and column took 4 s or more
    expect_lt(elapsed, 2)
})
