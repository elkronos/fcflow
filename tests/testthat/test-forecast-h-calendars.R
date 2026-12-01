# Future dates of fc_forecast() with `h` on irregular calendars
#
# timetk::future_frame() repeats one date before the end of semi-monthly and
# dekadal data and runs business days, 6-day weeks and intraday sessions
# through weekends and nights. fc_forecast() continues these calendars with
# time_future_index(), learned from the calibration data and actual_data,
# and keeps timetk::future_frame() for regular calendars.

hcal_days <- function(from, n) as.Date(from) + (seq_len(n) - 1)  # double storage, as on R < 4.5
hcal_wday <- function(d) as.POSIXlt(d)$wday  # 0 = Sunday

hcal_index <- function(kind) {
    switch(kind,
        business_day = { d <- hcal_days("2023-01-02", 140); d[!hcal_wday(d) %in% c(0, 6)][1:90] },
        six_day_week = { d <- hcal_days("2023-01-02", 120); d[hcal_wday(d) != 0][1:90] },
        semi_monthly = sort(c(seq(as.Date("2020-01-01"), by = "month", length.out = 24),
                              seq(as.Date("2020-01-15"), by = "month", length.out = 24))),
        dekadal      = sort(c(seq(as.Date("2019-01-01"), by = "month", length.out = 24),
                              seq(as.Date("2019-01-11"), by = "month", length.out = 24),
                              seq(as.Date("2019-01-21"), by = "month", length.out = 24))),
        intraday_sessions = {
            d <- hcal_days("2023-03-06", 21); d <- d[!hcal_wday(d) %in% c(0, 6)][1:15]
            as.POSIXct(paste(rep(format(d), each = 8), sprintf("%02d:00:00", 9:16)), tz = "UTC")
        },
        mon_wed_fri = { d <- hcal_days("2023-01-02", 200); d[hcal_wday(d) %in% c(1, 3, 5)][1:78] },
        tue_thu     = { d <- hcal_days("2023-01-02", 250); d[hcal_wday(d) %in% c(2, 4)][1:60] },
        daily   = hcal_days("2023-01-01", 90),
        weekly  = seq(as.Date("2021-01-03"), by = "week", length.out = 104),
        monthly = seq(as.Date("2018-01-01"), by = "month", length.out = 60)
    )
}

hcal_data <- function(kind) {
    idx <- hcal_index(kind)
    n   <- length(idx)
    set.seed(10)
    tibble::tibble(date = idx, value = round(50 + 0.5 * seq_len(n) + stats::rnorm(n), 2))
}

# Model table of an lm model and a seasonal naive model, calibrated on the
# last 10 rows and refit on all of them
hcal_refit <- function(data, k = 10) {
    n     <- nrow(data)
    train <- data[seq_len(n - k), ]
    test  <- data[(n - k + 1):n, ]
    fit_lm <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ as.numeric(date), data = train)
    fit_sn <- naive_reg() %>%
        parsnip::set_engine("snaive") %>%
        parsnip::fit(value ~ date, data = train)
    fc_table(fit_lm, fit_sn) %>%
        fc_calibrate(new_data = test) %>%
        fc_refit(data = data)
}

hcal_future <- function(fc) {
    unique(fc$.index[fc$.key == "prediction"])
}

hcal_expected <- list(
    business_day = as.Date(c("2023-05-08", "2023-05-09", "2023-05-10", "2023-05-11", "2023-05-12",
                             "2023-05-15", "2023-05-16", "2023-05-17", "2023-05-18", "2023-05-19")),
    six_day_week = as.Date(c("2023-04-17", "2023-04-18", "2023-04-19", "2023-04-20", "2023-04-21",
                             "2023-04-22", "2023-04-24", "2023-04-25", "2023-04-26", "2023-04-27")),
    semi_monthly = as.Date(c("2022-01-01", "2022-01-15", "2022-02-01", "2022-02-15", "2022-03-01",
                             "2022-03-15", "2022-04-01", "2022-04-15", "2022-05-01", "2022-05-15")),
    dekadal      = as.Date(c("2021-01-01", "2021-01-11", "2021-01-21", "2021-02-01", "2021-02-11",
                             "2021-02-21", "2021-03-01", "2021-03-11", "2021-03-21", "2021-04-01")),
    intraday_sessions = as.POSIXct(c(paste("2023-03-27", sprintf("%02d:00:00", 9:16)),
                                     "2023-03-28 09:00:00", "2023-03-28 10:00:00"), tz = "UTC"),
    # Spacings of 2 and 3 days, or 2 and 5: the step is one day, and the
    # weekdays that the data never use are closed
    mon_wed_fri  = as.Date(c("2023-07-03", "2023-07-05", "2023-07-07", "2023-07-10", "2023-07-12",
                             "2023-07-14", "2023-07-17", "2023-07-19", "2023-07-21", "2023-07-24")),
    tue_thu      = as.Date(c("2023-08-01", "2023-08-03", "2023-08-08", "2023-08-10", "2023-08-15",
                             "2023-08-17", "2023-08-22", "2023-08-24", "2023-08-29", "2023-08-31"))
)


# FORECASTS WITH h ----

for (kind in names(hcal_expected)) {
    test_that(paste("fc_forecast() with h continues a", kind, "calendar"), {
        data <- hcal_data(kind)
        tbl  <- hcal_refit(data)
        expect_no_warning(fc <- fc_forecast(tbl, h = 10, actual_data = data))
        expect_identical(hcal_future(fc), hcal_expected[[kind]])
        # Every model forecasts the same dates
        pred <- fc[fc$.key == "prediction", ]
        expect_identical(as.vector(table(pred$.model_id)), c(10L, 10L))
        expect_true(all(!is.na(pred$.value)))
    })
}

test_that("fc_forecast() with h keeps the future dates of regular calendars", {
    for (kind in c("daily", "weekly", "monthly")) {
        data <- hcal_data(kind)
        tbl  <- hcal_refit(data)
        fc   <- fc_forecast(tbl, h = 10, actual_data = data)
        expected <- suppressMessages(timetk::future_frame(data, .length_out = 10))$date
        expect_identical(hcal_future(fc), expected, label = kind)
    }
})

test_that("semi-monthly dates on the 15th and the month end continue both days", {
    m    <- seq(as.Date("2020-02-01"), by = "month", length.out = 24)
    data <- tibble::tibble(date = sort(c(m - 1, m + 14)), value = seq_len(48) + 0.5)
    tbl  <- hcal_refit(data)
    fc   <- fc_forecast(tbl, h = 6, actual_data = data)
    expect_identical(
        hcal_future(fc),
        as.Date(c("2022-01-31", "2022-02-15", "2022-02-28", "2022-03-15", "2022-03-31", "2022-04-15"))
    )
})

test_that("fc_forecast() with h learns gaps from long calibration data alone", {
    data <- hcal_data("business_day")
    n    <- nrow(data)
    fit  <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ as.numeric(date), data = data[1:60, ])
    # Six weeks of calibration data hold five weekends
    tbl <- fc_table(fit) %>% fc_calibrate(new_data = data[61:n, ])
    fc  <- fc_forecast(tbl, h = 10)
    expect_identical(hcal_future(fc), hcal_expected$business_day)

    # Two weeks hold one weekend, which is not enough to tell weekends from
    # a missing day: the dates then come from timetk::future_frame()
    tbl <- fc_table(fit) %>% fc_calibrate(new_data = data[(n - 9):n, ])
    fc  <- fc_forecast(tbl, h = 10)
    expected <- suppressMessages(timetk::future_frame(data[(n - 9):n, ], .length_out = 10))$date
    expect_identical(hcal_future(fc), expected)
})

test_that("fc_forecast() with h continues a calendar for workflows and actual_data", {
    data  <- hcal_data("six_day_week")
    n     <- nrow(data)
    train <- data[1:80, ]
    wflw <- workflows::workflow() %>%
        workflows::add_recipe(
            recipes::recipe(value ~ date, data = train) %>%
                recipes::step_mutate(t = as.numeric(date)) %>%
                recipes::step_rm(date)
        ) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        parsnip::fit(train)

    # Calibrated workflow
    tbl <- fc_table(wflw) %>% fc_calibrate(new_data = data[81:n, ])
    fc  <- fc_forecast(tbl, h = 10, actual_data = data)
    expect_identical(hcal_future(fc), hcal_expected$six_day_week)

    # Without calibration, `h` extends actual_data
    fc <- fc_forecast(fc_table(wflw), h = 10, actual_data = data)
    expect_identical(hcal_future(fc), hcal_expected$six_day_week)
})

test_that("future_frame() arguments in ... make the dates with timetk", {
    data <- hcal_data("business_day")
    tbl  <- hcal_refit(data)
    fc   <- fc_forecast(tbl, h = 10, actual_data = data, .inspect_weekdays = FALSE)
    n    <- nrow(data)
    expected <- suppressMessages(
        timetk::future_frame(data[(n - 9):n, ], .length_out = 10, .inspect_weekdays = FALSE)
    )$date
    expect_identical(hcal_future(fc), expected)
})


# time_future_index() ----

test_that("time_future_index() keeps the wall clock of intraday sessions across a clock change", {
    # New York moves its clocks forward on 2023-03-12
    d     <- hcal_days("2023-02-20", 30)
    d     <- d[!hcal_wday(d) %in% c(0, 6)][1:15]
    times <- sprintf("%02d:%02d:00", c(9, rep(10:15, each = 2)), c(30, rep(c(0, 30), 6)))
    idx   <- as.POSIXct(paste(rep(format(d), each = 13), times), tz = "America/New_York")
    fut   <- time_future_index(idx, 16)

    expect_s3_class(fut, "POSIXct")
    expect_identical(attr(fut, "tzone"), "America/New_York")
    expect_identical(format(fut[1]), "2023-03-13 09:30:00")
    expect_identical(unique(format(fut, "%Y-%m-%d")), c("2023-03-13", "2023-03-14"))
    expect_identical(
        format(fut[1:13], "%H:%M"),
        sprintf("%02d:%02d", c(9, rep(10:15, each = 2)), c(30, rep(c(0, 30), 6)))
    )
})

test_that("time_future_index() keeps the time of day of jittered dates across a clock change", {
    # Business days at 09:00 in New York across the change of 2023-11-05,
    # and bars at 9, 11, 13 and 15 across the change of 2023-03-12, each
    # time stamp up to a second off. A clock change moves the dates on one
    # side by an hour of elapsed time, which is no jitter.
    set.seed(1)
    jitter <- function(x) x + round(stats::runif(length(x), -1, 1), 2)
    d    <- hcal_days("2023-09-15", 100)
    d    <- d[!hcal_wday(d) %in% c(0, 6)][1:60]
    open <- as.POSIXct(paste(format(d), "09:00:00"), tz = "America/New_York")
    expect_identical(
        format(time_future_index(jitter(open), 4)),
        paste(c("2023-12-08", "2023-12-11", "2023-12-12", "2023-12-13"), "09:00:00")
    )
    d    <- hcal_days("2023-02-20", 70)
    d    <- d[!hcal_wday(d) %in% c(0, 6)][1:40]
    bars <- as.POSIXct(
        paste(rep(format(d), each = 4), sprintf("%02d:00:00", c(9, 11, 13, 15))),
        tz = "America/New_York"
    )
    expect_identical(
        format(time_future_index(jitter(bars), 6)),
        paste(rep(c("2023-04-17", "2023-04-18"), c(4, 2)), sprintf("%02d:00:00", c(9, 11, 13, 15, 9, 11)))
    )
})

test_that("bars that a clock change leaves off their grid of elapsed time keep their session", {
    # 45-minute bars from 09:30 to 15:30 and 40-minute bars from 09:20 to
    # 15:20 in New York over 30 business days, across the changes of
    # 2023-11-05 and 2023-03-12: an hour is no whole number of such steps,
    # but the bars keep their times on the wall clock
    sessions <- function(from, open, step, n_bars) {
        d    <- hcal_days(from, 60)
        d    <- d[!hcal_wday(d) %in% c(0, 6)][1:30]
        mins <- open + step * (seq_len(n_bars) - 1)
        tod  <- sprintf("%02d:%02d:00", mins %/% 60, mins %% 60)
        as.POSIXct(paste(rep(format(d), each = n_bars), tod), tz = "America/New_York")
    }
    hhmm <- function(open, step, n_bars) {
        mins <- open + step * (seq_len(n_bars) - 1)
        sprintf("%02d:%02d", mins %/% 60, mins %% 60)
    }
    set.seed(4)
    for (from in c("2023-10-09", "2023-02-20")) {
        idx <- sessions(from, 9 * 60 + 30, 45, 9)
        expect_identical(baseline_time_step(idx, period = 9)$unit, "rows")
        expect_identical(
            format(time_future_index(idx, 10), "%a %H:%M"),
            c(paste("Mon", hhmm(9 * 60 + 30, 45, 9)), "Tue 09:30")
        )
        idx <- sessions(from, 9 * 60 + 20, 40, 10)
        expect_identical(
            format(time_future_index(idx, 11), "%a %H:%M"),
            c(paste("Mon", hhmm(9 * 60 + 20, 40, 10)), "Tue 09:20")
        )
        # The same bars, each time stamp up to a second off
        jittered <- idx + round(stats::runif(length(idx), -1, 1), 2)
        expect_identical(
            format(time_future_index(jittered, 11), "%a %H:%M:%S"),
            paste0(c(paste("Mon", hhmm(9 * 60 + 20, 40, 10)), "Tue 09:20"), ":00")
        )
    }

    # fc_forecast() with h continues the session
    idx  <- sessions("2023-10-09", 9 * 60 + 30, 45, 9)
    data <- tibble::tibble(date = idx, value = round(50 + 0.1 * seq_along(idx), 2))
    fit  <- naive_reg() %>% parsnip::set_engine("naive") %>% parsnip::fit(value ~ date, data = data)
    fc   <- fc_forecast(fc_table(fit), h = 6, actual_data = data)
    expect_identical(format(hcal_future(fc), "%a %H:%M"), paste("Mon", hhmm(9 * 60 + 30, 45, 6)))
})

test_that("daily and 2-hour steps continue on the wall clock across a clock change", {
    # Business days at midnight in New York up to Friday 2023-10-27: the
    # future crosses the change of 2023-11-05
    d    <- hcal_days("2023-08-01", 88)
    d    <- d[!hcal_wday(d) %in% c(0, 6)]
    days <- c("2023-10-30", "2023-10-31", "2023-11-01", "2023-11-02", "2023-11-03",
              "2023-11-06", "2023-11-07", "2023-11-08")
    idx  <- as.POSIXct(format(d), tz = "America/New_York")
    expect_identical(format(time_future_index(idx, 8), "%Y-%m-%d %H:%M"), paste(days, "00:00"))

    data <- tibble::tibble(date = idx, value = round(50 + 0.5 * seq_along(idx), 2))
    fit  <- naive_reg() %>% parsnip::set_engine("naive") %>% parsnip::fit(value ~ date, data = data)
    fc   <- fc_forecast(fc_table(fit), h = 8, actual_data = data)
    expect_identical(format(hcal_future(fc), "%Y-%m-%d %H:%M"), paste(days, "00:00"))

    # The same days at 09:00, each time stamp up to a second off
    set.seed(2)
    open <- as.POSIXct(paste(format(d), "09:00:00"), tz = "America/New_York")
    open <- open + round(stats::runif(length(open), -1, 1), 2)
    expect_identical(format(time_future_index(open, 8)), paste(days, "09:00:00"))

    # Bars at 9, 11, 13 and 15 up to Thursday 2023-03-09: the clocks move
    # forward on 2023-03-12
    d    <- hcal_days("2023-02-20", 18)
    d    <- d[!hcal_wday(d) %in% c(0, 6)]
    bars <- as.POSIXct(
        paste(rep(format(d), each = 4), sprintf("%02d:00:00", c(9, 11, 13, 15))),
        tz = "America/New_York"
    )
    expect_identical(
        format(time_future_index(bars, 8)),
        paste(rep(c("2023-03-10", "2023-03-13"), each = 4), sprintf("%02d:00:00", c(9, 11, 13, 15)))
    )

    # Mon/Wed/Fri at midnight in New York from September to December, across
    # the change of 2023-11-05: whole days apart on the wall clock, though
    # not in elapsed time
    d   <- hcal_days("2023-09-01", 106)
    mwf <- as.POSIXct(format(d[hcal_wday(d) %in% c(1, 3, 5)]), tz = "America/New_York")
    expect_identical(
        format(time_future_index(mwf, 6), "%Y-%m-%d %H:%M"),
        paste(c("2023-12-18", "2023-12-20", "2023-12-22", "2023-12-25", "2023-12-27", "2023-12-29"), "00:00")
    )
})

test_that("time_future_index() leaves regular calendars and other inputs to timetk", {
    expect_null(time_future_index(hcal_index("daily"), 5))
    expect_null(time_future_index(hcal_index("weekly"), 5))
    expect_null(time_future_index(hcal_index("monthly"), 5))
    # Hourly data around the clock
    expect_null(time_future_index(as.POSIXct("2023-01-01", tz = "UTC") + 3600 * (0:500), 5))
    # Daily data with a few missing days
    expect_null(time_future_index(hcal_index("daily")[-c(10, 40, 41, 70)], 5))
    # Weekly data with one row on another weekday
    weekly <- hcal_index("weekly")
    weekly[50] <- weekly[50] + 3
    expect_null(time_future_index(weekly, 5))
    # Not a whole number of periods, not dates, too few dates
    expect_null(time_future_index(hcal_index("business_day"), "2 weeks"))
    expect_null(time_future_index(hcal_index("business_day"), 2.5))
    expect_null(time_future_index(as.numeric(hcal_index("business_day")), 5))
    expect_null(time_future_index(hcal_index("business_day")[1:2], 5))
})

test_that("time_future_index() skips the calendar checks when no step is skipped", {
    # One step between all dates: no closure, and no days of the month to
    # continue, so the result is NULL without looking for them
    local_mocked_bindings(
        future_weekly_gaps   = function(...) stop("calendar checked"),
        future_days_of_month = function(...) stop("calendar checked"),
        future_uneven_days   = function(...) stop("calendar checked")
    )
    expect_null(time_future_index(hcal_index("daily"), 5))
    expect_null(time_future_index(hcal_index("weekly"), 5))
    expect_null(time_future_index(as.POSIXct("2023-01-01", tz = "UTC") + 3600 * (0:500), 5))
    ny <- seq(as.POSIXct("2023-10-01", tz = "America/New_York"), by = "day", length.out = 60)
    expect_null(time_future_index(ny, 5))
})

test_that("time_future_index() takes no calendar from rows missing at random", {
    # Two weeks of hours with 12 missing at random, one of them at 10:00 on
    # Tuesday of both weeks: that hour is never used, but it explains too
    # few of the gaps to be a closure
    idx  <- as.POSIXct("2024-03-04", tz = "UTC") + 3600 * (0:335)
    drop <- c(34, 34 + 168, 7, 50, 77, 95, 120, 150, 190, 230, 260, 300)
    expect_null(time_future_index(idx[-(drop + 1)], 5))

    # Daily data with a third of the days missing
    expect_null(time_future_index(hcal_index("daily")[-seq(3, 90, by = 3)], 5))
})

test_that("time_future_index() steps by one day for dates at uneven whole-day spacings", {
    mwf <- hcal_index("mon_wed_fri")
    expect_identical(time_future_index(mwf, 10), hcal_expected$mon_wed_fri)
    expect_identical(time_future_index(hcal_index("tue_thu"), 10), hcal_expected$tue_thu)
    # Mondays and Fridays, 3 and 4 days apart
    d <- hcal_days("2023-01-02", 200)
    d <- d[hcal_wday(d) %in% c(1, 5)][1:40]
    expect_identical(max(d), as.Date("2023-05-19"))
    expect_identical(
        time_future_index(d, 4),
        as.Date(c("2023-05-22", "2023-05-26", "2023-05-29", "2023-06-02"))
    )
    # Date-times at midnight UTC too
    expect_identical(
        time_future_index(as.POSIXct(format(mwf), tz = "UTC"), 3),
        as.POSIXct(format(hcal_expected$mon_wed_fri[1:3]), tz = "UTC")
    )
})

test_that("time stamps with some jitter at uneven whole-day spacings keep their weekdays", {
    # Mon/Wed/Fri at 09:00 UTC, Tue/Thu at 09:00 in Sydney and Mon/Thu at
    # 09:00 in New York (across the change of 2024-03-10), each time stamp
    # up to a second off
    d    <- hcal_days("2024-02-01", 65)
    cals <- list(
        list(days = c(1, 3, 5), tz = "UTC", future = c("Mon", "Wed", "Fri", "Mon")),
        list(days = c(2, 4), tz = "Australia/Sydney", future = c("Tue", "Thu", "Tue", "Thu")),
        list(days = c(1, 4), tz = "America/New_York", future = c("Mon", "Thu", "Mon", "Thu"))
    )
    set.seed(8)
    for (cal in cals) {
        exact <- as.POSIXct(paste(format(d[hcal_wday(d) %in% cal$days]), "09:00:00"), tz = cal$tz)
        idx   <- exact + round(stats::runif(length(exact), -1, 1), 2)
        fut   <- time_future_index(idx, 4)
        expect_identical(format(fut, "%a %H:%M:%S"), paste(cal$future, "09:00:00"), info = cal$tz)
        expect_identical(fut, time_future_index(exact, 4), info = cal$tz)

        data <- tibble::tibble(date = idx, value = round(50 + 0.5 * seq_along(idx), 2))
        fit  <- naive_reg() %>% parsnip::set_engine("naive") %>% parsnip::fit(value ~ date, data = data)
        fc   <- fc_forecast(fc_table(fit), h = 4, actual_data = data)
        expect_identical(format(hcal_future(fc), "%a %H:%M"), paste(cal$future, "09:00"), info = cal$tz)
    }
})

test_that("bars a few minutes apart with rows missing at random are no whole days apart", {
    # Spacings of 1, 2 or 5 minutes are within 0.01 day of zero days: they
    # take no calendar of whole days, and fc_check_data() keeps their step
    set.seed(12)
    for (mins in c(1, 2, 5)) {
        idx <- as.POSIXct("2024-01-01 00:00:00", tz = "UTC") + 60 * mins * (0:1999)
        idx <- idx[stats::runif(2000) > 0.03]
        expect_null(time_future_index(idx, 5), label = paste(mins, "minutes"))
        x <- fc_check_data(tibble::tibble(date = idx), date)
        expect_identical(x$step, if (mins == 1) "1 minute" else paste(mins, "minutes"))
    }
})

# Monday holidays that move a weekly date to Tuesday: Martin Luther King Jr.
# Day, Presidents' Day, Memorial Day, Labor Day and Columbus Day
hcal_monday_holidays <- function(d) {
    lt  <- as.POSIXlt(d)
    nth <- (lt$mday - 1) %/% 7 + 1
    d[lt$wday == 1 & ((lt$mon %in% c(0, 1) & nth == 3) | (lt$mon == 4 & lt$mday > 24) |
                          (lt$mon == 8 & nth == 1) | (lt$mon == 9 & nth == 2))]
}

test_that("weekly data with dates moved for holidays keep the week", {
    mon <- as.Date("2022-01-03") + 7 * (0:149)
    expect_identical(sum(mon %in% hcal_monday_holidays(mon)), 15L)
    for (holidays in list(as.Date(c("2022-09-05", "2023-09-04")), hcal_monday_holidays(mon))) {
        d <- mon + (mon %in% holidays)
        expect_null(time_future_index(d, 6))
        data <- tibble::tibble(date = d, value = round(50 + 0.5 * seq_along(d), 2))
        fc   <- fc_forecast(hcal_refit(data), h = 4, actual_data = data)
        expect_equal(hcal_future(fc), as.Date("2024-11-11") + 7 * (1:4))
    }
})

test_that("weekly data whose last date was moved continue on the usual weekday", {
    mon <- as.Date("2022-01-03") + 7 * (0:149)
    # The last Monday moved to Tuesday, or to the Friday before, next to
    # another moved Monday
    for (shift in c(1, -3)) {
        d    <- mon + shift * (seq_along(mon) %in% c(100, 150))
        data <- tibble::tibble(date = d, value = round(50 + 0.5 * seq_along(d), 2))
        fc   <- fc_forecast(hcal_refit(data), h = 4, actual_data = data)
        expect_equal(hcal_future(fc), max(mon) + 7 * (1:4), info = shift)
        expect_null(time_future_index(d, 4))
    }
    # Data that move to another weekday for good keep the weekday of their
    # last date
    d    <- mon + (seq_along(mon) > 120)
    data <- tibble::tibble(date = d, value = round(50 + 0.5 * seq_along(d), 2))
    fc   <- fc_forecast(hcal_refit(data), h = 4, actual_data = data)
    expect_equal(hcal_future(fc), max(d) + 7 * (1:4))
})

test_that("Mon/Thu data continue Mondays and Thursdays when holidays move some Mondays", {
    d <- hcal_days("2022-01-03", 1094)
    d <- d[hcal_wday(d) %in% c(1, 4)]
    moved <- d %in% hcal_monday_holidays(d)
    expect_identical(sum(moved), 15L)
    d[moved] <- d[moved] + 1
    expected <- as.Date(c("2025-01-02", "2025-01-06", "2025-01-09", "2025-01-13"))
    expect_identical(time_future_index(d, 4), expected)
    # Also when the last date is a moved one
    last_moved <- c(d[d < as.Date("2024-12-30")], as.Date("2024-12-31"))
    expect_identical(time_future_index(last_moved, 4), expected)
})

test_that("time_future_index() learns the calendar from history", {
    idx  <- hcal_index("business_day")
    tail <- idx[81:90]
    expect_null(time_future_index(tail, 10))
    expect_identical(time_future_index(tail, 10, history = idx), hcal_expected$business_day)
    # History of another class is not used
    expect_null(time_future_index(tail, 10, history = as.POSIXct(idx)))
    # The future starts after the last date of idx, not of history
    expect_identical(
        time_future_index(idx[1:85], 3, history = idx),
        idx[86:88]
    )
})
