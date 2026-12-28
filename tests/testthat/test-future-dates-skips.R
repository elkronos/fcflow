# `.skip_values` and `.insert_values` turned off the correction of future dates that
# timetk gets wrong. A series every two months then continued with every three.

fds_new <- function(dates, h, ...) {
    data <- tibble::tibble(id = "a", date = dates, value = as.numeric(seq_along(dates)))
    out  <- suppressMessages(extend_timeseries(data, id, date, h, ...))
    new  <- out$date[is.na(out$value)]
    expect_identical(suppressMessages(future_frame_h(data["date"], h, ...))$date, new)
    new
}
fds_seq <- function(from, by, n = 34) seq(as.Date(from), by = by, length.out = n)

test_that("skipped and inserted dates are used with steps that timetk gets wrong", {
    series <- list(
        two_months   = fds_seq("2018-01-01", "2 months"),
        ends         = fds_seq("2018-02-01", "2 months") - 1,
        quarter_ends = fds_seq("2018-01-01", "quarter") - 1,
        four_weeks   = as.Date("2020-01-03") + 28 * 0:33
    )
    for (name in names(series)) {
        for (gap in list(35, c(5, 9))) {
            dates <- series[[name]][1:24][-gap]
            want  <- series[[name]][25:34]
            extra <- want[2] + 9
            expect_equal(fds_new(dates, 4, .skip_values = as.Date("2060-07-04")), want[1:4], info = name)
            expect_equal(fds_new(dates, 4, .skip_values = want[c(1, 3)]), want[c(2, 4:6)], info = name)
            expect_equal(fds_new(dates, 4, .insert_values = extra), c(want[1:2], extra, want[3]), info = name)
            expect_equal(
                fds_new(dates, 4, .skip_values = want[2], .insert_values = extra),
                c(want[1], extra, want[3:4]), info = name
            )
            expect_equal(fds_new(dates, 4, .skip_values = NULL), want[1:4], info = name)
        }
    }

    # As with monthly dates in timetk, any day of the month
    dates <- series$two_months
    expect_equal(fds_new(dates[1:24], 2, .skip_values = dates[25] + 3), dates[26:27])

    # Date-times keep their time
    times <- as.POSIXct(paste(dates, "06:00:00"), tz = "America/New_York")
    expect_equal(fds_new(times[1:24], 3, .skip_values = times[26]), times[c(25, 27, 28)])
})

test_that("a text horizon counts the skipped and inserted dates", {
    dates <- fds_seq("2018-01-01", "2 months")
    want  <- dates[25:30]
    extra <- want[2] + 9
    expect_equal(fds_new(dates[1:24], "1 year", .skip_values = as.Date("2060-07-04")), want)
    expect_equal(fds_new(dates[1:24], "1 year", .skip_values = want[2]), want[-2])
    expect_equal(fds_new(dates[1:24], "1 year", .insert_values = extra), sort(c(want, extra)))
})

test_that("a horizon in hours is an error for dates, not for date-times", {
    # The end of the horizon was a date-time, which was counted as a number of days
    series <- list(
        fds_seq("2024-01-01", "day", 60), fds_seq("2023-01-02", "week", 30),
        fds_seq("2018-01-01", "2 months", 24), fds_seq("2024-01-01", "2 days", 30)
    )
    message <- "time_formula can only include y, m, d"
    for (dates in series) {
        skip <- max(dates) + 1
        data <- tibble::tibble(id = "a", date = dates)
        for (h in c("72 hours", "2 days 12 hours", "90 mins")) {
            for (args in list(list(.skip_values = skip), list(.insert_values = skip))) {
                expect_error(suppressMessages(rlang::inject(extend_timeseries(data, id, date, h, !!!args))), message)
                expect_error(suppressMessages(rlang::inject(future_frame_h(data["date"], h, !!!args))), message)
            }
        }
    }

    times <- as.POSIXct("2024-01-01", tz = "UTC") + 36 * 3600 * 0:33
    expect_equal(fds_new(times[1:30], "144 hours", .skip_values = times[32]), times[c(31, 33, 34)])
})

test_that("fc_forecast(h = ) uses the skipped dates", {
    dates <- fds_seq("2018-01-01", "2 months")
    data  <- tibble::tibble(date = dates[1:24], value = as.numeric(1:24))
    fit   <- parsnip::fit(parsnip::set_engine(parsnip::linear_reg(), "lm"), value ~ date, data)
    fc    <- suppressMessages(fc_forecast(fc_table(fit), h = 3, actual_data = data, .skip_values = dates[26]))
    expect_equal(fc$.index[fc$.key == "prediction"], dates[c(25, 27, 28)])
})

test_that("series that timetk continues well get the same dates as from timetk", {
    days   <- as.Date("2023-01-02") + 0:100
    series <- list(
        day          = days,
        business_day = days[!format(days, "%u") %in% c("6", "7")],
        two_days     = as.Date("2023-01-02") + 2 * 0:30,
        week         = as.Date("2023-01-02") + 7 * 0:30,
        month        = fds_seq("2018-01-01", "month"),
        month_end    = fds_seq("2018-01-01", "month") - 1,
        quarter      = fds_seq("2018-01-01", "quarter"),
        four_months  = fds_seq("2018-01-01", "4 months"),
        hour         = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:40
    )
    for (name in names(series)) {
        data  <- tibble::tibble(date = series[[name]])
        plain <- suppressMessages(timetk::future_frame(data, date, 5))$date
        insert <- plain[2] + diff(as.numeric(plain))[2] / 2
        if (inherits(insert, "Date")) insert <- as.Date(floor(as.numeric(insert)), origin = "1970-01-01")
        cases <- list(
            list(.skip_values = plain[c(1, 3)]), list(.insert_values = insert),
            list(.skip_values = plain[2], .insert_values = insert)
        )
        for (args in cases) for (h in list(4, if (name == "hour") "5 hours" else "1 year")) {
            timetk <- suppressMessages(do.call(timetk::future_frame, c(list(data, quote(date), h), args)))
            expect_equal(do.call(fds_new, c(list(series[[name]], h), args)), timetk$date, info = name)
        }
    }
})

test_that("steps for which timetk repeats dates never lose the future rows silently", {
    # timetk gives each date twice, so a skipped one could leave no rows
    invalid <- "fc_future_dates_invalid"
    half    <- sort(c(fds_seq("2020-01-01", "month", 12), fds_seq("2020-01-15", "month", 12)))
    series  <- list(as.Date("2023-01-06") + 14 * 0:19, as.Date("2023-01-06") + 10 * 0:19, half)
    for (dates in series) {
        known <- dates[1:(length(dates) - 4)]
        want  <- utils::tail(dates, 4)
        data  <- tibble::tibble(id = "a", date = known, value = 1)
        for (h in list(1, 4, "1 year", "1 year 6 months")) {
            for (skip in list(want[1], want[2], as.Date("2060-07-04"))) {
                expect_error(suppressMessages(extend_timeseries(data, id, date, h, .skip_values = skip)), class = invalid)
                expect_error(suppressMessages(future_frame_h(data["date"], h, .skip_values = skip)), class = invalid)
            }
            # Without the arguments the dates are right
            new <- suppressMessages(extend_timeseries(data, id, date, if (is.numeric(h)) h else "1 year"))$date
            expect_equal(new[length(known) + 1], want[1])
        }
    }

    # No regular step
    irregular <- as.Date("2020-01-01") + cumsum(c(0, 13, 14, 15, 14, 13, 15, 14))
    plain     <- timetk::tk_make_future_timeseries(irregular, 4)
    expect_error(suppressMessages(future_frame_h(tibble::tibble(date = irregular), 4, .skip_values = plain[1])), class = invalid)
})

test_that("each series of a panel keeps its rows with skipped dates", {
    months <- fds_seq("2018-01-01", "month", 36)
    twos   <- fds_seq("2018-01-01", "2 months", 36)
    skip   <- twos[25:28]
    panel  <- tibble::tibble(
        id = rep(c("two", "one"), each = 24), date = c(twos[1:24], months[1:24]), value = 1
    )
    for (h in list(1, 4, "1 year", "1 year 6 months")) {
        out <- suppressMessages(extend_timeseries(panel, id, date, h, .skip_values = skip))
        new <- function(i) out$date[out$id == i & is.na(out$value)]
        expect_equal(new("two"), if (is.numeric(h)) twos[28 + seq_len(h)] else twos[29:if (h == "1 year") 30 else 33])
        one <- suppressMessages(timetk::future_frame(panel[panel$id == "one", "date"], date, h, .skip_values = skip))$date
        expect_equal(new("one"), one)

        # The same with grouped data
        frame <- suppressMessages(future_frame_h(dplyr::group_by(panel[c("id", "date")], id), h, .skip_values = skip))
        expect_equal(dplyr::group_vars(frame), "id")
        expect_equal(frame$date[frame$id == "two"], new("two"))
        expect_equal(frame$date[frame$id == "one"], one)
    }

    # Dates that are not in the future still stop with an error
    expect_error(
        suppressMessages(future_frame_h(tibble::tibble(date = twos[1:24]), 4, .insert_values = twos[3])),
        class = "fc_future_dates_invalid"
    )
})
