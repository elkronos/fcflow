# The future dates of fc_forecast(h = ) and extend_timeseries()

quiet_fd <- function(x) suppressWarnings(suppressMessages(x))
utc_fd   <- function(x) as.POSIXct(x, tz = "UTC")

# The last four dates of `dates` follow the others, without those in `drop`
expect_continued <- function(dates, drop = NULL) {
    n    <- length(dates) - 4
    d    <- tibble::tibble(id = "a", date = dates[setdiff(seq_len(n), drop)])
    d    <- dplyr::mutate(d, value = as.numeric(dplyr::row_number()))
    want <- dates[n + 1:4]

    fit <- parsnip::fit(parsnip::set_engine(parsnip::linear_reg(), "lm"), value ~ date, d)
    fc  <- suppressMessages(fc_forecast(fc_table(fit), h = 4, actual_data = d))
    expect_equal(fc$.index[fc$.key == "prediction"], want)
    out <- suppressMessages(extend_timeseries(d, id, date, 4))
    expect_equal(out$date[is.na(out$value)], want)
}

months_fd <- function(from, by, n = 28) seq(as.Date(from), by = by, length.out = n)

test_that("steps in days continue when dates are missing", {
    for (step in c(2, 7, 8, 10, 14, 15, 21, 28, 30, 42, 56, 84, 91)) {
        dates <- as.Date("2020-01-03") + step * 0:27
        expect_continued(dates)
        expect_continued(dates, 10)
        expect_continued(dates, c(3, 4, 9, 15, 20))
    }
    # More than half of the dates
    set.seed(1)
    expect_continued(as.Date("2020-01-03") + 14 * 0:63, sample(2:59, 34))
    # Midnights
    expect_continued(utc_fd("2020-01-03") + 86400 * 14 * 0:27, c(10, 11))
})

test_that("steps in months continue when dates are missing", {
    for (by in c("month", "2 months", "quarter", "4 months", "6 months", "year")) {
        dates <- months_fd("1995-01-01", by)
        expect_continued(dates, 10)
        expect_continued(dates - 1, c(5, 10, 11))
    }
    # The 30th, or the end of February
    ends  <- months_fd("2020-02-01", "month") - 1
    dates <- pmin(ends, as.Date(format(ends, "%Y-%m-01")) + 29)
    expect_continued(dates, c(4, 9))
})

test_that("two or three days of every month continue", {
    first <- months_fd("2020-01-01", "month", 14)
    expect_continued(sort(c(first, first + 14)))
    expect_continued(sort(c(first, first + 14)), c(6, 11))
    expect_continued(sort(c(first[-1] - 1, first + 14)))
    expect_continued(sort(c(first, first + 10, first + 20)), 7)
    # One missing row in a short series
    short <- sort(c(first, first + 14))[2:12]
    for (drop in 2:6) expect_continued(short, drop)
})

test_that("monthly dates that move with the weekends keep one date a month", {
    one_a_month <- function(dates) {
        d    <- tibble::tibble(id = "a", date = dates, value = as.numeric(seq_along(dates)))
        fit  <- parsnip::fit(parsnip::set_engine(parsnip::linear_reg(), "lm"), value ~ date, d)
        fc   <- quiet_fd(fc_forecast(fc_table(fit), h = 6, actual_data = d))
        out  <- quiet_fd(extend_timeseries(d, id, date, 6))
        text <- quiet_fd(extend_timeseries(d, id, date, "6 months"))
        for (new in list(fc$.index[fc$.key == "prediction"], out$date[is.na(out$value)], text$date[is.na(text$value)])) {
            expect_length(new, 6)
            expect_false(anyDuplicated(format(new, "%Y-%m")) > 0)
            expect_gt(as.numeric(min(new)), as.numeric(max(dates)) + 25)
        }
    }
    weekday <- function(x) as.integer(format(x, "%u"))
    # First, last and middle business days
    first <- months_fd("2011-12-01", "month", 9)
    one_a_month(first + c(0, 0, 0, 0, 0, 2, 1)[weekday(first)])
    last <- months_fd("2015-12-01", "month", 9) - 1
    one_a_month(last - pmax(0, weekday(last) - 5))
    middle <- months_fd("2011-10-15", "month", 12)
    one_a_month(middle - pmax(0, weekday(middle) - 5))

    # No start month gives a step of two days a month
    for (n in 4:12) for (start in 0:59) {
        first <- months_fd("2010-01-01", "month", 72)[start + seq_len(n)]
        step  <- regular_step(first + c(0, 0, 0, 0, 0, 2, 1)[weekday(first)])
        if (!is.null(step) && step$unit == "month") expect_length(step$days, 1)
    }

    # Two extra rows in a monthly series
    for (n in 5:8) {
        first <- months_fd("2020-01-01", "month", n)
        expect_null(regular_step(sort(c(first, first[2:3] + 14))))
    }
})

test_that("two or three dates in one month are not taken for days of every month", {
    start <- as.Date("2023-01-02")
    out   <- function(dates) quiet_fd(future_frame_h(tibble::tibble(date = dates), 4))$date
    expect_equal(out(start + c(0, 7)), start + 7 * 2:5)
    for (dates in list(start + c(0, 14), start + c(0, 10), start + c(0, 14, 28))) {
        step <- as.numeric(diff(dates))[1]
        expect_equal(out(dates), max(dates) + step * 1:4)
    }
})

test_that("date-times with steps of more than a day continue", {
    for (hours in c(30, 36, 60)) {
        dates <- utc_fd("2020-01-01") + 3600 * hours * 0:27
        expect_continued(dates)
        expect_continued(dates, c(5, 10))
    }
    # In clock time, also when it changes on 10 March
    dates <- lubridate::force_tz(utc_fd("2024-02-01") + 3600 * 36 * 0:27, "America/New_York")
    expect_continued(dates, 6)
})

test_that("text horizons work for these steps", {
    count <- function(dates, h) nrow(suppressMessages(future_frame_h(tibble::tibble(date = dates), h)))
    first <- months_fd("2020-01-01", "month", 12)
    expect_equal(count((as.Date("2020-01-03") + 14 * 0:23)[-10], "1 year"), 26)
    expect_equal(count(months_fd("2020-01-01", "quarter")[-10] - 1, "1 year"), 4)
    expect_equal(count(sort(c(first, first + 14)), "6 months"), 12)
    expect_equal(count(utc_fd("2020-01-01") + 3600 * 36 * 0:27, "6 days"), 4)
})

test_that("business days are left to timetk", {
    days <- as.Date("2023-01-02") + 0:100
    days <- tibble::tibble(date = days[!format(days, "%u") %in% c("6", "7")])
    expect_equal(
        quiet_fd(future_frame_h(days, 5)),
        quiet_fd(timetk::future_frame(days, date, 5))
    )
    expect_equal(
        quiet_fd(future_frame_h(days, 5, .inspect_weekdays = TRUE)),
        quiet_fd(timetk::future_frame(days, date, 5, .inspect_weekdays = TRUE))
    )
    # timetk reads this argument for daily data only
    dates <- as.Date("2020-01-03") + 14 * 0:23
    out   <- suppressMessages(future_frame_h(tibble::tibble(date = dates[-10]), 2, .inspect_weekdays = TRUE))
    expect_equal(out$date, dates[24] + c(14, 28))
})

test_that("dates that repeat or are in the past are never returned silently", {
    # No regular step
    dates <- as.Date("2020-01-01") + cumsum(c(0, 13, 14, 15, 14, 13, 15, 14))
    d     <- tibble::tibble(id = "b", date = dates, value = 1)
    expect_warning(out <- future_frame_h(d["date"], 3), class = "fc_future_dates_irregular")
    expect_equal(out$date, max(dates) + 14 * 1:3)

    regular <- tibble::tibble(id = "a", date = as.Date("2020-01-01") + 0:20, value = 1)
    expect_warning(
        out <- extend_timeseries(dplyr::bind_rows(regular, d), id, date, 3),
        "Series: b", class = "fc_future_dates_irregular"
    )
    expect_equal(out$date[out$id == "b" & is.na(out$value)], max(dates) + 14 * 1:3)
    expect_equal(out$date[out$id == "a" & is.na(out$value)], max(regular$date) + 1:3)

    # `.skip_values` needs the dates of timetk
    gap <- (as.Date("2020-01-03") + 14 * 0:23)[-10]
    expect_error(
        suppressMessages(future_frame_h(tibble::tibble(date = gap), 3, .skip_values = as.Date("2030-01-01"))),
        class = "fc_future_dates_invalid"
    )
})

test_that("a text horizon gives each series of a panel what it gets alone", {
    series <- list(
        monthly   = months_fd("2018-01-01", "month", 48),
        biweekly  = as.Date("2022-01-03") + 14 * 0:59,
        bimonthly = months_fd("2018-01-01", "2 months", 24),
        daily     = as.Date("2023-01-01") + 0:99,
        tenday    = (as.Date("2022-01-01") + 10 * 0:59)[-10]
    )
    panel  <- function(ids) dplyr::bind_rows(lapply(ids, function(i) tibble::tibble(id = i, date = series[[i]], value = 1)))
    extend <- function(data) suppressMessages(extend_timeseries(data, id, date, "1 year"))
    alone  <- lapply(stats::setNames(nm = names(series)), function(i) extend(panel(i)))
    expect_equal(sum(is.na(alone$bimonthly$value)), 6)
    expect_equal(sum(is.na(alone$biweekly$value)), 26)

    for (ids in list(names(series), c("biweekly", "monthly"), c("bimonthly", "monthly"))) {
        out <- extend(panel(ids))
        expect_setequal(out$id, ids)
        for (i in ids) expect_equal(out[out$id == i, ], alone[[i]])
        # Like a horizon in rows
        rows <- extend_timeseries(panel(ids), id, date, 2)
        expect_equal(unique(out$id), unique(rows$id))
        expect_identical(attributes(out)[c("class", "names")], attributes(rows)[c("class", "names")])
    }
})

test_that("future date-times keep the time of the day", {
    six <- utc_fd("2024-01-01 06:00:00") + 86400 * 0:63
    expect_continued(six)
    expect_continued(six, c(10, 30))
    expect_continued(six[1 + 2 * 0:27], 5)
    expect_continued(six[1 + 7 * 0:8])
    expect_continued(lubridate::force_tz(as.POSIXct(paste(months_fd("2020-01-31", "2 months") - 5, "06:30"), tz = "UTC")), 9)

    # In local time across a clock change
    ny <- as.POSIXct(paste(as.Date("2024-02-20") + 0:40, "08:00:00"), tz = "America/New_York")
    expect_continued(ny)
    expect_continued(ny, 5)
    # The same instants in UTC: 13:00, then 12:00
    in_utc <- ny
    attr(in_utc, "tzone") <- "UTC"
    expect_continued(in_utc)
    # Two dates before the hour that does not exist
    expect_equal(
        suppressMessages(future_frame_h(tibble::tibble(date = ny[19:20]), 2))$date,
        ny[21:22]
    )

    # A day without midnight
    chile <- as.POSIXct(paste(as.Date("2024-08-20") + 0:21, "06:00:00"), tz = "America/Santiago")
    expect_continued(chile, 5)

    # One other time does not count, also when it is the last one
    for (i in c(20, 60)) {
        odd    <- six[1:60]
        odd[i] <- odd[i] + 300
        expect_equal(suppressMessages(future_frame_h(tibble::tibble(date = odd), 2))$date, six[61:62])
    }

    # The days are those of timetk
    days   <- six[!format(six, "%u") %in% c("6", "7")]
    timetk <- quiet_fd(timetk::future_frame(tibble::tibble(date = as.Date(days)), date, 9, .inspect_weekdays = TRUE))$date
    out    <- quiet_fd(future_frame_h(tibble::tibble(date = days), 9, .inspect_weekdays = TRUE))$date
    expect_equal(out, utc_fd(paste(timetk, "06:00:00")))
    expect_equal(
        suppressMessages(future_frame_h(tibble::tibble(date = six[1:30]), "2 weeks"))$date,
        six[31:44]
    )
})

test_that("a seasonal model gives each future date-time its own value", {
    snaive <- parsnip::set_engine(naive_reg(seasonal_period = 7), "snaive")
    recipe <- function(d) recipes::recipe(value ~ date, dplyr::select(d, date, value))
    for (time in c("00:00:00", "06:00:00", "12:00:00", "16:00:00")) {
        dates <- as.POSIXct(paste(as.Date("2024-01-01") + 0:76, time), tz = "UTC")
        d     <- tibble::tibble(id = "a", date = dates[1:70], value = rep(10 * 1:7, 10))
        check <- function(fc) {
            fc <- dplyr::filter(fc, .key == "prediction")
            expect_equal(fc$.index, dates[71:77])
            expect_equal(fc$.value, 10 * 1:7)
        }

        fit <- quiet_fd(parsnip::fit(snaive, value ~ date, d))
        check(quiet_fd(fc_forecast(fc_table(fit), h = 7, actual_data = d)))
        fit   <- quiet_fd(parsnip::fit(snaive, value ~ date, d[1:63, ]))
        refit <- quiet_fd(fc_refit(fc_calibrate(fc_table(fit), d[64:70, ]), d))
        check(quiet_fd(fc_forecast(refit, h = 7, actual_data = d)))

        nested <- quiet_fd(
            extend_timeseries(d, id, date, 7) %>%
                nest_timeseries(id, 7) %>%
                split_nested_timeseries(7) %>%
                fc_nested_fit(workflows::workflow(recipe(d), snaive), control = control_nested_fit(verbose = FALSE)) %>%
                fc_nested_refit(control = control_nested_refit(verbose = FALSE))
        )
        check(extract_nested_future_forecast(nested))
        check(quiet_fd(fc_nested_forecast(nested, h = 7, control = control_nested_forecast(verbose = FALSE))))
    }
})

test_that("weekly to yearly date-times keep their time and season", {
    steps <- list(week = 4, month = 12, quarter = 4, year = 3)
    for (by in names(steps)) {
        k     <- steps[[by]]
        dates <- as.POSIXct(paste(months_fd("1980-01-01", by, 6 * k + k), "16:00:00"), tz = "UTC")
        d     <- tibble::tibble(date = dates[1:(6 * k)], value = rep(10 * 1:k, 6))
        fit   <- quiet_fd(parsnip::fit(parsnip::set_engine(naive_reg(seasonal_period = k), "snaive"), value ~ date, d))
        fc    <- quiet_fd(fc_forecast(fc_table(fit), h = k, actual_data = d))
        fc    <- dplyr::filter(fc, .key == "prediction")
        expect_equal(fc$.index, utils::tail(dates, k))
        expect_equal(fc$.value, 10 * 1:k)
    }
})
