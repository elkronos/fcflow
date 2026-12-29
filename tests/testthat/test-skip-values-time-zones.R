# timetk reads the dates of a series in their own time zone, and `.skip_values` and
# `.insert_values` in UTC. In Europe/Paris it skipped February instead of March, without
# a warning. Such a request now stops with an error.

svt_class  <- "fc_skip_values_misapplied"
svt_months <- seq(as.Date("2018-01-01"), by = "month", length.out = 36)
svt_time   <- function(days, tz, clock = "00:00:00") as.POSIXct(paste(days, clock), tz = tz)
svt_new    <- function(dates, h, ...) {
    data <- tibble::tibble(id = "a", date = dates, value = 1)
    out  <- suppressMessages(extend_timeseries(data, id, date, h, ...))
    new  <- out$date[is.na(out$value)]
    expect_identical(suppressMessages(future_frame_h(data["date"], h, ...))$date, new)
    new
}
svt_stops <- function(dates, h, ...) {
    data <- tibble::tibble(id = "a", date = dates, value = 1)
    expect_error(suppressMessages(extend_timeseries(data, id, date, h, ...)), class = svt_class)
    expect_error(suppressMessages(future_frame_h(data["date"], h, ...)), class = svt_class)
}

test_that("skipping another month than the one asked for is an error", {
    for (tz in c("Europe/Paris", "Asia/Tokyo")) for (by in c("month", "quarter", "year")) {
        dates <- svt_time(seq(as.Date("1990-01-01"), by = by, length.out = 30), tz)
        for (h in list(1, 4, "3 years")) for (i in list(25, 26, 25:27)) {
            if (max(i) > 25 && identical(h, 1)) next
            svt_stops(dates[1:24], h, .skip_values = dates[i])
        }
        svt_stops(dates[1:24], 4, .skip_values = c(dates[26], NA))
    }
    # The month before is the last one of the horizon
    paris <- svt_time(svt_months, "Europe/Paris")
    svt_stops(paris[1:24], "3 months", .skip_values = paris[28])
    # The same moment, shown in UTC
    svt_stops(paris[1:24], 4, .skip_values = lubridate::with_tz(paris[26], "UTC"))
    # Behind UTC, with a time late in the day
    ends <- svt_time(svt_months - 1, "America/New_York", "20:00:00")
    svt_stops(ends[1:24], 4, .skip_values = ends[26])
    # In UTC this date is midnight of the next month, but it is a date of the series
    april <- lubridate::with_tz(ends[29], "UTC")
    expect_equal(format(april), "2020-05-01")
    svt_stops(ends[1:24], 7, .skip_values = april)
    svt_stops(ends[1:28], 7, .skip_values = april)
})

test_that("a date-time that skips another month of a Date column is an error", {
    svt_stops(svt_months[1:24], 4, .skip_values = svt_time(svt_months[26], "Europe/Paris"))
    expect_equal(svt_new(svt_months[1:24], 3, .skip_values = as.POSIXct(svt_months[26])), svt_months[c(25, 27, 28)])
})

test_that("a text that timetk does not read for quarters is an error", {
    quarters <- seq(as.Date("2018-01-01"), by = "quarter", length.out = 16)
    svt_stops(quarters[1:12], 3, .skip_values = "2021-04-01")
    expect_equal(svt_new(quarters[1:12], 3, .skip_values = "2021 Q2"), quarters[c(13, 15, 16)])
})

test_that("inserting another month than the one asked for is an error", {
    years  <- svt_time(seq(as.Date("1990-01-01"), by = "year", length.out = 30), "Europe/Paris")
    insert <- svt_time("2014-03-01", "Europe/Paris")
    for (h in list(2, 4, "4 years")) svt_stops(years[1:24], h, .insert_values = insert)
    expect_equal(svt_new(years[1:24], 3, .insert_values = insert + 86400), sort(c(years[25:26], insert)))
})

test_that("skipping or inserting another hour is an error outside UTC", {
    for (tz in c("Europe/Paris", "America/New_York")) for (step in c(3600, 6 * 3600)) {
        hours <- svt_time("2024-01-01", tz) + step * 0:59
        svt_stops(hours[1:48], 4, .skip_values = hours[50])
        svt_stops(hours[1:48], 4, .insert_values = hours[50] + step / 2 + 60)
    }
    hours <- svt_time("2024-01-01", "UTC") + 3600 * 0:59
    expect_equal(svt_new(hours[1:48], 3, .skip_values = hours[50]), hours[c(49, 51, 52)])
    expect_equal(svt_new(hours[1:48], 3, .insert_values = hours[50] + 60), sort(c(hours[49:50], hours[50] + 60)))
})

test_that("a time in UTC that is used by its clock time gives a warning", {
    warned <- function(dates, h, ...) {
        data <- tibble::tibble(id = "a", date = dates, value = 1)
        expect_warning(new <- suppressMessages(future_frame_h(data["date"], h, ...))$date, class = "fc_skip_values_unclear")
        expect_warning(out <- suppressMessages(extend_timeseries(data, id, date, h, ...)), "Series: a", class = "fc_skip_values_unclear")
        expect_equal(out$date[is.na(out$value)], new)
        new
    }
    hours <- svt_time("2024-01-01", "America/New_York") + 3600 * 0:59
    # The same moment as 01:00 in New York, and 06:00 on the clock
    skip  <- lubridate::with_tz(hours[50], "UTC")
    expect_equal(warned(hours[1:48], 8, .skip_values = skip), hours[c(49:54, 56, 57)])
    expect_equal(warned(hours[1:48], 4, .skip_values = skip), hours[49:52])
    expect_equal(warned(hours[1:48], 8, .insert_values = skip + 1800), c(hours[49:55], hours[55] + 1800))
    # 01:00 on the clock can be what was meant, so its dates are kept
    clock <- lubridate::force_tz(hours[50], "UTC")
    expect_equal(warned(hours[1:48], 3, .skip_values = clock), hours[c(49, 51, 52)])

    # What the warning advises, and a value that is not in the future
    utc <- lubridate::with_tz(hours, "UTC")
    expect_no_warning(new <- svt_new(utc[1:48], 3, .skip_values = skip))
    expect_equal(new, utc[c(49, 51, 52)])
    expect_no_warning(svt_new(hours[1:48], 3, .skip_values = lubridate::with_tz(hours[5], "UTC")))
})

test_that("requests that are applied keep their dates", {
    want <- c(25, 27, 28)
    for (tz in c("Date", "UTC", "America/New_York")) {
        dates <- if (tz == "Date") svt_months else svt_time(svt_months, tz)
        skips <- list(
            dates[26], dates[c(26, 26)], c(dates[26], NA), dates[c(26, 3)], svt_months[26],
            as.POSIXct(svt_months[26]), "2020-02", "2020-02-01", zoo::as.yearmon("2020-02")
        )
        for (skip in skips) expect_equal(svt_new(dates[1:24], 3, .skip_values = skip), dates[want], info = tz)
        for (skip in list(dates[24], dates[36], dates[NA_integer_])) {
            expect_equal(svt_new(dates[1:24], 3, .skip_values = skip), dates[25:27], info = tz)
        }
    }
    # In Paris, what does not depend on the time zone
    paris <- svt_time(svt_months, "Europe/Paris")
    for (skip in list("2020-02", svt_months[26], as.POSIXct(svt_months[26]), zoo::as.yearmon("2020-02"))) {
        expect_equal(svt_new(paris[1:24], 3, .skip_values = skip), paris[want])
    }
    noon <- svt_time(svt_months, "Europe/Paris", "12:00:00")
    expect_equal(svt_new(noon[1:24], 3, .skip_values = noon[26]), noon[want])

    # The start of the next month in UTC, after the horizon
    ny <- svt_time(svt_months, "America/New_York")
    expect_equal(svt_new(ny[1:24], 1, .skip_values = as.POSIXct(svt_months[26])), ny[25])
})

test_that("inserted dates can take all rows of the horizon", {
    # The next regular date is then after the last row. It is not missing.
    years  <- seq(as.Date("2000-01-01"), by = "year", length.out = 24)
    insert <- as.Date(c("2023-05-01", "2023-07-01"))
    for (tz in c("Date", "UTC", "America/New_York")) {
        zone <- function(days) if (tz == "Date") days else svt_time(days, tz)
        expect_equal(svt_new(zone(years), 1, .insert_values = zone(insert[2])), zone(insert[2]), info = tz)
        expect_equal(svt_new(zone(years), 2, .insert_values = zone(insert)), zone(insert), info = tz)
        expect_equal(svt_new(zone(years), 2, .insert_values = zone(insert[2])), zone(c(insert[2], as.Date("2024-01-01"))), info = tz)
        # The regular date is skipped as well
        new <- svt_new(zone(years), 1, .insert_values = zone(insert[2]), .skip_values = zone(as.Date("2024-01-01")))
        expect_equal(new, zone(insert[2]), info = tz)
    }
    weeks <- seq(as.Date("2022-01-03"), by = "28 days", length.out = 20)
    for (h in list(1, "2 weeks")) expect_equal(svt_new(weeks, h, .insert_values = max(weeks) + 10), max(weeks) + 10)
    hours <- svt_time("2024-01-01", "UTC") + 3600 * 0:47
    for (h in list(1, "30 minutes")) expect_equal(svt_new(hours, h, .insert_values = max(hours) + 1800), max(hours) + 1800)

    # Not in Paris, where timetk reads the first of the month as the month before
    paris <- svt_time(years, "Europe/Paris")
    svt_stops(paris, 1, .insert_values = svt_time(insert[2], "Europe/Paris"))

    data  <- tibble::tibble(date = years, value = 1:24 + sin(1:24))
    table <- fc_table(parsnip::fit(parsnip::set_engine(parsnip::linear_reg(), "lm"), value ~ date, data))
    fc    <- suppressMessages(fc_forecast(table, h = 1, actual_data = data, .insert_values = insert[2]))
    expect_equal(fc$.index[fc$.key == "prediction"], insert[2])
})

test_that("a text horizon that ends between two dates is checked to its end", {
    # Also when the clocks change within the horizon
    for (start in c("2024-01-01", "2024-03-09")) {
        hours <- svt_time(start, "America/New_York") + 3600 * 0:24
        last  <- max(hours)
        svt_stops(hours, "30 minutes", .insert_values = last + 900)
        svt_stops(hours, "90 minutes", .insert_values = last + 4500)
        # After the end
        expect_length(svt_new(hours, "30 minutes", .insert_values = last + 4500), 0)
        expect_equal(svt_new(hours, "90 minutes", .insert_values = last + 6000), last + 3600)
    }
})

test_that("only the series of a panel that are not right are reported", {
    # Repeated dates within a series are kept
    panel <- tibble::tibble(
        id = rep(c("noon", "midnight"), each = 25),
        date = c(svt_time(svt_months[c(1:24, 24)], "Europe/Paris", "12:00:00"), svt_time(svt_months[c(1:24, 24)], "Europe/Paris")),
        value = 1
    )
    skip <- svt_time(svt_months[26], "Europe/Paris")
    error <- expect_error(suppressMessages(extend_timeseries(panel, id, date, 3, .skip_values = skip)), class = svt_class)
    expect_match(conditionMessage(error), "as.Date(date, tz", fixed = TRUE)

    noon <- panel[panel$id == "noon", ]
    out  <- suppressMessages(extend_timeseries(noon, id, date, 3, .skip_values = noon$date[1] + 795 * 86400))
    expect_equal(out$date[is.na(out$value)], svt_time(svt_months[c(25, 26, 28)], "Europe/Paris", "12:00:00"))
})

test_that("fc_forecast(h = ) stops with the same error", {
    dates <- svt_time(svt_months, "Europe/Paris")
    data  <- tibble::tibble(date = dates[1:24], value = as.numeric(1:24))
    fit   <- parsnip::fit(parsnip::set_engine(parsnip::linear_reg(), "lm"), value ~ date, data)
    table <- fc_table(fit)
    expect_error(
        suppressMessages(fc_forecast(table, h = 3, actual_data = data, .skip_values = dates[26])),
        class = svt_class
    )
    calibrated <- suppressMessages(fc_calibrate(table, data[13:24, ], quiet = TRUE))
    expect_error(suppressMessages(fc_forecast(calibrated, h = 3, .skip_values = dates[26])), class = svt_class)
})

test_that("fc_forecast(h = ) gives the warning", {
    hours <- svt_time("2024-01-01", "America/New_York") + 3600 * 0:59
    data  <- tibble::tibble(date = hours[1:48], value = as.numeric(1:48))
    table <- fc_table(parsnip::fit(parsnip::set_engine(parsnip::linear_reg(), "lm"), value ~ date, data))
    expect_warning(
        suppressMessages(fc_forecast(table, h = 8, actual_data = data, .skip_values = lubridate::with_tz(hours[50], "UTC"))),
        class = "fc_skip_values_unclear"
    )
})

test_that("the dates before the recipe are checked when these are continued", {
    skip_if_not_installed("workflows")
    skip_if_not_installed("recipes")
    # The recipe changes the time zone. Its dates are not the ones that are continued.
    make <- function(tz, to) {
        dates <- svt_time(svt_months, tz)
        data  <- tibble::tibble(date = dates[1:24], value = as.numeric(1:24))
        rec   <- recipes::recipe(value ~ date, data)
        rec   <- recipes::step_mutate(rec, date = lubridate::force_tz(date, !!to) + 7200)
        wf    <- workflows::workflow(rec, parsnip::set_engine(parsnip::linear_reg(), "lm"))
        cal   <- suppressMessages(fc_calibrate(fc_table(parsnip::fit(wf, data)), data[7:24, ], quiet = TRUE))
        suppressMessages(fc_forecast(cal, h = 3, .skip_values = dates[26]))
    }
    fc <- make("UTC", "Asia/Tokyo")
    expect_equal(format(fc$.index[fc$.key == "prediction"], "%Y-%m"), c("2020-01", "2020-03", "2020-04"))
    expect_error(make("Europe/Paris", "UTC"), class = svt_class)
})

# A calibrated table keeps the dates after the recipe, and `h` extends these when the recipe
# keeps them. The values are dates of the data.
svt_recipe <- function(dates, n, change, h, ..., new = "date") {
    data <- tibble::tibble(date = dates[seq_len(n)], value = seq_len(n) + sin(seq_len(n)))
    rec  <- recipes::step_mutate(recipes::recipe(value ~ date, data), !!new := !!change)
    if (new != "date") rec <- recipes::step_rm(rec, date)
    wf   <- workflows::workflow(rec, parsnip::set_engine(parsnip::linear_reg(), "lm"))
    cal  <- suppressMessages(fc_calibrate(fc_table(parsnip::fit(wf, data)), data[(n - 11):n, ], quiet = TRUE))
    fc   <- suppressMessages(fc_forecast(cal, h = h, ...))
    fc$.index[fc$.key == "prediction"]
}
svt_days <- function(x) format(x, "%Y-%m-%d")

test_that("a recipe that turns date-times into days gets the dates of the data", {
    skip_if_not_installed("workflows")
    skip_if_not_installed("recipes")
    months <- seq(as.Date("2018-01-01"), by = "month", length.out = 40)
    want   <- c("2021-01-01", "2021-03-01", "2021-04-01")
    cases  <- list(
        list(lubridate::with_tz(svt_time(months, "Asia/Tokyo"), "UTC"), "Asia/Tokyo"),
        list(lubridate::with_tz(svt_time(months, "Europe/Paris"), "UTC"), "Europe/Paris"),
        list(svt_time(months - 1, "America/New_York", "20:00:00"), "UTC")
    )
    for (case in cases) {
        dates  <- case[[1]]
        change <- rlang::expr(as.Date(date, tz = !!case[[2]]))
        # The day on the clock of the data is that date as well
        for (skip in list(dates[38], c(dates[38], NA, dates[3]), clock_day(dates[38]))) {
            expect_no_warning(new <- svt_recipe(dates, 36, change, 3, .skip_values = skip))
            expect_equal(svt_days(new), want, info = case[[2]])
        }
        expect_equal(svt_days(svt_recipe(dates, 36, change, "3 months", .skip_values = dates[38])), want[1:2])
        # February after the recipe is January in the data
        expect_warning(new <- svt_recipe(dates, 36, change, 3, .skip_values = "2021-02"), class = "fc_skip_values_unclear")
        expect_equal(svt_days(new), want)
    }
    ends <- months - 1
    expect_equal(
        svt_days(svt_recipe(svt_time(ends, "UTC"), 36, quote(lubridate::ceiling_date(date, "month")), 3, .skip_values = svt_time(ends[38], "UTC"))),
        want
    )
})

test_that("a recipe that floors the dates gets the dates of the data", {
    skip_if_not_installed("workflows")
    skip_if_not_installed("recipes")
    weeks <- as.Date("2023-01-04") + 7 * 0:59
    floor <- quote(lubridate::floor_date(date, "week", week_start = 1))
    # A Saturday is no date of either
    for (skip in list(weeks[50], c(weeks[50], weeks[51] + 3))) {
        expect_no_warning(new <- svt_recipe(weeks, 48, floor, 3, .skip_values = skip))
        expect_equal(as.Date(new), weeks[c(49, 51, 52)] - 2)
    }
    # The Monday that an earlier forecast shows is no date of the data
    expect_warning(new <- svt_recipe(weeks, 48, floor, 3, .skip_values = weeks[50] - 2), class = "fc_skip_values_unclear")
    expect_equal(as.Date(new), weeks[c(49, 51, 52)] - 2)
    expect_no_warning(new <- svt_recipe(weeks, 48, floor, 3, .skip_values = as.Date("2023-12-16")))
    expect_equal(as.Date(new), weeks[49:51] - 2)

    hour <- quote(lubridate::floor_date(date, "hour"))
    for (tz in c("UTC", "America/New_York", "Asia/Tokyo")) {
        hours <- svt_time("2024-01-01", tz, "00:10:00") + 3600 * 0:59
        for (skip in list(hours[50], hours[50] - 600)) {
            if (tz == "UTC") {
                clear <- if (skip == hours[50]) expect_no_warning else expect_warning
                clear(new <- svt_recipe(hours, 48, hour, 3, .skip_values = skip))
                expect_equal(new, hours[c(49, 51, 52)] - 600)
            } else {
                expect_error(svt_recipe(hours, 48, hour, 3, .skip_values = skip), class = svt_class)
            }
        }
    }
})

test_that("a recipe that moves the dates gets the inserted dates of the data", {
    skip_if_not_installed("workflows")
    skip_if_not_installed("recipes")
    hours <- svt_time("2024-01-01", "UTC") + 3600 * 0:59
    due   <- quote(date + 30 * 86400)
    new   <- svt_recipe(hours, 48, due, 3, .insert_values = hours[50] + 1800, new = "due")
    expect_equal(new, sort(c(hours[49:50], hours[50] + 1800)) + 30 * 86400)

    # The dates after this recipe go back in time
    back <- quote(as.Date("2030-01-01") - as.numeric(date - as.Date("2018-01-01")))
    expect_error(svt_recipe(svt_months, 24, back, 3, .skip_values = svt_months[26]), class = svt_class)
})

test_that("values that are only dates after the recipe give a warning", {
    skip_if_not_installed("workflows")
    skip_if_not_installed("recipes")
    weeks  <- as.Date("2023-01-04") + 7 * 0:59
    monday <- weeks - 2
    warns  <- function(dates, change, h, ..., want) {
        expect_warning(new <- svt_recipe(dates, 48, change, h, ...), class = "fc_skip_values_unclear")
        expect_equal(svt_days(new), svt_days(want))
    }
    floor <- quote(lubridate::floor_date(date, "week", week_start = 1))
    # Also when it is the last date of a text horizon
    warns(weeks, floor, "3 weeks", .skip_values = monday[51], want = monday[49:50])
    expect_no_warning(new <- svt_recipe(weeks, 48, floor, "3 weeks", .skip_values = weeks[51]))
    expect_equal(as.Date(new), monday[49:50])

    # Days, for a recipe that turns date-times into days
    days <- quote(as.Date(lubridate::floor_date(date, "week", week_start = 1)))
    warns(svt_time(weeks, "UTC"), days, 3, .skip_values = monday[50], want = monday[c(49, 51, 52)])
    expect_no_warning(new <- svt_recipe(svt_time(weeks, "UTC"), 48, days, 3, .skip_values = weeks[50]))
    expect_equal(as.Date(new), monday[c(49, 51, 52)])
})

test_that("skipped dates outside the horizon work when a recipe turns dates into date-times", {
    skip_if_not_installed("workflows")
    skip_if_not_installed("recipes")
    for (by in c("day", "week", "month")) {
        dates <- seq(as.Date("2023-01-01"), by = by, length.out = 70)
        for (new in c("date", "stamp")) {
            make <- function(...) {
                expect_no_warning(out <- svt_recipe(dates, 60, quote(as.POSIXct(date, tz = "UTC")), 4, ..., new = new))
                svt_days(out)
            }
            # Before the horizon, after it, and in it
            expect_equal(make(.skip_values = dates[3]), svt_days(dates[61:64]))
            expect_equal(make(.skip_values = dates[69]), svt_days(dates[61:64]))
            expect_equal(make(.skip_values = dates[c(3, 62)]), svt_days(dates[c(61, 63:65)]))
            # A holiday that is no date of the series
            if (by == "week") expect_equal(make(.skip_values = dates[62] + 1), svt_days(dates[61:64]))
        }
    }
})

test_that("days and texts for hours are an error when the clocks change in the horizon", {
    # timetk stops for these values, but fcflow counts the dates when the clocks change
    ny    <- "America/New_York"
    hours <- svt_time("2024-02-20", ny) + 3600 * 0:335
    for (h in c(168, 720)) {
        svt_stops(hours, h, .skip_values = "2024-03-06 12:00:00")
        svt_stops(hours, h, .skip_values = as.Date("2024-03-06"))
        svt_stops(hours, h, .skip_values = c("2023-01-01", "2024-03-06"))
        svt_stops(hours, h, .insert_values = "2024-03-06 12:30:00")
        svt_stops(hours, h, .skip_values = zoo::as.yearmon("2024-03"))
    }
    # In autumn
    svt_stops(svt_time("2024-10-15", ny) + 3600 * 0:335, 168, .skip_values = "2024-10-30 12:00:00")

    # Nothing to skip or to insert in the horizon. The start of 6 March is there already.
    want <- max(hours) + 3600 * 1:168
    for (out in list("2024-02-21 12:00:00", as.Date(c("2024-02-21", NA)), as.Date("2024-03-13"), NA)) {
        expect_equal(svt_new(hours, 168, .skip_values = out), want)
    }
    for (out in list("2024-03-12 12:30:00", as.Date(c("2024-03-06", "2024-03-13")), NA)) {
        expect_equal(svt_new(hours, 168, .insert_values = out), want)
    }

    # The time of a text is also lost for steps of 36 hours, which are always counted
    steps <- svt_time("2024-02-01", "UTC") + 36 * 3600 * 0:40
    svt_stops(steps, 4, .insert_values = "2024-04-03 12:30:00")
    expect_equal(svt_new(steps, 2, .insert_values = "2024-04-03 00:00:00"), max(steps) + 3600 * c(36, 48))
    expect_equal(svt_new(steps, 2, .insert_values = "2024-06-03 12:30:00"), max(steps) + 3600 * c(36, 72))

    data  <- tibble::tibble(date = hours, value = sin(seq_along(hours) / 4))
    table <- fc_table(parsnip::fit(parsnip::set_engine(parsnip::linear_reg(), "lm"), value ~ date, data))
    expect_error(
        suppressMessages(fc_forecast(table, h = 168, actual_data = data, .skip_values = "2024-03-06 12:00:00")),
        class = svt_class
    )
})

test_that("days outside the horizon give no warning when a recipe floors date-times to days", {
    skip_if_not_installed("workflows")
    skip_if_not_installed("recipes")
    days  <- as.Date("2023-01-02") + 0:89
    days  <- days[!format(days, "%u") %in% c("6", "7")]
    floor <- quote(lubridate::floor_date(date, "day"))
    for (tz in c("UTC", "America/New_York")) {
        dates <- svt_time(days, tz, "08:30:00")
        make  <- function(...) {
            warned <- character()
            new <- withCallingHandlers(
                svt_recipe(dates, 60, floor, 3, ..., .inspect_weekdays = TRUE),
                warning = function(w) {
                    warned <<- c(warned, conditionMessage(w))
                    invokeRestart("muffleWarning")
                }
            )
            expect_false(any(grepl("does not match class", warned)))
            svt_days(new)
        }
        holidays <- as.Date(c("2023-01-16", "2023-04-10", "2023-12-25"))
        # Also a Saturday in the horizon
        expect_equal(make(.skip_values = holidays), svt_days(days[61:63]))
        expect_equal(make(.skip_values = days[60] + 1), svt_days(days[61:63]))
        expect_equal(make(.insert_values = as.Date("2023-04-15")), svt_days(days[61:63]))
        # And in it
        expect_equal(make(.skip_values = c(holidays, days[62])), svt_days(days[c(61, 63, 64)]))
    }
})

test_that("hours outside the horizon can be skipped when a recipe floors them", {
    skip_if_not_installed("workflows")
    skip_if_not_installed("recipes")
    hour <- quote(lubridate::floor_date(date, "hour"))
    for (tz in c("Europe/Paris", "America/New_York", "UTC")) {
        hours <- svt_time("2024-01-01", tz, "00:20:00") + 3600 * 0:79
        for (h in list(3, 12, "12 hours")) {
            want <- hours[48 + seq_len(if (is.character(h)) 12 else h)] - 1200
            for (i in c(20, 44:47, 61:65)) {
                expect_no_warning(new <- svt_recipe(hours, 48, hour, h, .skip_values = hours[i]))
                expect_equal(new, want, info = paste(tz, h, i))
            }
        }
        expect_equal(svt_recipe(hours, 48, hour, 12, .skip_values = hours[61], .insert_values = NULL), hours[49:60] - 1200)
    }
})

test_that("a day that fits one date of the data and another after the recipe is the one shown", {
    skip_if_not_installed("workflows")
    skip_if_not_installed("recipes")
    days <- as.Date("2023-11-01") + 0:59
    for (tz in c("Asia/Tokyo", "Europe/Paris")) {
        # The day in UTC is the day before
        dates <- lubridate::with_tz(svt_time(days, tz), "UTC")
        local <- rlang::expr(as.Date(date, tz = !!tz))
        for (value in list(days[50], format(days[50]))) {
            expect_warning(new <- svt_recipe(dates, 48, local, 3, .skip_values = value), class = "fc_skip_values_unclear")
            expect_equal(svt_days(new), svt_days(days[c(49, 51, 52)]), info = tz)
        }
        # The moment of a date is clear
        expect_no_warning(new <- svt_recipe(dates, 48, local, 3, .skip_values = dates[50]))
        expect_equal(svt_days(new), svt_days(days[c(49, 51, 52)]), info = tz)
        # Earlier days change nothing
        expect_no_warning(new <- svt_recipe(dates, 48, local, 3, .skip_values = days[20]))
        expect_equal(svt_days(new), svt_days(days[49:51]), info = tz)
    }
})

test_that("a holiday that is only a day after the recipe is skipped", {
    skip_if_not_installed("workflows")
    skip_if_not_installed("recipes")
    work     <- as.Date("2023-06-05") + 0:240
    work     <- work[!format(work, "%u") %in% c("6", "7")]
    n        <- which(work == as.Date("2023-12-22"))
    holidays <- as.Date(c("2023-07-04", "2023-11-23", "2023-12-25", "2024-01-01"))
    for (zone in list(c("America/New_York", "20:00:00"), c("America/Los_Angeles", "18:00:00"))) {
        # An evening in America is the next day in UTC
        floor <- rlang::expr(lubridate::floor_date(lubridate::with_tz(date, !!zone[1]), "day"))
        dates <- lubridate::with_tz(svt_time(work, zone[1], zone[2]), "UTC")
        for (skipped in list(holidays[3], holidays)) {
            new  <- suppressWarnings(svt_recipe(dates, n, floor, 7, .skip_values = skipped, .inspect_weekdays = TRUE))
            left <- work[-seq_len(n)]
            expect_equal(svt_days(new), svt_days(left[!left %in% skipped][1:7]), info = zone[1])
        }
        weeks <- as.Date("2022-08-29") + 7 * 0:90
        dates <- lubridate::with_tz(svt_time(weeks, zone[1], zone[2]), "UTC")
        new   <- suppressWarnings(svt_recipe(dates, 69, floor, 3, .skip_values = weeks[70]))
        expect_equal(svt_days(new), svt_days(weeks[71:73]), info = zone[1])
    }
})

test_that("a day of the data that the recipe moves is skipped without a warning", {
    skip_if_not_installed("workflows")
    skip_if_not_installed("recipes")
    utc   <- quote(lubridate::with_tz(date, "UTC"))
    local <- quote(as.Date(date, tz = "America/New_York"))
    for (by in c("week", "month", "quarter")) {
        days  <- seq(as.Date("2010-01-01"), by = by, length.out = 60)
        dates <- svt_time(days, "Europe/Paris")
        expect_no_warning(new <- svt_recipe(dates, 48, utc, 3, .skip_values = days[50]))
        expect_equal(svt_days(lubridate::with_tz(new, "Europe/Paris")), svt_days(days[c(49, 51, 52)]), info = by)
    }
    # The 2nd in UTC
    months <- seq(as.Date("2017-01-01"), by = "month", length.out = 60)
    dates  <- lubridate::with_tz(svt_time(months, "America/New_York", "20:00:00"), "UTC")
    expect_no_warning(new <- svt_recipe(dates, 48, local, 3, .skip_values = months[50] + 1))
    expect_equal(svt_days(new), svt_days(months[c(49, 51, 52)]))
})

test_that("hours of the past in another time zone do not stop an hourly series in UTC", {

    date <- seq(as.POSIXct("2024-05-01 00:00", tz = "UTC"), as.POSIXct("2024-05-13 07:00", tz = "UTC"), by = "hour")
    data <- dplyr::tibble(id = "a", date = date, value = sin(seq_along(date) / 4))
    last <- max(date)
    rows <- function(values) {
        new <- extend_timeseries(data, id, date, 12, .skip_values = values)
        as.numeric(new$date[is.na(new$value)] - last, units = "hours")
    }

    # 15:00 to 18:00 in Tokyo is 06:00 to 09:00 in UTC: two hours of the data and two after it
    down <- as.POSIXct(paste("2024-05-13", c("15:00", "16:00", "17:00", "18:00")), tz = "Asia/Tokyo")
    expect_no_warning(expect_equal(rows(down), 3:14))

    # Only hours of the data
    past <- as.POSIXct(paste("2024-05-13", c("08:00", "09:00")), tz = "Europe/Paris")
    expect_no_warning(expect_equal(rows(past), 1:12))

    fit <- fc_table(parsnip::fit(parsnip::set_engine(parsnip::linear_reg(), "lm"), value ~ date, data))
    cal <- fc_calibrate(fit, utils::tail(data, 24), quiet = TRUE)
    out <- fc_forecast(cal, h = 12, .skip_values = down)
    out <- out$.index[out$.key == "prediction"]
    expect_equal(as.numeric(out - last, units = "hours"), 3:14)
})

test_that("skipped hours between two rows do not stop a series in UTC", {

    # Every two hours, and a list of local hours of which every second one is no row
    rows <- function(by, last, values) {
        date <- seq(as.POSIXct(last, tz = "UTC"), by = paste0("-", by, " hours"), length.out = 60)
        data <- dplyr::tibble(id = "a", date = rev(date), value = seq_along(date))
        new  <- extend_timeseries(data, id, date, 4, .skip_values = values)
        as.numeric(new$date[is.na(new$value)] - max(date), units = "hours")
    }

    paris <- as.POSIXct(paste("2024-01-15", c("13:00", "14:00", "15:00", "16:00")), tz = "Europe/Paris")
    expect_no_warning(expect_equal(rows(2, "2024-01-15 10:00", paris), c(6, 8, 10, 12)))

    # 08:00 to 12:00 in Chicago is 14:00 to 18:00 in UTC, and only 16:00 is a row
    chicago <- as.POSIXct(paste("2024-01-15", c("08:00", "09:00", "10:00", "11:00", "12:00")), tz = "America/Chicago")
    expect_no_warning(expect_equal(rows(4, "2024-01-15 04:00", chicago), c(4, 8, 16, 20)))
})
