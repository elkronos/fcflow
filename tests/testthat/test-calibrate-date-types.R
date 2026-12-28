# Models of dates calibrated on date-times of the same days, and the other way round

dt_m750  <- timetk::m4_monthly %>% dplyr::filter(id == "M750") %>% dplyr::select(date, value)
dt_train <- utils::head(dt_m750, 270)
dt_test  <- utils::tail(dt_m750, 36)

# The start of each day in a time zone, and in UTC but shown in another one
local_start <- function(data, tz) dplyr::mutate(data, date = as.POSIXct(format(date), tz = tz))
utc_start   <- function(data, tz) {
    dplyr::mutate(data, date = as.POSIXct(as.numeric(date) * 86400, origin = "1970-01-01", tz = tz))
}
dt_forms <- list(
    utc     = function(d) local_start(d, "UTC"),
    west    = function(d) local_start(d, "America/New_York"),
    east    = function(d) local_start(d, "Pacific/Auckland"),
    shown_w = function(d) utc_start(d, "America/New_York"),
    shown_e = function(d) utc_start(d, "Europe/London")
)
dt_fit <- function(spec, data) suppressMessages(fit(spec, value ~ date, data = data))
dt_cal <- function(fit, data) {
    tbl <- fc_calibrate(fc_table(fit), data)
    list(type = tbl$.type, data = tbl$.calibration_data[[1]])
}
dt_specs <- list(
    arima  = arima_reg(non_seasonal_ar = 1, non_seasonal_differences = 1) %>% set_engine("arima"),
    snaive = naive_reg(seasonal_period = 12) %>% set_engine("snaive")
)

test_that("the same days as date-times are in-sample, in every time zone", {
    for (spec in dt_specs) {
        by_date <- dt_cal(dt_fit(spec, dt_train), dt_train)
        for (nm in names(dt_forms)) {
            times <- dt_forms[[nm]](dt_train)
            cal   <- dt_cal(dt_fit(spec, dt_train), times)
            expect_equal(cal$type, "Fitted", info = nm)
            expect_equal(cal$data[-1], by_date$data[-1], info = nm)
            expect_equal(cal$data$date, times$date, info = nm)

            back <- dt_cal(dt_fit(spec, times), dt_train)
            expect_equal(back$type, "Fitted", info = nm)
            expect_equal(back$data[-1], by_date$data[-1], info = nm)
        }
    }
})

test_that("a panel, a workflow and a changed series are handled as with dates", {
    panel <- timetk::m4_monthly %>%
        dplyr::filter(id %in% c("M1", "M2")) %>%
        dplyr::mutate(id = as.character(id))
    fit  <- naive_reg(id = "id", seasonal_period = 12) %>% set_engine("snaive") %>% fit(value ~ date + id, panel)
    wf   <- workflows::workflow() %>%
        workflows::add_recipe(recipes::recipe(value ~ date, dt_train) %>% recipes::step_log(value)) %>%
        workflows::add_model(dt_specs$arima) %>%
        fit(dt_train)
    for (form in dt_forms[1:3]) {
        cal <- dt_cal(fit, form(panel))
        expect_equal(cal$type, "Fitted")
        expect_equal(cal$data[-1], dt_cal(fit, panel)$data[-1])
        cal <- dt_cal(wf, form(dt_train))
        expect_equal(cal$type, "Fitted")
        expect_equal(cal$data[-1], dt_cal(wf, dt_train)$data[-1])
    }
    expect_warning(
        dt_cal(dt_fit(dt_specs$arima, dt_train), dt_forms$west(dplyr::mutate(dt_train, value = value + 1))),
        class = "fc_other_actuals"
    )
})

test_that("overlaps and gaps are reported for date-times as for dates", {
    fit <- dt_fit(dt_specs$arima, dt_train)
    for (nm in names(dt_forms)) {
        form <- dt_forms[[nm]]
        expect_no_warning(dt_cal(fit, form(dt_test)))
        expect_warning(dt_cal(fit, form(utils::tail(dt_m750, 60))), "24 of 60 rows", class = "fc_forecast_dates")
        expect_warning(dt_cal(fit, form(utils::tail(dt_test, 10))), "skip periods", class = "fc_forecast_dates")

        refit <- suppressMessages(fc_refit(fc_table(fit), dt_train))
        expect_warning(fc_calibrate(refit, form(dt_train)), "270 of 270 rows")
        expect_no_warning(fc_calibrate(refit, form(dt_test)))
    }
})

test_that("times within a day are not the training date of that day", {
    daily <- tibble::tibble(date = as.Date("2024-01-01") + 0:59, value = 50 + sin(0:59))
    noon  <- dplyr::mutate(daily, date = as.POSIXct(paste(date, "12:00"), tz = "UTC"))
    fit   <- dt_fit(naive_reg() %>% set_engine("naive"), daily)
    expect_equal(suppressWarnings(dt_cal(fit, noon))$type, "Test")
    expect_equal(match_dates(noon$date[1:2], daily$date), c(NA_integer_, NA_integer_))
})

test_that("days on which the clocks skip midnight match their date", {
    days  <- as.Date("2018-10-01") + 0:59
    times <- lubridate::floor_date(as.POSIXct(paste(days, "12:00"), tz = "America/Sao_Paulo"), "day")
    expect_equal(times_as_dates(times), days)
    expect_equal(as.numeric(dates_like(days, times)), as.numeric(times))
    expect_equal(times_as_dates(c(times[1], NA)), c(days[1], NA))
})

test_that("SNAIVE places date-times by their day", {
    daily <- tibble::tibble(date = as.Date("2024-01-01") + 0:69, value = rep(1:7, 10))
    fit   <- dt_fit(naive_reg(seasonal_period = 7) %>% set_engine("snaive"), daily[1:56, ])
    for (tz in c("UTC", "Pacific/Auckland", "Pacific/Honolulu")) {
        expect_equal(predict(fit, local_start(daily[57:70, ], tz))$.pred, daily$value[57:70])
    }
})

test_that("SNAIVE ignores the time of day of daily date-times", {
    daily <- tidyr::expand_grid(id = c("A", "B"), date = as.Date("2024-01-01") + 0:69) %>%
        dplyr::mutate(value = rep(1:7, 20))
    one   <- dplyr::filter(daily, id == "A") %>% dplyr::select(-id)
    train <- daily$date < as.Date("2024-02-26")
    at    <- function(data, hour, tz) dplyr::mutate(data, date = as.POSIXct(paste(date, hour), tz = tz))
    spec  <- naive_reg(seasonal_period = 7) %>% set_engine("snaive")
    panel <- naive_reg(id = "id", seasonal_period = 7) %>% set_engine("snaive")
    fit_1 <- dt_fit(spec, one[1:56, ])
    fit_2 <- suppressMessages(fit(panel, value ~ date + id, daily[train, ]))
    for (tz in c("UTC", "Europe/Berlin", "Asia/Tokyo", "America/New_York")) {
        for (hour in c("00:00", "08:00", "12:00", "15:00", "23:00")) {
            info <- paste(tz, hour)
            expect_equal(predict(fit_1, at(one[57:70, ], hour, tz))$.pred, one$value[57:70], info = info)
            expect_equal(predict(fit_2, at(daily[!train, ], hour, tz))$.pred, daily$value[!train], info = info)
            # A model of date-times with new dates
            back <- dt_fit(spec, at(one[1:56, ], hour, tz))
            expect_equal(predict(back, one[57:70, ])$.pred, one$value[57:70], info = info)
        }
    }
})

test_that("SNAIVE keeps the hours of an hourly model for new dates", {
    hourly <- tibble::tibble(date = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:239, value = rep(0:23, 10))
    fit    <- dt_fit(naive_reg(seasonal_period = 24) %>% set_engine("snaive"), hourly[1:235, ])
    days   <- tibble::tibble(date = as.Date("2024-01-11") + 0:2)
    expect_equal(predict(fit, days)$.pred, c(0, 0, 0))
})

test_that("a short test set of date-times is filled up with the training dates", {
    # Friday and Monday: the training data shows the daily step
    days  <- as.Date("2024-01-01") + 0:62
    days  <- days[!format(days, "%u") %in% c("6", "7")]
    daily <- tibble::tibble(date = days, value = 50 + sin(seq_along(days)))
    fit   <- dt_fit(dt_specs$arima, daily[1:40, ])
    ahead <- function(form) {
        cal <- suppressWarnings(fc_calibrate(fc_table(fit), form(daily[41, ])))
        fc_forecast(cal, h = 3, conf_interval = NULL)$.index
    }
    expected <- as.numeric(ahead(identity))
    for (tz in c("UTC", "America/New_York")) {
        out <- suppressMessages(ahead(function(d) local_start(d, tz)))
        expect_equal(format(out), format(as.Date(expected)))
    }
})
