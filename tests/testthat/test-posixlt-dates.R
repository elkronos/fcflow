# strptime() gives POSIXlt dates, which tibbles keep. They give the results of
# the same dates as POSIXct.

lt_series <- function(from, by, n, tz = "UTC", id = c("a", "b")) {
    dates <- seq(as.POSIXct(from, tz = tz), by = by, length.out = n)
    purrr::map_dfr(id, function(i) tibble::tibble(id = i, date = dates, value = as.numeric(seq_len(n))))
}
lt_copy <- function(data) {
    data$date <- as.POSIXlt(data$date)
    data
}

test_that("extend_timeseries() continues POSIXlt dates as POSIXct dates", {

    text    <- c("2024-01-01", "2024-01-02", "2024-01-03", "2024-01-04", "2024-01-05")
    by_hand <- tibble::tibble(id = "a", value = 1:5, date = strptime(text, "%Y-%m-%d", tz = "UTC"))
    expect_s3_class(by_hand$date, "POSIXlt")
    future <- extend_timeseries(by_hand, id, date, 2)$date[6:7]
    expect_equal(future, as.POSIXct(c("2024-01-06", "2024-01-07"), tz = "UTC"))

    for (tz in c("UTC", "America/New_York")) {
        for (by in c("15 min", "hour", "day", "36 hour", "week", "month", "2 month")) {
            data <- lt_series("2021-07-01", by, 30, tz = tz)
            for (h in list(3, if (grepl("month", by)) "4 months" else "14 days")) {
                expect_equal(
                    extend_timeseries(lt_copy(data), id, date, h),
                    extend_timeseries(data, id, date, h),
                    info = paste(tz, by, h)
                )
            }
        }
    }
})

test_that("the period of POSIXlt dates is that of POSIXct dates", {

    data <- lt_series("2020-07-01", "month", 36, id = "a")
    expect_equal(suppressMessages(parse_period_from_index(lt_copy(data)["date"], "auto")), 12)
    expect_equal(parse_index_from_data(lt_copy(data)), parse_index_from_data(data))

    # A period is missing in the training data
    set.seed(1)
    data <- lt_series("2021-07-01", "day", 60, id = "a")[-c(20, 21), ] %>%
        dplyr::mutate(value = value + stats::rnorm(58))
    expect_warning(
        suppressMessages(
            parsnip::fit_xy(
                exp_smoothing() %>% parsnip::set_engine("ets"),
                x = lt_copy(data)["date"], y = data$value
            )
        ),
        class = "fc_skipped_periods"
    )
})

test_that("models forecast and refit with POSIXlt dates", {

    set.seed(1)
    data  <- lt_series("2020-01-01", "2 month", 40, tz = "America/New_York", id = "a") %>%
        dplyr::mutate(value = value + 5 * sin(value) + stats::rnorm(40, sd = 0.2)) %>%
        dplyr::select(-id)
    specs <- list(
        snaive = naive_reg() %>% parsnip::set_engine("snaive"),
        arima  = arima_reg(non_seasonal_ar = 1) %>% parsnip::set_engine("arima")
    )
    run <- function(spec, data) {
        train <- data[1:34, ]
        test  <- data[35:40, ]
        withr::with_seed(1, suppressMessages({
            wflw <- workflows::workflow() %>%
                workflows::add_recipe(recipes::recipe(value ~ date, train)) %>%
                workflows::add_model(spec) %>%
                parsnip::fit(train)
            cal  <- fc_table(wflw) %>% fc_calibrate(test)
            # The rows continue the training data, so nothing warns
            expect_no_warning(fc_forecast(cal, new_data = test), class = "fc_forecast_dates")
            # `h` starts after the test rows, which the models skip
            suppressWarnings(list(
                cal    = as.data.frame(cal$.calibration_data[[1]]),
                test   = as.data.frame(fc_forecast(cal, new_data = test, actual_data = data)),
                h      = as.data.frame(fc_forecast(cal, h = 3, actual_data = data)),
                text   = as.data.frame(fc_forecast(cal, h = "1 year", actual_data = data)),
                refit  = as.data.frame(fc_forecast(fc_refit(cal, data), h = 3, actual_data = data))
            ), classes = "fc_forecast_dates")
        }))
    }
    for (nm in names(specs)) {
        expect_equal(run(specs[[nm]], lt_copy(data)), run(specs[[nm]], data), info = nm)
    }

    # A model that was fitted with POSIXct dates and a formula
    fit  <- suppressMessages(parsnip::fit(specs$snaive, value ~ date, data[1:34, ]))
    with <- function(copy) {
        suppressMessages({
            cal <- fc_table(fit) %>% fc_calibrate(copy(data[35:40, ]))
            as.data.frame(fc_forecast(fc_refit(cal, copy(data)), h = 2, actual_data = copy(data)))
        })
    }
    expect_equal(with(lt_copy), with(identity))
})

test_that("nested forecasts take POSIXlt dates", {

    data <- lt_series("2021-07-01", "day", 40)
    run  <- function(data) {
        nested <- extend_timeseries(data, id, date, 4) %>%
            nest_timeseries(id, 4) %>%
            split_nested_timeseries(4)
        wflw <- workflows::workflow() %>%
            workflows::add_recipe(
                recipes::recipe(value ~ date, extract_nested_train_split(nested)) %>%
                    recipes::step_mutate(t = as.numeric(date)) %>%
                    recipes::step_rm(date)
            ) %>%
            workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm"))
        suppressWarnings(suppressMessages(
            fc_nested_fit(nested, wflw, control = control_nested_fit(verbose = FALSE)) %>%
                fc_nested_refit(control = control_nested_refit(verbose = FALSE)) %>%
                fc_nested_forecast(control = control_nested_forecast(verbose = FALSE))
        ))
    }
    fcast  <- run(lt_copy(data))
    future <- fcast[fcast$.key == "prediction" & fcast$id == "a", ]
    expect_equal(future$.index, as.POSIXct("2021-08-10", tz = "UTC") + 86400 * 0:3)
    expect_equal(future$.value, 41:44)

    # Without rows added, and in reversed order
    nest <- function(data) suppressWarnings(nest_timeseries(data[80:1, ], id, 4)) %>% split_nested_timeseries(4)
    expect_equal(nest(lt_copy(data)), nest(data))
})

test_that("a table that was calibrated with POSIXlt dates by an older version forecasts `h`", {

    data <- lt_series("2020-01-01", "2 month", 40, id = "a")
    fit  <- parsnip::fit(naive_reg() %>% parsnip::set_engine("naive"), value ~ date, data[1:22, ])
    for (rows in list(23:40, 38:40)) {
        cal  <- fc_table(fit) %>% fc_calibrate(data[rows, ])
        old  <- cal
        old$.calibration_data[[1]] <- lt_copy(old$.calibration_data[[1]])
        dates <- function(cal) fc_forecast(cal, h = 3, actual_data = data[data$date > max(data$date), ])$.index
        expect_equal(dates(old), dates(cal))
        expect_equal(dates(old), seq(as.POSIXct("2026-09-01", tz = "UTC"), by = "2 month", length.out = 3))
    }
})

test_that("in-sample calibration finds the training rows of a recipe made with POSIXlt dates", {

    set.seed(1)
    data    <- lt_series("2020-01-15", "month", 30) %>% dplyr::mutate(value = 50 + value + stats::rnorm(60))
    recipes <- list(
        log    = function(rec) recipes::step_log(rec, value),
        month  = function(rec) recipes::step_mutate(rec, date = lubridate::floor_date(as.POSIXct(date), "month")),
        rename = function(rec) recipes::step_rename(rec, day = date)
    )
    calibrate <- function(change, id, train, new_data) {
        spec <- if (is.null(id)) naive_reg() else naive_reg(id = "id")
        wflw <- workflows::workflow() %>%
            workflows::add_recipe(change(recipes::recipe(value ~ ., train))) %>%
            workflows::add_model(spec %>% parsnip::set_engine("naive"))
        suppressWarnings(suppressMessages(fc_table(parsnip::fit(wflw, train)) %>% fc_calibrate(new_data, id = id)))
    }
    for (nm in names(recipes)) {
        for (id in list(NULL, "id")) {
            train    <- if (is.null(id)) data[data$id == "a", c("date", "value")] else data
            expected <- calibrate(recipes[[nm]], id, train, train)
            expect_equal(expected$.type, "Fitted")
            for (new_data in list(train, lt_copy(train))) {
                cal <- calibrate(recipes[[nm]], id, lt_copy(train), new_data)
                expect_equal(cal$.type, "Fitted", info = nm)
                expect_equal(cal$.calibration_data, expected$.calibration_data, info = nm)
            }
        }
    }
})
