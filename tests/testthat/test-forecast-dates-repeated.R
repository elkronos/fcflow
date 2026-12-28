# The warning of single-series models that forecast by position, when the dates
# stored in the model repeat

fr_tbl   <- tibble::tibble(date = as.Date("2024-01-01") + 0:99, value = 100 + 10 * sin(1:100) + (1:100) / 5)
# The training data ends on 2024-03-20, within a month
fr_train <- fr_tbl[1:80, ]
fr_test  <- fr_tbl[81:100, ]

fr_specs <- list(
    naive  = naive_reg() %>% parsnip::set_engine("naive"),
    snaive = naive_reg(seasonal_period = 7) %>% parsnip::set_engine("snaive"),
    window = window_reg(window_size = 7) %>%
        parsnip::set_engine("window_function", window_function = ~ tail(.x, 2)),
    arima  = arima_reg(seasonal_period = 1, non_seasonal_differences = 1) %>% parsnip::set_engine("arima")
)
fr_month <- function(data) {
    recipes::recipe(value ~ date, data) %>%
        recipes::step_mutate(date = lubridate::floor_date(date, "month"))
}
fr_fit <- function(rec, spec, data = fr_train) {
    suppressWarnings(suppressMessages(
        workflows::workflow() %>%
            workflows::add_recipe(rec) %>%
            workflows::add_model(spec) %>%
            parsnip::fit(data)
    ))
}
# The text of the warnings about dates, "" without one
fr_warning <- function(expr) {
    text <- ""
    withCallingHandlers(expr, warning = function(w) {
        if (inherits(w, "fc_forecast_dates")) text <<- paste0(text, conditionMessage(w))
        invokeRestart("muffleWarning")
    }, message = function(m) invokeRestart("muffleMessage"))
    text
}
fr_forecast <- function(fit, new_data) fr_warning(fc_forecast(fc_table(fit), new_data = new_data))

test_that("training rows in new_data are counted when a recipe repeats the dates", {

    recs <- list(
        month   = fr_month(fr_train),
        week    = recipes::recipe(value ~ date, fr_train) %>%
            recipes::step_mutate(date = lubridate::floor_date(date, "week")),
        derived = recipes::recipe(value ~ date, fr_train) %>%
            recipes::step_mutate(month = lubridate::floor_date(date, "month")) %>%
            recipes::step_rm(date)
    )
    for (rec in names(recs)) for (spec in names(fr_specs)) {
        info <- paste(rec, spec)
        fit  <- fr_fit(recs[[rec]], fr_specs[[spec]])
        expect_match(fr_forecast(fit, fr_tbl), "80 of 100 rows are on or before the last training date", info = info)
        expect_match(fr_forecast(fit, fr_tbl), "(2024-03-20)", fixed = TRUE, info = info)
        expect_match(fr_warning(fc_calibrate(fc_table(fit), fr_tbl)), "80 of 100 rows", info = info)
        # All rows of the last month, before and after the last training date
        expect_match(fr_forecast(fit, fr_tbl[76:91, ]), "5 of 16 rows", info = info)
        # New rows in the month of the last training row
        expect_identical(fr_forecast(fit, fr_test), "", info = info)
        expect_identical(fr_warning(fc_calibrate(fc_table(fit), fr_test)), "", info = info)
        # Fitted values
        expect_identical(fr_warning(cal <- fc_calibrate(fc_table(fit), fr_train)), "", info = info)
        expect_identical(cal$.type, "Fitted", info = info)
    }
})

test_that("the order and the gaps of the rows are checked when a recipe repeats the dates", {

    fits <- lapply(fr_specs, function(spec) fr_fit(fr_month(fr_train), spec))

    expect_match(fr_forecast(fits$arima, fr_test[20:1, ]), "not in date order")
    expect_match(fr_forecast(fits$arima, fr_test[16:20, ]), "skip periods")
    # A window model sorts the rows by month, and keeps the order within a month
    expect_match(fr_forecast(fits$window, fr_test[20:1, ]), "same date after preprocessing are not in date order")
    expect_identical(fr_forecast(fits$window, fr_test[c(12:20, 1:11), ]), "")
    expect_match(fr_forecast(fits$window, fr_test[16:20, ]), "skip periods")
    expect_identical(fr_forecast(fits$naive, fr_test[20:1, ]), "")
})

test_that("training rows in new_data are counted when the data repeats a date", {

    train <- fr_train
    train$date[40] <- train$date[39]
    all_rows <- rbind(train, fr_test)
    for (spec in names(fr_specs)) {
        fits <- list(
            suppressWarnings(suppressMessages(parsnip::fit(fr_specs[[spec]], value ~ date, train))),
            fr_fit(recipes::recipe(value ~ date, train), fr_specs[[spec]], train)
        )
        for (fit in fits) {
            # The row with the last date can be old or new
            expect_match(fr_forecast(fit, all_rows), "At least 79 of 100 rows", info = spec)
            expect_match(fr_forecast(fit, all_rows), "(2024-03-20)", fixed = TRUE, info = spec)
            expect_match(fr_forecast(fit, fr_tbl[79:90, ]), "At least 1 of 12 rows", info = spec)
            expect_identical(fr_forecast(fit, fr_tbl[80:90, ]), "", info = spec)
            expect_identical(fr_forecast(fit, fr_test), "", info = spec)
            expect_identical(fr_warning(fc_calibrate(fc_table(fit), train)), "", info = spec)
        }
    }

    # One date only: no spacing to compare gaps with
    train$date <- train$date[80]
    fit <- fr_fit(recipes::recipe(value ~ date, train), fr_specs$arima, train)
    expect_identical(fr_forecast(fit, fr_test), "")
})

test_that("new rows can repeat dates when the training rows do", {

    # Two readings a day, and one repeated date in each part
    data <- list(
        half = as.Date("2024-01-01") + rep(0:49, each = 2),
        once = as.Date("2024-01-01") + c(0:39, 39:88, 88:97)
    )
    for (name in names(data)) {
        tbl  <- tibble::tibble(date = data[[name]], value = fr_tbl$value + rep(c(-10, 10), 50))
        # The second split is between the two readings of a day
        for (n_train in c(80, 75)) for (spec in names(fr_specs)) {
            info  <- paste(name, n_train, spec)
            train <- tbl[seq_len(n_train), ]
            test  <- tbl[-seq_len(n_train), ]
            fits  <- list(
                suppressWarnings(suppressMessages(parsnip::fit(fr_specs[[spec]], value ~ date, train))),
                fr_fit(recipes::recipe(value ~ date, train), fr_specs[[spec]], train),
                fr_fit(fr_month(train), fr_specs[[spec]], train)
            )
            for (fit in fits) {
                expect_identical(fr_forecast(fit, test), "", info = info)
                expect_identical(fr_warning(fc_calibrate(fc_table(fit), test)), "", info = info)
                expect_match(fr_forecast(fit, tbl), "At least 7[0-9] of 100 rows", info = info)
                if (spec == "arima") {
                    text <- fr_forecast(fit, test[nrow(test):1, ])
                    expect_match(text, "The rows are not in date order.", fixed = TRUE, info = info)
                }
            }
        }
    }

    # Unique training dates: a repeat puts the later rows one period off
    fit <- fr_fit(recipes::recipe(value ~ date, fr_train), fr_specs$arima)
    expect_match(fr_forecast(fit, fr_test[c(1:5, 5:10), ]), "or dates repeat")
})

test_that("the count is a minimum when the training dates before the recipe are not known", {

    # The recipe holds other rows than the model was trained on
    for (spec in names(fr_specs)) {
        fit <- fr_fit(fr_month(fr_tbl), fr_specs[[spec]])
        # 60 rows are in earlier months, and 20 in the last one
        text <- fr_forecast(fit, fr_tbl)
        expect_match(text, "At least 60 of 100 rows are on or before the last training date", info = spec)
        expect_match(text, "(2024-03-01 after preprocessing)", fixed = TRUE, info = spec)
        expect_identical(fr_forecast(fit, fr_test), "", info = spec)
        # Rows of the last month can be old or new
        expect_identical(fr_forecast(fit, fr_tbl[76:91, ]), "", info = spec)
    }
    fit <- fr_fit(fr_month(fr_tbl), fr_specs$arima)
    expect_match(fr_forecast(fit, fr_test[20:1, ]), "not in date order")

    # Dates that only the training data got cannot be compared with those of new rows
    rec <- recipes::recipe(value ~ date, fr_train) %>%
        recipes::step_mutate(date = lubridate::ceiling_date(date, "month"), skip = TRUE)
    expect_identical(fr_forecast(fr_fit(rec, fr_specs$arima), fr_test), "")

    # A refit keeps the recipe with the first data
    refit <- suppressWarnings(suppressMessages(fc_refit(fc_table(fr_fit(fr_month(fr_train), fr_specs$arima)), fr_tbl)))
    later <- tibble::tibble(date = max(fr_tbl$date) + 1:10, value = 1)
    expect_match(fr_warning(fc_forecast(refit, new_data = fr_tbl)), "At least 91 of 100")
    expect_identical(fr_warning(fc_forecast(refit, new_data = later)), "")
})

test_that("the dates that a formula changes are compared with those of the model", {

    for (spec in names(fr_specs)) {
        fit <- function(form) suppressWarnings(suppressMessages(parsnip::fit(fr_specs[[spec]], form, fr_train)))
        # The training dates before the formula are not stored
        floored <- fit(value ~ lubridate::floor_date(date, "month"))
        expect_match(fr_forecast(floored, fr_tbl), "At least 60 of 100 rows", info = spec)
        expect_identical(fr_forecast(floored, fr_test), "", info = spec)
        # The last date is 2024-04-01, after the first new rows
        raised <- fit(value ~ lubridate::ceiling_date(date, "month"))
        expect_match(fr_forecast(raised, fr_tbl), "At least 60 of 100 rows", info = spec)
        expect_identical(fr_forecast(raised, fr_test), "", info = spec)
    }
})

test_that("a calibrated table without new_data compares the changed calibration dates", {

    # The calibration data has the dates after the recipe
    changes <- list(
        month = function(date) lubridate::floor_date(date, "month"),
        week  = function(date) lubridate::floor_date(date, "week"),
        # A second run of the recipe changes these dates again
        end   = function(date) lubridate::ceiling_date(date, "week", change_on_boundary = TRUE),
        shift = function(date) lubridate::floor_date(date, "week") - 7
    )
    for (name in names(changes)) for (spec in names(fr_specs)) {
        info   <- paste(name, spec)
        change <- changes[[name]]
        rec    <- recipes::recipe(value ~ date, fr_train) %>%
            recipes::step_mutate(date = (!!change)(date))
        tbl  <- fc_table(fr_fit(rec, fr_specs[[spec]]))
        cal  <- function(data) suppressWarnings(suppressMessages(fc_calibrate(tbl, data)))
        test <- cal(fr_test)
        expect_identical(fr_warning(fc_forecast(test)), "", info = info)
        expect_identical(fr_warning(fc_forecast(test, actual_data = fr_tbl)), "", info = info)

        n    <- sum(change(fr_tbl$date) < max(change(fr_train$date)))
        text <- paste("At least", n, "of 100 rows")
        expect_match(fr_warning(fc_forecast(cal(fr_tbl))), text, info = info)
        # Fitted values: the forecast of the training rows has the wrong dates
        text <- paste("At least", n, "of 80 rows")
        expect_match(fr_warning(fc_forecast(cal(fr_train))), text, info = info)
    }

    # `h` continues the changed dates: one row is filled up to 2024-03-10, and the
    # forecast for 2024-03-17 is not before the training data, which ends on 2024-03-20
    rec <- recipes::recipe(value ~ date, fr_train) %>%
        recipes::step_mutate(date = lubridate::floor_date(date, "week") - 7)
    cal <- suppressWarnings(suppressMessages(fc_calibrate(fc_table(fr_fit(rec, fr_specs$arima)), fr_test[1, ])))
    expect_identical(fr_warning(fc_forecast(cal, h = 1)), "")
    # Two months after the last training month
    cal <- suppressWarnings(suppressMessages(fc_calibrate(fc_table(fr_fit(fr_month(fr_train), fr_specs$arima)), fr_test[c(1, 20), ])))
    expect_match(fr_warning(fc_forecast(cal, h = 1)), "The dates skip periods after the training data")

    # The calibration data has the month when the recipe derives it and removes the date
    rec <- recipes::recipe(value ~ date, fr_train) %>%
        recipes::step_mutate(month = lubridate::floor_date(date, "month")) %>%
        recipes::step_rm(date)
    tbl <- fc_table(fr_fit(rec, fr_specs$arima))
    cal <- function(data) suppressWarnings(suppressMessages(fc_calibrate(tbl, data)))
    expect_identical(fr_warning(fc_forecast(cal(fr_test))), "")
    expect_match(fr_warning(fc_forecast(cal(fr_tbl))), "At least 60 of 100 rows")
})

test_that("a date derived from one of several date columns is not compared with another", {

    tbl <- tibble::tibble(updated = as.Date("2024-06-01") - (0:99) %% 7, fr_tbl)
    rec <- recipes::recipe(value ~ ., tbl[1:80, ]) %>%
        recipes::step_mutate(month = lubridate::floor_date(date, "month")) %>%
        recipes::step_rm(date, updated)
    for (spec in names(fr_specs)) {
        fit <- fr_fit(rec, fr_specs[[spec]], tbl[1:80, ])
        expect_identical(fr_forecast(fit, tbl[81:100, ]), "", info = spec)
        expect_match(fr_forecast(fit, tbl), "At least 60 of 100 rows", info = spec)
    }
})

test_that("a missing date that the formula replaces does not stop the forecast", {

    form <- value ~ dplyr::coalesce(lubridate::floor_date(date, "month"), as.Date("2024-03-01"))
    test <- fr_test
    test$date[3] <- NA
    for (spec in names(fr_specs)) {
        fit <- suppressWarnings(suppressMessages(parsnip::fit(fr_specs[[spec]], form, fr_train)))
        expect_identical(fr_forecast(fit, test), "", info = spec)
    }
})
