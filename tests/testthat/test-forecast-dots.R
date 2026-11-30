# Arguments in ... of fc_forecast(), fc_calibrate() and the functions that
# calibrate new_data
#
# fc_forecast() passes the timetk::future_frame() arguments in ... to the new
# data that `h` builds and warns about every other argument. fc_calibrate()
# uses no argument in ... and warns about each one. fc_accuracy(),
# fc_residuals() and fc_residuals_test() pass `id` (and fc_residuals_test()
# also `quiet`) to fc_calibrate() when they calibrate new_data, and warn
# under their own name about every other argument.

fdots_data <- tibble::tibble(
    date  = seq(as.Date("2020-01-01"), by = "month", length.out = 36),
    value = round(100 + 1:36 + 3 * sin(1:36), 2)
)
fdots_train <- fdots_data[1:30, ]
fdots_test  <- fdots_data[31:36, ]

fdots_fit_lm <- function() {
    parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ as.numeric(date), data = fdots_train)
}

fdots_table <- function() {
    wflw <- workflows::workflow() %>%
        workflows::add_recipe(
            recipes::recipe(value ~ date, data = fdots_train) %>%
                recipes::step_mutate(t = as.numeric(date)) %>%
                recipes::step_rm(date)
        ) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        parsnip::fit(fdots_train)
    fit_naive <- naive_reg() %>%
        parsnip::set_engine("naive") %>%
        parsnip::fit(value ~ date, data = fdots_train)
    fc_table(fdots_fit_lm(), wflw, fit_naive)
}

# Count the warnings of class fc_unused_dots and return the value
fdots_count <- function(expr) {
    n <- 0L
    value <- withCallingHandlers(expr, fc_unused_dots = function(w) {
        n <<- n + 1L
        invokeRestart("muffleWarning")
    })
    list(value = value, n = n)
}

test_that("P3-1: fc_forecast() passes future_frame() arguments in ... to the h path", {

    tbl <- fc_calibrate(fdots_table(), new_data = fdots_test)

    # The calibration data ends in 2022-12; skip the second future month
    skip_date <- as.Date("2023-02-01")
    dates     <- as.Date(c("2023-01-01", "2023-03-01", "2023-04-01"))

    expect_no_warning(fc <- fc_forecast(tbl, h = 3, .skip_values = skip_date))

    pred <- fc[fc$.key == "prediction", ]
    expect_equal(nrow(pred), 3 * nrow(tbl))
    for (id in tbl$.model_id) {
        expect_equal(pred$.index[pred$.model_id == id], dates, info = id)
    }

    # The same values as a forecast of new data with those dates
    fc_new <- fc_forecast(tbl, new_data = tibble::tibble(date = dates))
    expect_equal(pred$.value, fc_new$.value[fc_new$.key == "prediction"])
    expect_equal(pred$.conf_lo, fc_new$.conf_lo[fc_new$.key == "prediction"])
})

test_that("P3-1: an uncalibrated table extends actual_data with the future_frame() arguments", {

    tbl <- fdots_table()

    skip_date <- as.Date("2023-02-01")
    expect_no_warning(
        fc <- fc_forecast(tbl, h = 3, actual_data = fdots_data, .skip_values = skip_date)
    )

    pred <- fc[fc$.key == "prediction", ]
    expect_equal(nrow(pred), 3 * nrow(tbl))
    expect_false(skip_date %in% pred$.index)
    expect_equal(sort(unique(pred$.index)), as.Date(c("2023-01-01", "2023-03-01", "2023-04-01")))
    expect_equal(sum(fc$.key == "actual"), nrow(fdots_data))
})

test_that("P3-1: fc_forecast() warns about arguments in ... that it does not use", {

    tbl <- fc_calibrate(fdots_table(), new_data = fdots_test)
    expected <- fc_forecast(tbl, h = 3)

    # A misspelled argument
    expect_warning(
        got <- fc_forecast(tbl, h = 3, conf_level = 0.8),
        regexp = "conf_level",
        class  = "fc_unused_dots"
    )
    expect_equal(got, expected)

    # Arguments that fc_forecast() sets itself: `h` gives the length
    expect_warning(
        got <- fc_forecast(tbl, h = 3, .length_out = 12, .bind_data = TRUE),
        regexp = "\\.length_out.*\\.bind_data",
        class  = "fc_unused_dots"
    )
    expect_equal(got, expected)

    # A future_frame() argument without `h`
    expected_new <- fc_forecast(tbl, new_data = fdots_test)
    expect_warning(
        got <- fc_forecast(tbl, new_data = fdots_test, .skip_values = as.Date("2023-02-01")),
        regexp = "\\.skip_values",
        class  = "fc_unused_dots"
    )
    expect_equal(got, expected_new)

    # An unnamed argument
    expect_warning(
        got <- fc_forecast(tbl, NULL, 3, NULL, 0.95, FALSE, "conformal_default", FALSE, FALSE, "extra"),
        regexp = "\\.\\.1",
        class  = "fc_unused_dots"
    )
    expect_equal(got, expected)

    # The warning names what ... is for
    w <- tryCatch(fc_forecast(tbl, h = 3, conf_level = 0.8), warning = function(w) w)
    expect_match(conditionMessage(w), "future_frame")
    expect_match(conditionMessage(w), ".skip_values", fixed = TRUE)

    # One warning per call, whatever the number of models
    res <- fdots_count(fc_forecast(tbl, h = 3, conf_level = 0.8, foo = 1))
    expect_equal(res$n, 1L)
})

test_that("P3-1: fc_forecast() does not use .date_var in ..., also given as a bare name", {

    tbl <- fc_calibrate(fdots_table(), new_data = fdots_test)
    expected <- fc_forecast(tbl, h = 3)

    # future_frame() finds the date column itself. A bare column name would
    # be evaluated (`date` is base::date) before it reached future_frame().
    expect_warning(
        got <- fc_forecast(tbl, h = 3, .date_var = date),
        regexp = "\\.date_var",
        class  = "fc_unused_dots"
    )
    expect_equal(got, expected)

    expect_warning(
        got <- fc_forecast(tbl, h = 3, .date_var = "date"),
        regexp = "\\.date_var",
        class  = "fc_unused_dots"
    )
    expect_equal(got, expected)

    # The warning does not list it among the future_frame() arguments
    w <- tryCatch(fc_forecast(tbl, h = 3, .date_var = "date"), warning = function(w) w)
    expect_false(grepl(".date_var", sub(".*passes", "", conditionMessage(w)), fixed = TRUE))
})

test_that("P3-1: fc_calibrate() warns about arguments in ... and ignores them", {

    tbl <- fdots_table()
    expected <- fc_calibrate(tbl, new_data = fdots_test)

    expect_warning(
        got <- fc_calibrate(tbl, new_data = fdots_test, conf_interval = 0.8),
        regexp = "conf_interval",
        class  = "fc_unused_dots"
    )
    expect_equal(got, expected)

    # A fitted model goes through the table method once: one warning
    res <- fdots_count(suppressMessages(
        fc_calibrate(fdots_fit_lm(), fdots_test, NULL, TRUE, foo = 1, 2)
    ))
    expect_equal(res$n, 1L)
    expect_s3_class(res$value, "fc_tbl")

    w <- tryCatch(
        suppressMessages(fc_calibrate(fdots_fit_lm(), fdots_test, NULL, TRUE, foo = 1, 2)),
        warning = function(w) w
    )
    expect_match(conditionMessage(w), "foo")
    expect_match(conditionMessage(w), "..2", fixed = TRUE)

    # No warning without arguments in ...
    expect_no_warning(fc_calibrate(tbl, new_data = fdots_test))
})

test_that("Unused arguments in ... warn without being evaluated", {

    # A bare name that does not evaluate (here, no such object) only gives the
    # warning: the call reads the names in ... and evaluates the arguments it
    # uses only
    expect_false(exists("fdots_not_defined"))

    tbl <- fdots_table()
    cal <- fc_calibrate(tbl, new_data = fdots_test)

    expect_warning(
        got <- fc_calibrate(tbl, fdots_test, foo = fdots_not_defined),
        regexp = "foo",
        class  = "fc_unused_dots"
    )
    expect_equal(got, cal)

    expected <- fc_forecast(cal, new_data = fdots_test)
    expect_warning(
        got <- fc_forecast(cal, new_data = fdots_test, foo = fdots_not_defined),
        regexp = "foo",
        class  = "fc_unused_dots"
    )
    expect_equal(got, expected)

    # With `h`: the future_frame() argument is used, the other one is not
    skip_date <- as.Date("2023-02-01")
    expected <- fc_forecast(cal, h = 3, .skip_values = skip_date)
    expect_warning(
        got <- fc_forecast(cal, h = 3, .skip_values = skip_date, id = fdots_not_defined),
        regexp = "`id`",
        class  = "fc_unused_dots"
    )
    expect_equal(got, expected)

    # fc_accuracy() and fc_residuals() check their own ... The naive
    # forecast is constant, so leave out rsq(), which warns about that.
    metrics  <- yardstick::metric_set(yardstick::mae, yardstick::rmse)
    expected <- fc_accuracy(cal, metric_set = metrics)
    expect_warning(
        got <- fc_accuracy(tbl, new_data = fdots_test, metric_set = metrics, foo = fdots_not_defined),
        regexp = "`fc_accuracy\\(\\)` does not use.*foo",
        class  = "fc_unused_dots"
    )
    expect_equal(got, expected)

    expected <- fc_residuals(cal)
    expect_warning(
        got <- fc_residuals(tbl, new_data = fdots_test, foo = fdots_not_defined),
        regexp = "`fc_residuals\\(\\)` does not use.*foo",
        class  = "fc_unused_dots"
    )
    expect_equal(got, expected)

    # Arguments spliced with !!! are still read
    expected <- fc_forecast(cal, h = 3, .skip_values = skip_date)
    expect_no_warning(got <- fc_forecast(cal, h = 3, !!!list(.skip_values = skip_date)))
    expect_equal(got, expected)
})

# The warning of a call: its message, or NULL without one
fdots_warning <- function(expr) {
    tryCatch({ expr; NULL }, warning = function(w) w)
}

test_that("fc_accuracy() warns under its own name about arguments in ... it does not use", {

    tbl     <- fc_table(fdots_fit_lm())
    cal     <- fc_calibrate(tbl, new_data = fdots_test)
    test_id <- dplyr::mutate(fdots_test, id = "a")
    metrics <- yardstick::metric_set(yardstick::mae, yardstick::rmse)

    # A misspelled argument on a calibrated table was ignored without a word
    expected <- fc_accuracy(cal)
    expect_warning(
        got <- fc_accuracy(cal, metric_sett = metrics),
        regexp = "metric_sett",
        class  = "fc_unused_dots"
    )
    expect_equal(got, expected)

    # With new_data the warning names fc_accuracy(), which was called, and
    # comes once
    w <- fdots_warning(fc_accuracy(tbl, new_data = fdots_test, metric_sett = metrics))
    expect_s3_class(w, "fc_unused_dots")
    expect_match(conditionMessage(w), "^`fc_accuracy\\(\\)` does not use")
    expect_identical(rlang::call_name(conditionCall(w)), "fc_accuracy")
    res <- fdots_count(fc_accuracy(tbl, fdots_test, metrics, FALSE, TRUE, foo = 1, 2))
    expect_equal(res$n, 1L)
    expect_equal(res$value, fc_accuracy(cal, metric_set = metrics))

    # `id` reaches fc_calibrate() with new_data, and is not used without it
    expected <- fc_accuracy(
        fc_calibrate(tbl, new_data = test_id, id = "id"),
        metric_set = metrics, acc_by_id = TRUE
    )
    expect_no_warning(
        got <- fc_accuracy(tbl, new_data = test_id, metric_set = metrics, acc_by_id = TRUE, id = "id")
    )
    expect_equal(got, expected)
    expect_true("id" %in% names(got))

    expect_warning(
        got <- fc_accuracy(cal, metric_set = metrics, id = "id"),
        regexp = "`id`",
        class  = "fc_unused_dots"
    )
    expect_equal(got, fc_accuracy(cal, metric_set = metrics))
})

test_that("fc_residuals() warns under its own name about arguments in ... it does not use", {

    tbl     <- fc_table(fdots_fit_lm())
    cal     <- fc_calibrate(tbl, new_data = fdots_test)
    test_id <- dplyr::mutate(fdots_test, id = "a")

    expected <- fc_residuals(cal)
    expect_warning(
        got <- fc_residuals(cal, quiet_mode = TRUE),
        regexp = "quiet_mode",
        class  = "fc_unused_dots"
    )
    expect_equal(got, expected)

    w <- fdots_warning(fc_residuals(tbl, new_data = fdots_test, foo = 1))
    expect_s3_class(w, "fc_unused_dots")
    expect_match(conditionMessage(w), "^`fc_residuals\\(\\)` does not use")
    expect_identical(rlang::call_name(conditionCall(w)), "fc_residuals")
    res <- fdots_count(fc_residuals(tbl, fdots_test, TRUE, foo = 1, 2))
    expect_equal(res$n, 1L)
    expect_equal(res$value, expected)

    # `id` reaches fc_calibrate() with new_data
    expect_no_warning(got <- fc_residuals(tbl, new_data = test_id, id = "id"))
    expect_equal(got, fc_residuals(fc_calibrate(tbl, new_data = test_id, id = "id")))
    expect_equal(attr(got, "fc_id_cols"), "id")

    expect_warning(
        got <- fc_residuals(cal, id = "id"),
        regexp = "`id`",
        class  = "fc_unused_dots"
    )
    expect_equal(got, expected)
})

test_that("fc_residuals_test() warns under its own name about arguments in ... it does not use", {

    tbl     <- fc_table(fdots_fit_lm())
    cal     <- fc_calibrate(tbl, new_data = fdots_test)
    test_id <- dplyr::mutate(fdots_test, id = "a")

    # A Model Table with new_data: `id` and `quiet` reach fc_calibrate()
    expected <- fc_residuals_test(fc_residuals(fc_calibrate(tbl, new_data = test_id, id = "id")))
    expect_no_warning(got <- fc_residuals_test(tbl, new_data = test_id, id = "id", quiet = FALSE))
    expect_equal(got, expected)
    expect_true("id" %in% names(got))

    expected <- fc_residuals_test(fc_residuals(cal))
    w <- fdots_warning(fc_residuals_test(tbl, new_data = fdots_test, lags = 2))
    expect_s3_class(w, "fc_unused_dots")
    expect_match(conditionMessage(w), "^`fc_residuals_test\\(\\)` does not use")
    expect_match(conditionMessage(w), "lags", fixed = TRUE)
    expect_identical(rlang::call_name(conditionCall(w)), "fc_residuals_test")
    res <- fdots_count(fc_residuals_test(tbl, new_data = fdots_test, lags = 2))
    expect_equal(res$n, 1L)
    expect_equal(res$value, expected)

    # Residuals are not calibrated again, so `id` is not used
    resid <- fc_residuals(cal)
    expect_warning(
        expect_message(
            got <- fc_residuals_test(resid, new_data = fdots_test, id = "id"),
            "Cannot calibrate"
        ),
        regexp = "`id`",
        class  = "fc_unused_dots"
    )
    expect_equal(got, expected)
})

test_that("fc_forecast() warns about .date_var given as a bare column name", {

    # The date column is not named `date`, so the bare name does not
    # evaluate to base::date
    od_data  <- dplyr::rename(fdots_data, order_date = date)
    od_train <- od_data[1:30, ]
    od_test  <- od_data[31:36, ]

    fit <- naive_reg() %>%
        parsnip::set_engine("naive") %>%
        parsnip::fit(value ~ order_date, data = od_train)

    expect_warning(
        cal <- fc_calibrate(fc_table(fit), od_test, .date_var = order_date),
        regexp = "\\.date_var",
        class  = "fc_unused_dots"
    )
    expect_equal(cal, fc_calibrate(fc_table(fit), od_test))

    expected <- fc_forecast(cal, h = 3)
    expect_warning(
        got <- fc_forecast(cal, h = 3, .date_var = order_date),
        regexp = "\\.date_var",
        class  = "fc_unused_dots"
    )
    expect_equal(got, expected)

    expected <- fc_forecast(cal, h = 3, actual_data = od_data)
    expect_warning(
        got <- fc_forecast(cal, h = 3, actual_data = od_data, .date_var = order_date),
        regexp = "\\.date_var",
        class  = "fc_unused_dots"
    )
    expect_equal(got, expected)
    expect_equal(sum(got$.key == "actual"), nrow(od_data))
    expect_equal(sum(got$.key == "prediction"), 3)
})

test_that("fc_accuracy(), fc_residuals() and fc_residuals_test() keep fc_calibrate()'s error for a bare id", {

    # fc_calibrate() evaluates `id` itself and explains an unquoted column
    # name. The functions that pass `id` on must not evaluate it first.
    tbl     <- fc_table(fdots_fit_lm())
    test_id <- dplyr::mutate(fdots_test, id = "a")

    expect_error(
        fc_accuracy(tbl, new_data = test_id, id = id_col_not_defined),
        "quoted character string"
    )
    expect_error(
        fc_residuals(tbl, new_data = test_id, id = id_col_not_defined),
        "quoted character string"
    )
    expect_error(
        fc_residuals_test(tbl, new_data = test_id, id = id_col_not_defined),
        "quoted character string"
    )

    # The error comes from fc_calibrate() and keeps the evaluation error as
    # its parent
    err <- tryCatch(
        fc_accuracy(tbl, new_data = test_id, id = id_col_not_defined),
        error = function(e) e
    )
    expect_s3_class(err, "rlang_error")
    expect_match(conditionMessage(err$parent), "id_col_not_defined")

    # `id` held in a variable of the calling function still reaches
    # fc_calibrate()
    accuracy_by <- function(col) fc_accuracy(tbl, new_data = test_id, acc_by_id = TRUE, id = col)
    expect_equal(
        accuracy_by("id"),
        fc_accuracy(tbl, new_data = test_id, acc_by_id = TRUE, id = "id")
    )
})
