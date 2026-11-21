context("P1 FIXES: FORECAST, CALIBRATE AND REFIT")

# Monthly series with a known date column
p1_tbl <- tibble::tibble(
    date  = seq(as.Date("1949-01-01"), by = "month", length.out = 144),
    value = as.numeric(datasets::AirPassengers)
)
p1_train <- dplyr::filter(p1_tbl, date <= as.Date("1958-12-01"))
p1_test  <- dplyr::filter(p1_tbl, date >= as.Date("1959-01-01"))

p1_fit_lm <- parsnip::linear_reg() %>%
    parsnip::set_engine("lm") %>%
    parsnip::fit(value ~ as.numeric(date), data = p1_train)


# P1-35: input validation and error causes ----

test_that("modeltime_forecast() rejects a vector conf_method and suggests a proportion", {

    calib_tbl <- modeltime_table(p1_fit_lm) %>% modeltime_calibrate(p1_test)

    expect_error(
        modeltime_forecast(calib_tbl, new_data = p1_test, conf_method = c("conformal_default", "conformal_split")),
        "must be a single string"
    )
    expect_error(
        modeltime_forecast(calib_tbl, new_data = p1_test, conf_method = "conformal"),
        "must be one of"
    )
    expect_error(
        modeltime_forecast(calib_tbl, new_data = p1_test, conf_interval = 95),
        "conf_interval = 0.95"
    )
})

test_that("modeltime_calibrate() reports a bad id clearly", {

    model_tbl <- modeltime_table(p1_fit_lm)

    expect_error(
        modeltime_calibrate(model_tbl, p1_test, id = "nope"),
        "not a valid column name in `new_data`"
    )
    expect_error(
        modeltime_calibrate(model_tbl, dplyr::mutate(p1_test, a = 1, b = 2), id = c("a", "b")),
        "quoted character string"
    )
    expect_error(
        modeltime_calibrate(model_tbl, p1_test, id = some_unquoted_column),
        "quoted character string"
    )
})

test_that("forecast errors keep the underlying error", {

    calib_tbl <- modeltime_table(p1_fit_lm) %>% modeltime_calibrate(p1_test)

    # The cause from future_frame() is kept instead of a generic message
    err <- tryCatch(
        suppressWarnings(mdl_time_forecast(
            calib_tbl$.model[[1]], calib_tbl$.calibration_data[[1]], h = "3 bananas"
        )),
        error = function(e) e
    )
    expect_s3_class(err, "rlang_error")
    expect_false(is.null(err$parent))
    expect_match(conditionMessage(err), "has failed")
})


# P1-24: recalibrating a refit table ----

test_that("modeltime_calibrate() warns when new_data was used by modeltime_refit()", {

    calib_tbl <- modeltime_table(p1_fit_lm) %>% modeltime_calibrate(p1_test)
    refit_tbl <- calib_tbl %>% modeltime_refit(p1_tbl)

    refit_info <- attr(refit_tbl, "modeltime_refit")
    expect_equal(refit_info$index_range, range(p1_tbl$date))
    expect_true(refit_info$calibration_before_refit)

    # The test split is now inside the refit data
    expect_warning(
        recal_tbl <- modeltime_calibrate(refit_tbl, p1_test),
        "24 of 24 rows of `new_data` fall within the data passed to modeltime_refit"
    )
    expect_false(attr(recal_tbl, "modeltime_refit")$calibration_before_refit)

    # Data after the refit data is fine
    later_tbl <- tibble::tibble(
        date  = seq(as.Date("1961-01-01"), by = "month", length.out = 6),
        value = c(420, 400, 450, 470, 480, 520)
    )
    expect_warning(modeltime_calibrate(refit_tbl, later_tbl), NA)

    # A refit on the training data only does not warn about the test data
    train_refit_tbl <- calib_tbl %>% modeltime_refit(p1_train)
    expect_warning(modeltime_calibrate(train_refit_tbl, p1_test), NA)
})

test_that("accuracy and residuals note a calibration made before the refit", {

    rlang::local_options(rlib_message_verbosity = "verbose")

    calib_tbl <- modeltime_table(p1_fit_lm) %>% modeltime_calibrate(p1_test)
    refit_tbl <- calib_tbl %>% modeltime_refit(p1_tbl)

    expect_message(modeltime_accuracy(refit_tbl), "made before modeltime_refit")
    expect_message(modeltime_residuals(refit_tbl), "made before modeltime_refit")

    # No note before a refit, or once the refit table is calibrated again
    expect_message(modeltime_accuracy(calib_tbl), NA)
    recal_tbl <- suppressWarnings(modeltime_calibrate(refit_tbl, p1_test))
    expect_message(modeltime_accuracy(recal_tbl), NA)
    expect_message(modeltime_residuals(recal_tbl), NA)
})


# P1-28: h after a refit, and h together with new_data ----

test_that("modeltime_forecast() rejects new_data and h together", {

    calib_tbl <- modeltime_table(p1_fit_lm) %>% modeltime_calibrate(p1_test)

    expect_error(
        modeltime_forecast(calib_tbl, new_data = p1_test, h = 12),
        "either `new_data` or `h`, not both"
    )
})

test_that("h tells the user when the forecast overlaps observed or refit data", {

    # Calibrated on 1959 only, then refit on data through 1960
    calib_tbl <- modeltime_table(p1_fit_lm) %>%
        modeltime_calibrate(dplyr::filter(p1_test, date <= as.Date("1959-12-01")))
    refit_tbl <- calib_tbl %>% modeltime_refit(p1_tbl)

    expect_message(
        fcast_tbl <- modeltime_forecast(refit_tbl, h = 3),
        "calibration data, which ends on 1959-12-01"
    )
    expect_equal(fcast_tbl$.index[1], as.Date("1960-01-01"))
    expect_message(modeltime_forecast(refit_tbl, h = 3), "The refit data ends on 1960-12-01")

    expect_message(
        modeltime_forecast(calib_tbl, h = 3, actual_data = p1_tbl),
        "`actual_data` ends on 1960-12-01"
    )

    # No message when the data end with the calibration data
    expect_message(
        modeltime_forecast(calib_tbl, h = 3, actual_data = dplyr::filter(p1_tbl, date <= as.Date("1959-12-01"))),
        NA
    )
})
