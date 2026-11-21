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
