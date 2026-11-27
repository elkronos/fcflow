# Print methods return their object, and predict() of a recursive object
# that is neither a parsnip model nor a workflow stops with a clear error

pm_data <- tibble::tibble(
    date  = seq(as.Date("2020-01-01"), by = "month", length.out = 36),
    value = round(100 + 1:36 + 3 * sin(1:36), 2)
)

# print(x) must return x itself, invisibly
expect_print_returns_object <- function(x) {
    utils::capture.output(res <- withVisible(print(x)))
    expect_false(res$visible)
    expect_identical(res$value, x)
}

test_that("P4-19: print methods of tables and forecasts return the object invisibly", {

    fit <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ as.numeric(date), data = pm_data[1:30, ])

    tbl <- fc_table(fit)
    expect_s3_class(tbl, "fc_tbl")
    expect_print_returns_object(tbl)

    fc <- fc_calibrate(tbl, new_data = pm_data[31:36, ]) %>%
        fc_forecast(new_data = pm_data[31:36, ])
    expect_s3_class(fc, "fc_forecast_tbl")
    expect_print_returns_object(fc)
})

test_that("P4-19: print methods of nested objects return the object invisibly", {

    skip_on_cran()

    nested_data <- make_nested_p1()
    train       <- extract_nested_train_split(nested_data)

    splits <- nested_data$.splits[[1]]
    expect_s3_class(splits, "ts_split_indicies")
    expect_print_returns_object(splits)

    fit_tbl <- fc_nested_fit(nested_data, lm_workflow_p1(train))
    expect_s3_class(fit_tbl, "fc_nested_tbl")
    expect_print_returns_object(fit_tbl)

    fcast <- fc_nested_forecast(fc_nested_refit(fit_tbl), h = 3)
    expect_s3_class(fcast, "fc_nested_forecast_tbl")
    expect_print_returns_object(fcast)
})

test_that("P4-19: predict() of a recursive object of another class stops with a clear error", {

    new_data <- pm_data[1:3, ]

    obj <- structure(list(), class = c("recursive", "list"))
    expect_error(predict(obj, new_data), "parsnip model or a workflow")

    obj <- structure(list(), class = c("recursive_panel", "list"))
    expect_error(predict(obj, new_data), "parsnip model or a workflow")
})
