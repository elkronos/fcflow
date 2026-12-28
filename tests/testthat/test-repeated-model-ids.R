# bind_rows() of two Model Tables repeats the ids of the models. Their residuals
# were tested as one series, under the name of the first model.

rm_data <- withr::with_seed(1, data.frame(
    date  = seq(as.Date("2020-01-01"), by = "month", length.out = 48),
    value = 1:48 + stats::rnorm(48)
))
rm_cal <- function(formula, name) {
    fit   <- parsnip::linear_reg() %>% parsnip::set_engine("lm") %>% parsnip::fit(formula, rm_data[1:36, ])
    table <- update_model_description(fc_table(fit), 1, name)
    fc_calibrate(table, rm_data[37:48, ])
}

test_that("residuals of models that share an id are tested one by one", {
    line     <- rm_cal(value ~ date, "line")
    flat     <- rm_cal(value ~ 1, "flat")
    bound    <- dplyr::bind_rows(line, flat)
    expected <- dplyr::bind_rows(fc_residuals_test(fc_residuals(flat)), fc_residuals_test(fc_residuals(line)))

    # No warning: these are not several series in one model
    expect_no_warning(tests <- list(
        fc_residuals_test(fc_residuals(bound)),
        fc_residuals_test(bound, new_data = rm_data[37:48, ]),
        fc_residuals_test(dplyr::bind_rows(fc_residuals(line), fc_residuals(flat)))
    ))
    for (x in tests) expect_equal(dplyr::arrange(x, .model_desc), expected, ignore_attr = TRUE)

    # fc_accuracy() keeps them apart as well
    mae <- function(x) fc_accuracy(x, metric_set = yardstick::metric_set(yardstick::mae))$mae
    expect_equal(mae(bound), c(mae(line), mae(flat)))

    # With the same name the rows cannot be told apart
    same <- fc_residuals(dplyr::bind_rows(line, rm_cal(value ~ 1, "line")))
    expect_warning(fc_residuals_test(same), "combine_fc_tables")
})

test_that("residuals of series with a model each keep their ids and names", {
    residuals <- dplyr::bind_rows(
        dplyr::mutate(fc_residuals(rm_cal(value ~ date, "ARIMA(1,0,0)")), id = "A"),
        dplyr::mutate(fc_residuals(rm_cal(value ~ 1, "ARIMA(0,1,1)")), id = "B")
    )
    attr(residuals, "fc_id_cols") <- NULL

    expect_no_warning(tests <- dplyr::arrange(fc_residuals_test(residuals), id))
    expect_identical(names(tests)[1:3], c(".model_id", ".model_desc", "id"))
    expect_identical(tests$id, c("A", "B"))
    expect_identical(tests$.model_desc, c("ARIMA(1,0,0)", "ARIMA(0,1,1)"))
    alone <- lapply(split(residuals, residuals$id), function(x) fc_residuals_test(x)$shapiro_wilk)
    expect_equal(tests$shapiro_wilk, unlist(alone, use.names = FALSE))
})
