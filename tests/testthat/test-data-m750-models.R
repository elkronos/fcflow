# m750_models, as data-raw/m750_models.R builds it

test_that("m750_models holds an ARIMA and a GLMNET model and nothing that needs prophet", {

    expect_s3_class(m750_models, "fc_tbl")
    expect_identical(m750_models$.model_id, 1:2)
    expect_identical(m750_models$.model_desc, c("ARIMA(0,1,1)(0,1,1)[12]", "GLMNET"))

    engines <- vapply(m750_models$.model, function(wflw) wflw$fit$fit$spec$engine, character(1))
    expect_identical(engines, c("auto_arima", "glmnet"))

    # Classes, values and namespace references, as saved
    txt <- rawToChar(serialize(m750_models, NULL, ascii = TRUE))
    expect_false(grepl("prophet", txt, fixed = TRUE))

})

test_that("m750_models calibrates, measures and forecasts the test split", {
    skip_if_not_installed("glmnet")

    test_data <- rsample::testing(m750_splits)

    calibration_tbl <- fc_calibrate(m750_models, new_data = test_data)
    expect_identical(calibration_tbl$.type, c("Test", "Test"))

    accuracy_tbl <- fc_accuracy(calibration_tbl)
    expect_identical(accuracy_tbl$.model_id, 1:2)
    expect_false(anyNA(accuracy_tbl$rmse))

    forecast_tbl <- fc_forecast(calibration_tbl, new_data = test_data, actual_data = m750)
    preds <- forecast_tbl[forecast_tbl$.key == "prediction", ]
    expect_identical(as.vector(table(preds$.model_id)), c(24L, 24L))
    expect_false(anyNA(preds$.value))
    expect_false(anyNA(preds$.conf_lo))

})
