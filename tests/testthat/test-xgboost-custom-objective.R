# xgboost does not store an objective that is a function, and the in-sample
# prediction of the boosted models then failed.

xco_data <- withr::with_seed(1, {
    x <- stats::rnorm(66)
    data.frame(
        date  = seq(as.Date("2015-01-01"), by = "month", length.out = 66),
        x     = x,
        value = 100 + 5 * x + stats::rnorm(66)
    )
})
xco_train <- xco_data[1:60, ]
xco_test  <- xco_data[61:66, ]

# The squared error, as a function
xco_squared_error <- function(preds, dtrain) {
    y <- xgboost::getinfo(dtrain, "label")
    list(grad = preds - y, hess = rep(1, length(y)))
}

test_that("the boosted models accept a function as objective", {
    skip_if_not_installed("xgboost")

    specs <- list(
        arima_xgboost      = arima_boost(seasonal_period = 1),
        auto_arima_xgboost = arima_boost(seasonal_period = 1),
        prophet_xgboost    = prophet_boost()
    )
    if (!rlang::is_installed("prophet")) specs$prophet_xgboost <- NULL

    for (engine in names(specs)) {
        # xgboost starts from 0.5 with a function, and from the mean otherwise
        fit <- lapply(list(xco_squared_error, "reg:squarederror"), function(objective) {
            spec <- parsnip::set_engine(specs[[engine]], engine, objective = objective, base_score = 0.5)
            suppressMessages(parsnip::fit(spec, value ~ date + x, xco_train))
        })
        predictions <- lapply(fit, function(x) suppressMessages(predict(x, xco_test)$.pred))
        expect_equal(predictions[[1]], predictions[[2]], tolerance = 1e-5, info = engine)
        expect_equal(fit[[1]]$fit$data$.fitted, fit[[2]]$fit$data$.fitted, tolerance = 1e-5, info = engine)

        path <- withr::local_tempfile(fileext = ".rds")
        saveRDS(fit[[1]], path)
        expect_equal(suppressMessages(predict(readRDS(path), xco_test)$.pred), predictions[[1]], info = engine)
        expect_output(print(fit[[1]]), "XGBoost")
    }
})

test_that("xgboost_predict() still transforms the predictions of a named objective", {
    skip_if_not_installed("xgboost")

    x <- xco_train["x"]
    y <- as.numeric(xco_train$value > 100)
    model <- xgboost_impl(x, y, objective = "binary:logitraw")
    raw   <- predict(model, xgboost::xgb.DMatrix(as.matrix(x)))
    expect_lt(min(raw), 0)
    expect_equal(xgboost_predict(model, x), stats::plogis(raw))
})
