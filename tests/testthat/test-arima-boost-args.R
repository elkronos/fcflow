# ARIMA options in arima_boost() and regressors in seasonal_reg(stlm_arima)
#
# The arima_args engine argument of the arima_boost() engines takes
# arguments for forecast::Arima() or forecast::auto.arima(). Before, such
# options in set_engine() went to xgboost. The default fitting method stays
# CSS-ML for arima_xgboost.

aba_data <- tibble::tibble(
    date  = seq(as.Date("2015-01-01"), by = "month", length.out = 72),
    value = as.numeric(100 + 10 * sin(2 * pi * (1:72) / 12) +
        withr::with_seed(42, stats::arima.sim(list(ar = 0.6), n = 72)))
)
aba_y <- stats::ts(aba_data$value, frequency = 12)

aba_fit <- function(engine, ...) {
    arima_boost(seasonal_period = 12, non_seasonal_ar = 1) %>%
        parsnip::set_engine(engine, ...) %>%
        parsnip::fit(value ~ date, data = aba_data)
}

test_that("P3-7: arima_xgboost keeps CSS-ML as its default method", {

    skip_if_not_installed("xgboost")

    fit <- aba_fit("arima_xgboost")
    ref <- forecast::Arima(aba_y, order = c(1, 0, 0), method = "CSS-ML")
    expect_equal(stats::coef(fit$fit$models$model_1), stats::coef(ref))
})

test_that("P3-7: arima_args reaches forecast::Arima() in arima_xgboost", {

    skip_if_not_installed("xgboost")

    # The fitting method
    fit <- aba_fit("arima_xgboost", arima_args = list(method = "ML"))
    ref <- forecast::Arima(aba_y, order = c(1, 0, 0), method = "ML")
    expect_equal(stats::coef(fit$fit$models$model_1), stats::coef(ref))
    expect_equal(fit$fit$models$model_1$call$method, "ML")

    # Options of stats::arima() that Arima() passes on
    fit <- aba_fit(
        "arima_xgboost",
        arima_args = list(fixed = c(0.5, NA), transform.pars = FALSE)
    )
    expect_equal(unname(stats::coef(fit$fit$models$model_1)["ar1"]), 0.5)

    # Predictions use the ARIMA stage fitted with those options
    ref <- forecast::Arima(aba_y, order = c(1, 0, 0), fixed = c(0.5, NA), transform.pars = FALSE)
    future <- timetk::future_frame(aba_data, .date_var = date, .length_out = 6)
    expect_equal(
        predict(fit, future)$.pred,
        as.numeric(forecast::forecast(ref, h = 6)$mean)
    )
})

test_that("P3-7: arima_args reaches forecast::auto.arima() in auto_arima_xgboost", {

    skip_if_not_installed("xgboost")

    # Arguments that the engine also sets (method, d, D) and one it does not
    fit <- aba_fit(
        "auto_arima_xgboost",
        arima_args = list(method = "ML", d = 1, D = 0, optim.control = list(maxit = 500))
    )
    model <- fit$fit$models$model_1
    expect_equal(unname(forecast::arimaorder(model)["d"]), 1)
    expect_equal(model$call$optim.control, list(maxit = 500))

    # The same model as auto.arima() with these arguments
    ref_ml  <- forecast::auto.arima(aba_y, max.p = 1, d = 1, D = 0, method = "ML")
    ref_css <- forecast::auto.arima(aba_y, max.p = 1, d = 1, D = 0)
    expect_equal(stats::coef(model), stats::coef(ref_ml))
    expect_false(isTRUE(all.equal(stats::coef(ref_ml), stats::coef(ref_css))))

    # Without arima_args the stored call is as before
    fit <- aba_fit("auto_arima_xgboost")
    expect_null(fit$fit$models$model_1$call$optim.control)
    expect_equal(fit$fit$models$model_1$call$method, quote(method))
})

test_that("P3-7: arima_args must be a named list without the arguments the engine sets", {

    skip_if_not_installed("xgboost")

    expect_error(aba_fit("arima_xgboost", arima_args = list(order = c(2, 0, 0))), "order")
    expect_error(aba_fit("arima_xgboost", arima_args = list(xreg = matrix(1, 72))), "xreg")
    expect_error(aba_fit("auto_arima_xgboost", arima_args = list(max.p = 1)), "max.p")
    expect_error(aba_fit("arima_xgboost", arima_args = list("ML")), "named list")
    expect_error(aba_fit("arima_xgboost", arima_args = "ML"), "named list")
})

test_that("P4-23: stlm_arima predictions pass the regressors as newxreg", {

    data <- aba_data %>% dplyr::mutate(x1 = as.numeric(sin(seq_len(dplyr::n()))))
    train <- data[1:60, ]
    test  <- data[61:72, ]

    fit <- seasonal_reg(seasonal_period_1 = 12) %>%
        parsnip::set_engine("stlm_arima") %>%
        parsnip::fit(value ~ date + x1, data = train)

    # Names of the arguments of the first forecast() call: the one on the
    # stlm model (forecast.stlm() calls forecast() again on its ARIMA model)
    arg_names <- NULL
    forecast_orig <- forecast::forecast
    testthat::local_mocked_bindings(
        forecast = function(object, ...) {
            if (is.null(arg_names)) arg_names <<- names(list(...))
            forecast_orig(object, ...)
        },
        .package = "forecast"
    )

    preds <- predict(fit, test)$.pred

    expect_true("newxreg" %in% arg_names)
    expect_false("xreg" %in% arg_names)

    ref <- forecast_orig(fit$fit$models$model_1, h = 12, newxreg = as.matrix(test["x1"]))
    expect_equal(preds, as.numeric(ref$mean))
})
