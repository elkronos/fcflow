# The `weights` engine argument of the boosted models holds one weight per row
# of the training data

bw_n    <- 60
bw_data <- withr::with_seed(1, {
    x1 <- stats::rnorm(bw_n)
    data.frame(
        date  = seq(as.Date("2015-01-01"), by = "month", length.out = bw_n),
        x1    = x1,
        value = 100 + 10 * x1 * (seq_len(bw_n) > 30) + stats::rnorm(bw_n)
    )
})
bw_weights <- ifelse(seq_len(bw_n) > 30, 10, 0.01)
bw_shuffle <- withr::with_seed(2, sample(bw_n))

bw_spec <- function(engine, weights) {
    spec <- if (engine == "prophet_xgboost") prophet_boost() else arima_boost(seasonal_period = 1)
    parsnip::set_engine(spec, engine, weights = !!weights, nthread = 1)
}

test_that("weights stay with their rows when the training data is not in date order", {
    skip_if_not_installed("xgboost")

    for (engine in c("arima_xgboost", "auto_arima_xgboost")) {
        sorted <- suppressMessages(parsnip::fit(bw_spec(engine, bw_weights), value ~ date + x1, bw_data))
        shuffled <- suppressMessages(parsnip::fit(
            bw_spec(engine, bw_weights[bw_shuffle]), value ~ date + x1, bw_data[bw_shuffle, ]
        ))
        expect_equal(predict(shuffled, bw_data), predict(sorted, bw_data), info = engine)
    }
})

test_that("weights of the wrong length stop the fit of unsorted data", {
    skip_if_not_installed("xgboost")

    for (engine in c("arima_xgboost", "auto_arima_xgboost")) {
        expect_error(
            suppressMessages(parsnip::fit(
                bw_spec(engine, c(bw_weights, 1)), value ~ date + x1, bw_data[bw_shuffle, ]
            )),
            "one value per training row"
        )
    }
})

test_that("xgboost_impl() leaves out the weights of rows without an outcome", {
    skip_if_not_installed("xgboost")

    gaps <- c(3, 40)
    y    <- bw_data$value
    y[gaps] <- NA
    x    <- bw_data["x1"]
    expected <- xgboost_impl(
        x[-gaps, , drop = FALSE], y[-gaps], weights = bw_weights[-gaps], nthread = 1
    )
    fit <- xgboost_impl(x, y, weights = bw_weights, nthread = 1)
    expect_equal(xgboost_predict(fit, x), xgboost_predict(expected, x))

    # Weights for only the rows with an outcome keep working
    fit <- xgboost_impl(x, y, weights = bw_weights[-gaps], nthread = 1)
    expect_equal(xgboost_predict(fit, x), xgboost_predict(expected, x))
})

test_that("the boosted models take weights with gaps in the outcome", {
    skip_if_not_installed("xgboost")

    y <- bw_data$value
    y[c(20, 40)] <- NA
    engines <- c("arima_xgboost", "auto_arima_xgboost")
    if (rlang::is_installed("prophet")) engines <- c(engines, "prophet_xgboost")
    for (engine in engines) {
        fit <- suppressMessages(parsnip::fit_xy(bw_spec(engine, bw_weights), bw_data[c("date", "x1")], y))
        expect_true(all(is.finite(predict(fit, bw_data)$.pred)), info = engine)
    }
})
