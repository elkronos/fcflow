# smooth makes valid R names. Two regressors whose names were then equal became one,
# and the model lost a regressor without a message.

snc_n    <- 60
snc_data <- withr::with_seed(2, {
    x <- stats::rnorm(snc_n + 6)
    z <- stats::rnorm(snc_n + 6)
    data.frame(
        date  = seq(as.Date("2015-01-01"), by = "month", length.out = snc_n + 6),
        x     = x,
        z     = z,
        value = 100 + 5 * x - 5 * z + stats::rnorm(snc_n + 6)
    )
})
snc_train <- snc_data[seq_len(snc_n), ]
snc_test  <- snc_data[-seq_len(snc_n), ]

test_that("smooth_es keeps regressors whose names are equal as R names", {
    skip_if_not_installed("smooth")

    spec <- exp_smoothing(error = "additive", trend = "none", season = "none", seasonal_period = 1) %>%
        parsnip::set_engine("smooth_es")
    predictions <- function(formula) {
        fit  <- suppressMessages(parsnip::fit(spec, formula, snc_train))
        path <- withr::local_tempfile(fileext = ".rds")
        saveRDS(fit, path)
        pred <- suppressMessages(predict(fit, snc_test)$.pred)
        expect_equal(suppressMessages(predict(readRDS(path), snc_test)$.pred), pred)
        pred
    }
    expected <- predictions(value ~ date + x + z)
    expect_equal(predictions(value ~ date + cbind(`g-` = x, `g+` = z)), expected, tolerance = 1e-6)
    expect_equal(predictions(value ~ date + cbind(a = x, a = z)), expected, tolerance = 1e-6)
})

test_that("safe_smooth_names() gives valid, unique names", {
    expect_identical(
        safe_smooth_names(c("g-", "g+", "a", "a", "trend", "trend")),
        c("g.", "g..1", "a", "a.1", "xreg_trend", "trend.1")
    )
})
