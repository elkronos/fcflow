# smooth drops the rows of new_data for which the `formula` engine argument gives a
# missing value. A lag has none in the first row, and the later forecasts moved up. The
# value that replaced an invalid one then also came back in the lag of the next row.

afr_n    <- 80
afr_h    <- 8
afr_data <- withr::with_seed(5, {
    n <- afr_n + afr_h
    x <- round(stats::runif(n, 43, 60))
    data.frame(
        date  = seq(as.Date("2015-01-01"), by = "month", length.out = n),
        x     = x,
        value = 100 + 5 * c(50, x[-n]) + stats::rnorm(n, 0, 0.3)
    )
})
afr_train <- afr_data[seq_len(afr_n), ]
afr_test  <- afr_data[-seq_len(afr_n), ]

# Functions with a value for each row of the training data, but not of new data
afr_lag <- function(x, k = 1) c(if (length(x) > 50) rep(50, k) else rep(NA, k), x[seq_len(length(x) - k)])
afr_mean <- function(x) {
    out <- as.numeric(stats::filter(x, rep(1 / 3, 3), sides = 1))
    if (length(x) > 50) out[1:2] <- x[1:2]
    out
}

afr_fit <- function(formula, engine = "adam", train = afr_train) {
    spec <- adam_reg(ets_model = "ANN", seasonal_period = 1, select_order = FALSE) %>%
        parsnip::set_engine(engine, formula = !!formula)
    suppressWarnings(suppressMessages(parsnip::fit_xy(spec, train[c("date", "x")], train$value)))
}

test_that("a lag without a value in the first new row does not move the others", {
    skip_if_not_installed("smooth")

    want <- 100 + 5 * dplyr::lag(afr_test$x)
    for (engine in c("adam", "auto_adam")) {
        fit <- afr_fit(..y ~ afr_lag(x), engine)
        expect_warning(forecast <- predict(fit, afr_test)$.pred, "NA for 1 of 8 rows", class = "fc_missing_regressors")
        expect_identical(which(is.na(forecast)), 1L)
        expect_lt(max(abs(forecast - want)[-1]), 1.5)

        # A missing value moves on with the lag
        test      <- afr_test
        test$x[4] <- NA
        gaps      <- suppressWarnings(predict(fit, test)$.pred)
        expect_equal(gaps, replace(forecast, 5, NA))
    }

    # No row has a value
    expect_warning(first <- predict(fit, afr_test[1, ])$.pred, class = "fc_missing_regressors")
    expect_identical(first, NA_real_)
})

test_that("a trailing mean gives NA for the rows that it cannot reach", {
    skip_if_not_installed("smooth")

    train       <- afr_train
    train$value <- 100 + 5 * afr_mean(train$x)
    fit         <- afr_fit(..y ~ afr_mean(x), train = train)
    forecast    <- suppressWarnings(predict(fit, afr_test)$.pred)
    expect_equal(forecast, 100 + 5 * afr_mean(afr_test$x), tolerance = 0.01)
})

test_that("a value outside the range of a function stays in the lag of the next row", {
    skip_if_not_installed("smooth")

    test      <- afr_test
    test$x[4] <- 20
    for (engine in c("adam", "auto_adam")) {
        fit      <- afr_fit(..y ~ log(x - 41) + dplyr::lag(x, default = 50), engine)
        forecast <- suppressWarnings(predict(fit, test)$.pred)
        expect_identical(which(is.na(forecast)), 4L)
        # 100 + 5 * 20
        expect_equal(forecast[5], 200, tolerance = 0.02)
        expect_equal(forecast[-(4:5)], suppressWarnings(predict(fit, afr_test)$.pred)[-(4:5)])
    }
})

test_that("a lead that stops on a missing value gives NA for the row before", {
    skip_if_not_installed("smooth")

    fit      <- afr_fit(..y ~ x + greybox::B(x, -1))
    test     <- afr_test
    test$x[3] <- NA
    forecast <- suppressWarnings(predict(fit, test)$.pred)
    expect_equal(forecast, replace(predict(fit, afr_test)$.pred, 2:8, NA))
})

test_that("a missing value in a regressor without a coefficient does not move the forecasts", {
    skip_if_not_installed("smooth")

    data       <- afr_data
    data$z     <- withr::with_seed(6, stats::rnorm(nrow(data)))
    data$twice <- 2 * data$x
    data$value <- 100 + 3 * data$x + 2 * data$z
    train      <- data[seq_len(afr_n), ]
    test       <- data[-seq_len(afr_n), ]

    for (engine in c("adam", "auto_adam")) {
        spec <- adam_reg(ets_model = "ANN", seasonal_period = 1, select_order = FALSE) %>%
            parsnip::set_engine(engine, formula = ..y ~ .)
        fit  <- suppressWarnings(parsnip::fit_xy(spec, train[c("date", "x", "z", "twice")], train$value))
        want <- suppressWarnings(predict(fit, test)$.pred)
        expect_equal(want, test$value, tolerance = 0.01)

        # smooth drops one of two collinear regressors
        dropped <- setdiff(c("x", "twice"), names(fit$fit$models$model_1$initial$xreg))
        expect_length(dropped, 1)
        gaps               <- test
        gaps[[dropped]][3] <- NA
        expect_no_warning(forecast <- predict(fit, gaps)$.pred)
        expect_equal(forecast, want)

        kept            <- setdiff(c("x", "twice"), dropped)
        gaps            <- test
        gaps[[kept]][3] <- NA
        expect_equal(suppressWarnings(predict(fit, gaps)$.pred), replace(want, 3, NA))
    }

    # It leaves out an offset
    spec <- adam_reg(ets_model = "ANN", seasonal_period = 1, select_order = FALSE) %>%
        parsnip::set_engine("adam", formula = ..y ~ x + offset(z))
    fit  <- suppressWarnings(parsnip::fit_xy(spec, train[c("date", "x", "z")], train$value))
    gaps      <- test
    gaps$z[2] <- NA
    expect_equal(predict(fit, gaps)$.pred, predict(fit, test)$.pred)
})
