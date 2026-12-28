# fit_xy() and recipes keep training rows with a missing regressor. smooth stopped
# with an unclear error, returned a model of missing values, or replaced the value
# by the first one of the regressor.

smr_n    <- 84
smr_h    <- 12
smr_data <- withr::with_seed(11, {
    x <- 100 + 20 * sin(seq_len(smr_n + smr_h) / 15) + stats::rnorm(smr_n + smr_h, 0, 3)
    f <- factor(sample(c("a", "b", "c"), smr_n + smr_h, TRUE))
    data.frame(
        date  = seq(as.Date("2015-01-01"), by = "month", length.out = smr_n + smr_h),
        x     = x,
        f     = f,
        value = 100 + 3 * x + 20 * (f == "b") + stats::rnorm(smr_n + smr_h)
    )
})
smr_train <- smr_data[seq_len(smr_n), ]
smr_test  <- smr_data[smr_n + seq_len(smr_h), ]

smr_specs <- function() {
    list(
        adam      = adam_reg() %>% parsnip::set_engine("adam"),
        auto_adam = adam_reg() %>% parsnip::set_engine("auto_adam"),
        smooth_es = exp_smoothing() %>% parsnip::set_engine("smooth_es")
    )
}
smr_quiet <- function(expr) suppressWarnings(suppressMessages(expr))
smr_fit   <- function(spec, data, cols = c("date", "x", "f")) {
    smr_quiet(parsnip::fit_xy(spec, data[cols], data$value))
}
smr_mae <- function(fit) {
    mean(abs(smr_quiet(predict(fit, smr_test))$.pred - smr_test$value))
}
smr_expect_usable <- function(fit, missing, info = NULL, mae = 1.6, data = smr_train) {
    stored <- fit$fit$data
    expect_equal(stored$date, data$date, info = info)
    expect_equal(stored$.actual, data$value, info = info)
    expect_identical(which(is.na(stored$.fitted)), as.integer(missing), info = info)
    expect_identical(which(is.na(stored$.residuals)), as.integer(missing), info = info)
    expect_lt(smr_mae(fit), mae)
}

test_that("training rows with a missing regressor give a usable model", {
    skip_if_not_installed("smooth")

    # The error of the noise is about 0.8
    cases <- list(first = 1, first_12 = 1:12, one = 30, last = 84, several = c(1, 2, 50, 70, 75))
    for (engine in names(smr_specs())) {
        for (case in names(cases)) {
            train <- smr_train
            train$x[cases[[case]]] <- NA
            fit <- smr_fit(smr_specs()[[engine]], train)
            smr_expect_usable(fit, cases[[case]], paste(engine, case))
        }
    }
})

test_that("a warning names the regressors, and an error when no row is complete", {
    skip_if_not_installed("smooth")

    train <- smr_train
    train$x[c(1, 30)] <- NA
    train$f[84]       <- NA
    for (spec in smr_specs()) {
        warnings <- testthat::capture_warnings(suppressMessages(
            parsnip::fit_xy(spec, train[c("date", "x", "f")], train$value)
        ))
        expect_match(warnings, "leaves out 3 rows with missing regressors: `x` and `f`", all = FALSE)

        none <- transform(smr_train, x = replace(x, 1:40, NA), f = replace(f, 41:84, NA))
        expect_error(smr_fit(spec, none), "Regressors with missing values: `x` and `f`")
    }
    # A constant regressor has no part in the model
    constant <- transform(smr_train, z = replace(rep(1, 84), 5, NA))
    fit <- smr_fit(smr_specs()$adam, constant, c("date", "x", "z"))
    expect_false(anyNA(fit$fit$data$.fitted))
})

test_that("leading rows are the same as a series that starts later", {
    skip_if_not_installed("smooth")

    train <- smr_train
    train$x[1:3] <- NA
    for (spec in smr_specs()) {
        padded  <- smr_fit(spec, train)
        shorter <- smr_fit(spec, smr_train[-(1:3), ])
        expect_equal(padded$fit$data$.fitted[-(1:3)], shorter$fit$data$.fitted)
        expect_equal(predict(padded, smr_test), predict(shorter, smr_test))
    }
})

test_that("later periods keep their season", {
    skip_if_not_installed("smooth")

    season <- function(data) transform(data, value = value + 40 * sinpi(as.POSIXlt(date)$mon / 6))
    train  <- season(smr_train)
    train$x[c(30, 41, 62)] <- NA
    for (spec in smr_specs()) {
        fit  <- smr_fit(spec, train, c("date", "x", "f"))
        test <- season(smr_test)
        expect_lt(mean(abs(smr_quiet(predict(fit, test))$.pred - test$value)), 4)
    }
})

test_that("the outcome sets the season where a regressor is always missing", {
    skip_if_not_installed("smooth")

    n    <- 140
    data <- withr::with_seed(2, {
        date  <- as.Date("2023-01-02") + seq_len(n + 14) - 1
        x     <- 50 + as.numeric(stats::arima.sim(list(ar = 0.9), n + 14))
        wday  <- as.POSIXlt(date)$wday
        value <- 200 + 2 * x + c(-30, 0, 3, 5, 4, 10, -20)[wday + 1] + stats::rnorm(n + 14, 0, 2)
        data.frame(date = date, x = x, day = factor(wday), value = value)
    })
    is_weekend <- as.POSIXlt(data$date)$wday %in% c(0, 6)
    train      <- transform(data, x = replace(x, is_weekend, NA))[seq_len(n), ]
    test       <- data[n + 1:14, ]
    occurrence <- adam_reg(ets_model = "ANA", probability_model = "fixed") %>%
        parsnip::set_engine("adam")
    outliers   <- adam_reg(outliers_treatment = "use") %>% parsnip::set_engine("adam")
    # Without the outcome of the weekends, their error is about 30
    expect_season <- function(spec, train, cols = c("date", "x")) {
        fit    <- smr_fit(spec, train, cols)
        errors <- abs(smr_quiet(predict(fit, test))$.pred - test$value)
        expect_lt(mean(errors[is_weekend[n + 1:14]]), 6)
        expect_identical(which(is.na(fit$fit$data$.fitted)), which(is_weekend[seq_len(n)]))
    }
    for (spec in c(smr_specs(), list(occurrence))) expect_season(spec, train)

    # The levels for the weekends only occur in the rows without x
    for (spec in smr_specs()) expect_season(spec, train, c("date", "x", "day"))
    expect_warning(
        suppressMessages(parsnip::fit_xy(smr_specs()$adam, train[c("date", "x", "day")], train$value)),
        "do not show the effect of `day_X6`"
    ) %>% suppressWarnings()

    # A longer season has known rows at each position, but the week has not. smooth
    # drops a season that is longer than the series.
    for (longest in c(30, 100, 365)) {
        lags <- c(1, 7, longest)
        expect_season(
            adam_reg(ets_model = "ANA") %>% parsnip::set_engine("adam", lags = !!lags), train
        )
        expect_season(
            exp_smoothing(error = "additive", trend = "none", season = "additive") %>%
                parsnip::set_engine("smooth_es", lags = !!lags),
            train
        )
    }

    # An outlier in the weekends does not move their season
    train$value[c(20, 69)] <- 900
    expect_season(outliers, train)
})

test_that("a logical regressor can have missing values", {
    skip_if_not_installed("smooth")

    data <- transform(smr_data, f = f == "b")
    data$f[c(1, 30)] <- NA
    test <- transform(smr_test, f = f == "b")
    for (spec in smr_specs()) {
        fit <- smr_fit(spec, data[seq_len(smr_n), ])
        expect_lt(mean(abs(smr_quiet(predict(fit, test))$.pred - test$value)), 1.6)
    }
})

test_that("the selections of smooth take missing regressors", {
    skip_if_not_installed("smooth")

    specs <- list(
        regressors = adam_reg(regressors_treatment = "select") %>% parsnip::set_engine("adam"),
        orders     = adam_reg(select_order = TRUE) %>% parsnip::set_engine("adam"),
        es         = exp_smoothing() %>% parsnip::set_engine("smooth_es", regressors = "select"),
        outliers   = exp_smoothing() %>% parsnip::set_engine("smooth_es", outliers = "select"),
        use        = adam_reg(outliers_treatment = "use") %>% parsnip::set_engine("adam"),
        adapt      = adam_reg(regressors_treatment = "adapt") %>% parsnip::set_engine("adam")
    )
    missing <- c(1, 30, 55)
    for (name in names(specs)) {
        data <- smr_train
        data$x[missing] <- NA
        if (name %in% c("outliers", "use")) data$value[60] <- 900
        smr_expect_usable(smr_fit(specs[[name]], data), missing, name, data = data)
    }
})

test_that("auto_adam selects orders with a missing outcome", {
    skip_if_not_installed("smooth")

    train <- smr_train
    train$value[c(20, 50)] <- NA
    for (cols in list("date", c("date", "x", "f"))) {
        fit <- smr_fit(smr_specs()$auto_adam, train, cols)
        expect_identical(which(is.na(fit$fit$data$.residuals)), c(20L, 50L))
        expect_identical(which(is.na(fit$fit$data$.fitted)), c(20L, 50L))
        expect_equal(fit$fit$data$.actual, train$value)
    }
    expect_lt(smr_mae(fit), 1.6)
})

test_that("an occurrence model has fitted values except for missing regressors", {
    skip_if_not_installed("smooth")

    demand <- withr::with_seed(1, stats::rpois(80, 1.2) * 10)
    x      <- withr::with_seed(2, stats::rnorm(80))
    demand[c(20, 50)] <- NA
    x[c(1, 2, 50)]    <- NA
    spec <- adam_reg(ets_model = "ANN", probability_model = "fixed", seasonal_period = 1) %>%
        parsnip::set_engine("adam")
    fit <- smr_quiet(parsnip::fit_xy(spec, data.frame(date = smr_data$date[1:80], x = x), demand))
    expect_identical(which(is.na(fit$fit$data$.fitted)), c(1L, 2L, 50L))
    expect_identical(which(is.na(fit$fit$data$.residuals)), c(1L, 2L, 20L, 50L))
})

test_that("a recipe workflow works with unsorted rows, a saved model, a forecast and a refit", {
    skip_if_not_installed("smooth")

    lagged <- transform(smr_data, x_lag = c(rep(NA, 12), smr_data$x[seq_len(smr_n + smr_h - 12)]))
    train  <- lagged[smr_n:1, ]
    train$x[40] <- NA
    recipe <- recipes::recipe(value ~ date + x + x_lag + f, train)
    fits   <- lapply(smr_specs()[c("adam", "smooth_es")], function(spec) {
        smr_quiet(parsnip::fit(
            workflows::workflow() %>% workflows::add_recipe(recipe) %>% workflows::add_model(spec), train
        ))
    })
    stored <- workflows::extract_fit_parsnip(fits$adam)$fit$data
    expect_equal(stored$date, train$date)
    expect_identical(which(is.na(stored$.fitted)), c(40L, 73:84))

    path <- withr::local_tempfile(fileext = ".rds")
    saveRDS(fits$adam, path)
    test <- lagged[smr_n + seq_len(smr_h), ]
    expect_equal(smr_quiet(predict(readRDS(path), test)), smr_quiet(predict(fits$adam, test)))

    table <- smr_quiet(fc_calibrate(fc_table(fits$adam, fits$smooth_es), test))
    expect_true(all(smr_quiet(fc_accuracy(table))$mae < 1.6))
    forecast <- smr_quiet(fc_forecast(fc_refit(table, lagged), new_data = test, actual_data = lagged))
    expect_false(anyNA(forecast$.value))
})
