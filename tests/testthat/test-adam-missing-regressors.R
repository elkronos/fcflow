# smooth drops the rows of new_data with a missing regressor. The forecasts of
# the rows after them then moved up, and the last ones came from regressors of
# the training data.

amr_n    <- 60
amr_data <- withr::with_seed(11, {
    n <- amr_n + 6
    x <- round(stats::runif(n, 40, 60))
    f <- factor(rep(c("a", "b", "c"), length.out = n))
    data.frame(
        date  = seq(as.Date("2015-01-01"), by = "month", length.out = n),
        x     = x,
        z     = stats::rnorm(n),
        f     = f,
        value = 100 + 3 * x + 20 * (f == "b") + stats::rnorm(n)
    )
})
amr_train <- amr_data[seq_len(amr_n), ]
amr_test  <- amr_data[-seq_len(amr_n), ]

amr_fit <- function(spec, formula, train = amr_train) {
    suppressWarnings(suppressMessages(parsnip::fit(spec, formula, train)))
}

# Predictions with missing values of `col` in `rows` of the new data
amr_predict <- function(fit, rows = integer(), col = "x") {
    test <- amr_test
    test[[col]][rows] <- NA
    suppressWarnings(suppressMessages(predict(fit, test)$.pred))
}

test_that("a missing regressor gives NA for its own row only", {
    skip_if_not_installed("smooth")

    specs <- list(
        adam      = adam_reg(ets_model = "ANN") %>% parsnip::set_engine("adam"),
        auto_adam = adam_reg(ets_model = "ANN", select_order = FALSE) %>% parsnip::set_engine("auto_adam")
    )
    for (engine in names(specs)) {
        fit   <- amr_fit(specs[[engine]], value ~ date + x)
        clean <- amr_predict(fit)
        for (rows in list(1, 3, 6, c(2, 4), 1:6)) {
            expected       <- clean
            expected[rows] <- NA
            expect_equal(amr_predict(fit, rows), expected, info = paste(engine, toString(rows)))
        }

        one_row   <- amr_test[1, ]
        one_row$x <- NA_real_
        expect_warning(one <- predict(fit, one_row)$.pred, class = "fc_missing_regressors")
        expect_identical(one, NA_real_)
    }
})

test_that("a missing factor regressor gives NA for its own row only", {
    skip_if_not_installed("smooth")

    fit      <- amr_fit(adam_reg(ets_model = "ANN") %>% parsnip::set_engine("adam"), value ~ date + f + x)
    expected <- amr_predict(fit)
    expected[3] <- NA
    expect_equal(amr_predict(fit, 3, "f"), expected)
})

test_that("a missing value in a regressor that the model left out changes nothing", {
    skip_if_not_installed("smooth")

    fit <- amr_fit(
        adam_reg(ets_model = "ANN", regressors_treatment = "select") %>% parsnip::set_engine("adam"),
        value ~ date + x + z
    )
    skip_if("z" %in% names(fit$fit$models$model_1$initial$xreg), "smooth kept the noise regressor")
    expect_equal(amr_predict(fit, 3, "z"), amr_predict(fit))
})

test_that("models with an occurrence part and combined models keep the order of the rows", {
    skip_if_not_installed("smooth")

    train <- amr_train
    train$value[seq(3, amr_n, by = 7)] <- 0
    fits <- list(
        occurrence = amr_fit(
            adam_reg(ets_model = "ANN", probability_model = "fixed") %>% parsnip::set_engine("adam"),
            value ~ date + x, train
        ),
        combined = amr_fit(adam_reg(ets_model = "CNN") %>% parsnip::set_engine("adam"), value ~ date + x)
    )
    for (name in names(fits)) {
        expected    <- amr_predict(fits[[name]])
        expected[2] <- NA
        expect_equal(amr_predict(fits[[name]], 2), expected, info = name)
    }
})

test_that("smooth_es warns about the rows without a forecast too", {
    skip_if_not_installed("smooth")

    spec <- exp_smoothing(error = "additive", trend = "none", season = "none", seasonal_period = 1) %>%
        parsnip::set_engine("smooth_es")
    for (formula in list(value ~ date + x, value ~ date + x + z)) {
        fit         <- amr_fit(spec, formula)
        expected    <- amr_predict(fit)
        expected[2] <- NA
        expect_equal(amr_predict(fit, 2), expected)
        test      <- amr_test
        test$x[2] <- NA
        expect_warning(predict(fit, test), class = "fc_missing_regressors")
    }
})

test_that("a formula with a function of the regressor gives NA where the value is missing", {
    skip_if_not_installed("smooth")

    fit_formula <- function(formula) {
        amr_fit(adam_reg(ets_model = "ANN") %>% parsnip::set_engine("adam", formula = !!formula), value ~ date + x)
    }
    fit         <- fit_formula(..y ~ log(x))
    expected    <- amr_predict(fit)
    expected[2] <- NA
    expect_equal(amr_predict(fit, 2), expected)

    # greybox::B() is a lag: the next row needs the missing value
    lagged   <- fit_formula(..y ~ x + greybox::B(x, 1))
    expected <- amr_predict(lagged)
    expect_equal(amr_predict(lagged, 3), replace(expected, 3:6, NA))
})
