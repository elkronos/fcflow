# Lookups with `$` that only worked through partial matching
#
# Found by running the tests with options(warnPartialMatchDollar = TRUE).
# The naive and window engines (idx_col for idx_column) are covered in
# test-baseline-naive-window.R.

pmd_data <- tibble::tibble(
    date  = seq(as.Date("2015-01-01"), by = "month", length.out = 48),
    value = round(100 + 1:48 + 10 * sin(2 * pi * (1:48) / 12), 2)
)

test_that("P4-20: printing an auto_arima fit reads the models element by its name", {

    withr::local_options(warnPartialMatchDollar = TRUE)

    fit <- arima_reg() %>%
        parsnip::set_engine("auto_arima") %>%
        parsnip::fit(value ~ date, data = pmd_data)

    expect_no_warning(out <- utils::capture.output(print(fit$fit)))
    expect_true(any(grepl("ARIMA", out)))
})

test_that("P4-20: boosted models without regressors print None for the XGBoost model", {

    skip_if_not_installed("xgboost")

    withr::local_options(warnPartialMatchDollar = TRUE)

    for (engine in c("arima_xgboost", "auto_arima_xgboost")) {
        fit <- arima_boost(seasonal_period = 12) %>%
            parsnip::set_engine(engine) %>%
            parsnip::fit(value ~ date, data = pmd_data)

        expect_null(fit$fit$models$model_2)
        expect_no_warning(out <- utils::capture.output(print(fit$fit)))
        expect_true(any(grepl("None (no external regressors)", out, fixed = TRUE)), info = engine)
        expect_false(any(trimws(out) == "NULL"), info = engine)
    }

    # With a regressor the XGBoost call is printed
    fit <- arima_boost(seasonal_period = 12) %>%
        parsnip::set_engine("arima_xgboost") %>%
        parsnip::fit(value ~ date + as.numeric(date), data = pmd_data)
    out <- utils::capture.output(print(fit$fit))
    expect_false(any(grepl("None (no external regressors)", out, fixed = TRUE)))
    expect_true(any(grepl("xgb", out)))
})

test_that("P4-20: prophet_boost without regressors prints None for the XGBoost model", {

    skip_on_cran()
    skip_if_not_installed("prophet")
    skip_if_not_installed("xgboost")

    fit <- prophet_boost(seasonality_yearly = FALSE) %>%
        parsnip::set_engine("prophet_xgboost") %>%
        parsnip::fit(value ~ date, data = pmd_data)

    expect_null(fit$fit$models$model_2)
    out <- utils::capture.output(print(fit$fit))
    expect_true(any(grepl("None (no external regressors)", out, fixed = TRUE)))
    expect_false(any(trimws(out) == "NULL"))
})

test_that("P4-20: model descriptions read only an exact desc element", {

    withr::local_options(warnPartialMatchDollar = TRUE)

    fit <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ as.numeric(date), data = pmd_data)

    # An engine object with an element whose name starts with desc
    odd <- fit
    odd$fit <- list(description = c("a", "b"), coef = 1)
    expect_no_warning(desc <- get_model_description(odd))
    expect_identical(desc, "LM")

    wflw <- workflows::workflow() %>%
        workflows::add_formula(value ~ date) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        parsnip::fit(pmd_data)
    wflw$fit$fit$fit <- list(description = c("a", "b"), coef = 1)
    expect_no_warning(desc <- get_model_description(wflw))
    expect_identical(desc, "LM")

    # A bridge keeps its own description
    fit_ets <- exp_smoothing() %>%
        parsnip::set_engine("ets") %>%
        parsnip::fit(value ~ date, data = pmd_data)
    expect_identical(get_model_description(fit_ets), toupper(fit_ets$fit$desc))
})
