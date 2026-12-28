# smooth stores a fitted value of 0 where the outcome is missing. fit_xy() and
# recipes keep these rows, and the model data then had fitted values of 0.

smf_missing <- c(50, 51, 100)
smf_dates   <- data.frame(date = seq(as.Date("1949-01-01"), by = "month", length.out = 144))
smf_outcome <- as.numeric(AirPassengers)
smf_outcome[smf_missing] <- NA

smf_specs <- function() {
    list(
        adam       = adam_reg(ets_model = "AAA") %>% parsnip::set_engine("adam"),
        adam_order = adam_reg(ets_model = "NNN", non_seasonal_ar = 1, non_seasonal_differences = 1,
                              seasonal_differences = 1) %>% parsnip::set_engine("adam"),
        auto_adam  = adam_reg(ets_model = "MAM", select_order = FALSE) %>% parsnip::set_engine("auto_adam"),
        smooth_es  = exp_smoothing(error = "multiplicative", trend = "additive", season = "multiplicative") %>%
            parsnip::set_engine("smooth_es"),
        combined   = exp_smoothing() %>% parsnip::set_engine("smooth_es", model = c("ANA", "AAA", "CCC"))
    )
}
smf_quiet <- function(expr) suppressWarnings(suppressMessages(expr))

test_that("the fitted value is NA where the outcome is missing", {
    skip_if_not_installed("smooth")

    for (name in names(smf_specs())) {
        fit  <- smf_quiet(parsnip::fit_xy(smf_specs()[[name]], smf_dates, smf_outcome))
        data <- fit$fit$data
        expect_identical(which(is.na(data$.fitted)), as.integer(smf_missing), info = name)
        expect_type(data$.fitted, "double")
        expect_equal(
            data$.fitted[-smf_missing], as.numeric(fit$fit$models$model_1$fitted)[-smf_missing],
            info = name
        )
    }
})

test_that("a recipe workflow has no fitted values of 0, also with unsorted rows", {
    skip_if_not_installed("smooth")

    data <- cbind(smf_dates, value = smf_outcome)[144:1, ]
    fit  <- workflows::workflow() %>%
        workflows::add_recipe(recipes::recipe(value ~ date, data)) %>%
        workflows::add_model(smf_specs()$adam) %>%
        parsnip::fit(data) %>%
        smf_quiet()
    model_data <- workflows::extract_fit_parsnip(fit)$fit$data
    expect_identical(which(is.na(model_data$.fitted)), which(is.na(data$value)))

    calibrated <- smf_quiet(fc_calibrate(fc_table(fit), data))
    expect_identical(is.na(calibrated$.calibration_data[[1]]$.prediction), is.na(data$value))
})

test_that("other fitted values stay: 0 for an outcome of 0, and those of an occurrence model", {
    skip_if_not_installed("smooth")

    dates    <- smf_dates[1:80, , drop = FALSE]
    zeros    <- rep(0, 80)
    zeros[7] <- NA
    model    <- list(fitted = replace(zeros, 7, 0))
    expect_identical(fcflow:::smooth_fitted_values(model, zeros), zeros)

    demand <- withr::with_seed(1, stats::rpois(80, 1.2) * 10)
    demand[c(20, 50)] <- NA
    spec <- adam_reg(ets_model = "ANN", probability_model = "fixed", seasonal_period = 1) %>%
        parsnip::set_engine("adam")
    fit <- smf_quiet(parsnip::fit_xy(spec, dates, demand))$fit
    expect_equal(fit$data$.fitted, as.numeric(fit$models$model_1$fitted))
    expect_true(all(fit$data$.fitted[c(20, 50)] > 0))
})
