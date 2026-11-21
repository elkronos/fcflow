# REGRESSION TESTS: ACCURACY, RESIDUALS, PLOTS AND TABLE HELPERS ----

p1_m750 <- timetk::m4_monthly %>%
    dplyr::filter(id == "M750") %>%
    dplyr::select(-id)

p1_splits <- timetk::time_series_split(p1_m750, assess = "3 years", cumulative = TRUE)
p1_train  <- rsample::training(p1_splits)
p1_test   <- rsample::testing(p1_splits)

p1_fit_lm <- parsnip::linear_reg() %>%
    parsnip::set_engine("lm") %>%
    fit(value ~ as.numeric(date), data = p1_train)

p1_fit_lm_month <- parsnip::linear_reg() %>%
    parsnip::set_engine("lm") %>%
    fit(value ~ as.numeric(date) + factor(lubridate::month(date)), data = p1_train)


# P1-36: table_modeltime_accuracy(.round_digits = NULL) ----

test_that("table_modeltime_accuracy() skips rounding when .round_digits is NULL", {
    skip_if_not_installed("gt")

    acc <- tibble::tibble(.model_id = 1L, .model_desc = "X", .type = "Test", mae = 1.23456)

    tab_raw <- table_modeltime_accuracy(acc, .round_digits = NULL, .interactive = FALSE)
    expect_equal(tab_raw[["_data"]]$mae, 1.23456)

    tab_round <- table_modeltime_accuracy(acc, .round_digits = 2, .interactive = FALSE)
    expect_equal(tab_round[["_data"]]$mae, 1.23)

    expect_error(
        table_modeltime_accuracy(tibble::tibble(a = 1)),
        ".model_id, .model_desc.", fixed = TRUE
    )
})
