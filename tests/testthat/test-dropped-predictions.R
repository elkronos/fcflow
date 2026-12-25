# Engines that leave out rows with missing predictors

dp_tbl <- withr::with_seed(1, timetk::m4_monthly %>%
    dplyr::filter(id == "M750") %>%
    dplyr::transmute(date, value, x = seq_along(value) + stats::rnorm(dplyr::n())))
dp_train <- dp_tbl[1:270, ]
dp_test  <- dp_tbl[271:282, ]
dp_one   <- dp_test
dp_one$x[2:12] <- NA
dp_msg <- "returned predictions for 1 of 12 rows"

test_that("a single prediction is not repeated for the rows that the engine left out", {

    skip_if_not_installed("kernlab")
    spec <- parsnip::svm_rbf("regression") %>% parsnip::set_engine("kernlab")
    fits <- list(
        withr::with_seed(1, parsnip::fit(spec, value ~ date + x, dp_train)),
        withr::with_seed(1, workflows::workflow(value ~ x, spec) %>% parsnip::fit(dp_train))
    )
    for (fit in fits) {
        expect_error(fc_forecast(fc_table(fit), new_data = dp_one), dp_msg)
        utils::capture.output(expect_error(
            suppressMessages(fc_calibrate(fc_table(fit), dp_one)), dp_msg
        ))
        # One row, and rows without missing values
        expect_equal(nrow(fc_forecast(fc_table(fit), new_data = dp_test[1, ])), 1)
        expect_equal(
            fc_forecast(fc_table(fit), new_data = dp_test)$.value,
            unname(predict(fit, dp_test)$.pred)
        )
    }

    # Other models of the table keep their forecasts
    lm_fit <- parsnip::linear_reg() %>% parsnip::set_engine("lm") %>% parsnip::fit(value ~ date, dp_train)
    expect_warning(
        fcast <- fc_forecast(fc_table(lm_fit, fits[[1]]), new_data = dp_one),
        class = "fc_models_failed"
    )
    expect_equal(unique(fcast$.model_id), 1)
})

test_that("recursive models do not repeat a single prediction either", {

    skip_if_not_installed("kernlab")
    lag_fun <- function(data) dplyr::mutate(data, lag12 = dplyr::lag(value, 12))
    train   <- tidyr::drop_na(lag_fun(dp_train))
    fit     <- withr::with_seed(1,
        parsnip::svm_rbf("regression") %>% parsnip::set_engine("kernlab") %>%
            parsnip::fit(value ~ x + lag12, train)
    )
    rec_fit <- recursive(fit, transform = lag_fun, train_tail = utils::tail(dp_train, 12), chunk_size = 12)
    future  <- dplyr::bind_rows(dp_train, dplyr::mutate(dp_test, value = NA)) %>%
        lag_fun() %>%
        utils::tail(12)

    expect_equal(nrow(fc_forecast(fc_table(rec_fit), new_data = future)), 12)
    future$x[2:12] <- NA
    expect_error(suppressWarnings(fc_forecast(fc_table(rec_fit), new_data = future)), dp_msg)
})
