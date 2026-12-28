# A recipe that removes every row of new_data makes the model fail

ar_tbl <- withr::with_seed(1, timetk::m4_monthly %>%
    dplyr::filter(id == "M750") %>%
    dplyr::transmute(date, value, x = seq_along(value) + stats::rnorm(dplyr::n())))
ar_train  <- ar_tbl[1:270, ]
ar_test   <- ar_tbl[271:282, ]
ar_future <- dplyr::mutate(ar_test, x = NA_real_)
ar_spec   <- parsnip::linear_reg() %>% parsnip::set_engine("lm")
ar_msg    <- "removed every row"

ar_lm <- parsnip::fit(ar_spec, value ~ date, ar_train)
ar_wf <- function(keep_date) {
    rec <- recipes::recipe(value ~ date + x, ar_train) %>% recipes::step_naomit(x, skip = FALSE)
    if (!keep_date) rec <- recipes::step_rm(rec, date)
    workflows::workflow(rec, ar_spec) %>% parsnip::fit(ar_train)
}

test_that("a model whose recipe removes every row is reported", {

    for (keep_date in c(TRUE, FALSE)) {
        wflw   <- ar_wf(keep_date)
        tables <- list(fc_table(ar_lm, wflw), fc_table(wflw, ar_lm))
        for (i in 1:2) {
            for (tbl in list(tables[[i]], fc_calibrate(tables[[i]], ar_test))) {
                expect_warning(
                    fcast <- fc_forecast(tbl, new_data = ar_future, actual_data = ar_train),
                    ar_msg
                )
                pred <- fcast[fcast$.key == "prediction", ]
                expect_equal(unique(pred$.model_id), i)
                expect_equal(nrow(pred), 12)
                expect_equal(sum(fcast$.key == "actual"), 270)
            }
        }

        # Alone, it stops with the reason
        alone <- fc_table(wflw)
        expect_error(fc_forecast(alone, new_data = ar_future), ar_msg)
        expect_error(fc_forecast(alone, new_data = ar_future, actual_data = ar_train), ar_msg)
        expect_error(fc_forecast(fc_calibrate(alone, ar_test), new_data = ar_future), ar_msg)

        # One row left is a forecast
        partial      <- ar_future
        partial$x[4] <- 274
        expect_equal(fc_forecast(alone, new_data = partial)$.index, partial$date[4])
    }

    # Calibration reports it as well
    utils::capture.output(expect_warning(
        cal <- suppressMessages(fc_calibrate(fc_table(ar_lm, ar_wf(TRUE)), ar_future)),
        ar_msg
    ))
    expect_equal(is.na(cal$.type), c(FALSE, TRUE))
})

test_that("new_data without rows still gives a forecast without rows", {
    fcast <- fc_forecast(fc_table(ar_wf(TRUE)), new_data = ar_test[0, ])
    expect_equal(nrow(fcast), 0)
})
