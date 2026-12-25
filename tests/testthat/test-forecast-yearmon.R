# vctrs cannot fill a yearmon or yearqtr column with missing values. Forecasts
# of one model were bound to an empty table, which needs that.

fym_data <- function(convert, by = "month") {
    data.frame(
        date  = seq(as.Date("2010-01-01"), by = by, length.out = 60),
        value = 100 + 1:60 + 10 * sin(1:60 * pi / 6),
        z     = 1:60
    ) %>%
        dplyr::mutate(date = convert(date)) %>%
        tibble::as_tibble()
}
fym_naive <- function(data) {
    suppressMessages(naive_reg() %>% parsnip::set_engine("naive") %>% parsnip::fit(value ~ date, data))
}

test_that("fc_forecast() works for one model with a yearmon or yearqtr index", {
    skip_if_not_installed("zoo")

    run <- function(convert, by, calibrate) {
        data  <- fym_data(convert, by)
        test  <- data[49:60, ]
        table <- fc_table(parsnip::linear_reg() %>% parsnip::set_engine("lm") %>%
            parsnip::fit(value ~ date, data[1:48, ]))
        if (calibrate) table <- fc_calibrate(table, test)
        suppressWarnings(fc_forecast(table, new_data = test, actual_data = data))
    }
    cases <- list(list(zoo::as.yearmon, "month"), list(zoo::as.yearqtr, "quarter"))
    for (case in cases) {
        for (calibrate in c(FALSE, TRUE)) {
            res <- run(case[[1]], case[[2]], calibrate)
            expect_s3_class(res$.index, class(case[[1]](Sys.Date())))
            expect_equal(nrow(res), 72)
            expect_false(anyNA(res$.value))
            expect_identical(calibrate, ".conf_lo" %in% names(res) && !all(is.na(res$.conf_lo)))
        }
    }
})

test_that("a failed model does not stop the forecasts of the others with a yearmon index", {
    skip_if_not_installed("zoo")

    results <- lapply(list(as.Date, zoo::as.yearmon), function(convert) {
        data   <- fym_data(convert)
        good   <- fym_naive(data[1:48, ])
        failed <- parsnip::linear_reg() %>% parsnip::set_engine("lm") %>% parsnip::fit(value ~ z, data[1:48, ])
        expect_warning(
            res <- fc_forecast(fc_table(good, failed, good), new_data = data[49:60, c("date", "value")]),
            class = "fc_models_failed"
        )
        res
    })
    expect_equal(unique(results[[2]]$.model_id), c(1L, 3L))
    expect_equal(results[[2]]$.value, results[[1]]$.value)
})

test_that("a nested refit keeps the forecasts of one model with a yearmon index", {
    skip_if_not_installed("zoo")

    data   <- fym_data(zoo::as.yearmon)[c("date", "value")]
    nested <- tibble::tibble(
        id           = "A",
        .actual_data = list(data[1:54, ]),
        .future_data = list(dplyr::mutate(data[55:60, ], value = NA_real_))
    ) %>%
        split_nested_timeseries(.length_test = 6)
    wflw <- workflows::workflow() %>%
        workflows::add_model(naive_reg() %>% parsnip::set_engine("naive")) %>%
        workflows::add_recipe(recipes::recipe(value ~ date, data[1:48, ]))

    fit   <- suppressMessages(fc_nested_fit(nested, wflw))
    refit <- suppressMessages(fc_nested_refit(fit))
    expect_equal(nrow(extract_nested_error_report(refit)), 0)
    fcast <- extract_nested_future_forecast(refit)
    expect_equal(sum(fcast$.key == "prediction"), 6)
})
