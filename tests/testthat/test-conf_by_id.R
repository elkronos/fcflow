test_that("Confidence and Accuracy by ID", {

    skip_if_quick()
    skip_on_cran()
    skip_if_not_installed("xgboost")

    # Data
    data <- walmart_sales_weekly %>%
        dplyr::select(ID = id, date = Date, value = Weekly_Sales)

    splits <- data %>% time_series_split(assess = "3 months", cumulative = TRUE)

    rec_obj <- recipes::recipe(value ~ ., rsample::training(splits)) %>%
        step_timeseries_signature(date) %>%
        recipes::step_rm(date) %>%
        recipes::step_zv(recipes::all_predictors()) %>%
        recipes::step_dummy(recipes::all_nominal_predictors(), one_hot = TRUE)


    wflw_xgb <- workflows::workflow() %>%
        workflows::add_model(
            boost_tree("regression") %>% parsnip::set_engine("xgboost")
        ) %>%
        workflows::add_recipe(rec_obj) %>%
        fit(rsample::training(splits))


    # A second, different model: each model must get its own residuals
    rec_lm <- recipes::recipe(value ~ ID + date, rsample::training(splits)) %>%
        recipes::step_mutate(ID = droplevels(ID), trend = as.numeric(date)) %>%
        recipes::step_rm(date) %>%
        recipes::step_dummy(ID)

    wflw_lm <- workflows::workflow() %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        workflows::add_recipe(rec_lm) %>%
        fit(rsample::training(splits))

    model_tbl <- fc_table(
        wflw_xgb,
        wflw_lm
    )


    # CALIBRATION BY ID ----

    test_data <- rsample::testing(splits) %>% dplyr::arrange(ID, date)

    calib_tbl <- model_tbl %>%
        fc_calibrate(new_data = test_data, id = "ID")

    for (i in 1:2) {
        df <- calib_tbl$.calibration_data[[i]]

        expect_named(df, c("date", ".actual", ".prediction", ".residuals", "ID"))

        expect_equal(
            df %>% dplyr::select(ID, date, value = .actual),
            test_data
        )
    }
    expect_false(isTRUE(all.equal(
        calib_tbl$.calibration_data[[1]]$.residuals,
        calib_tbl$.calibration_data[[2]]$.residuals
    )))

    # ACCURACY BY ID ----

    # Pooling the series makes MASE depend on row order, which is warned about.
    # The warning is throttled, so show it even if an earlier call showed it.
    rlang::local_options(rlib_warning_verbosity = "verbose")
    expect_warning(
        df_1 <- calib_tbl %>% fc_accuracy(acc_by_id = FALSE),
        "pools them"
    )

    df_1_ncol <- ncol(df_1)
    df_1_nrow <- nrow(df_1)

    expect_equal(df_1_nrow, 2)

    df_2 <- calib_tbl %>% fc_accuracy(acc_by_id = TRUE)

    df_2_ncol <- ncol(df_2)
    df_2_nrow <- nrow(df_2)

    expect_equal(df_2_ncol, df_1_ncol + 1)
    expect_equal(df_2_nrow, 7 * 2)


    # FORECAST CONF INTERVAL BY ID ----

    forecast_tbl <- calib_tbl %>%
        fc_forecast(
            new_data    = rsample::testing(splits),
            actual_data = NULL,
            conf_by_id  = TRUE
        )

    expect_named(
        forecast_tbl,
        c(".model_id", ".model_desc", ".key", ".index", ".value", ".conf_lo", ".conf_hi", "ID")
    )

    # Each model and series gets the normal interval of its own residuals
    expected_hi <- purrr::map_dbl(seq_len(nrow(forecast_tbl)), function(row) {
        cal <- calib_tbl$.calibration_data[[forecast_tbl$.model_id[row]]]
        res <- cal$.residuals[cal$ID == forecast_tbl$ID[row]]
        stats::qnorm(0.975, mean = forecast_tbl$.value[row], sd = stats::sd(c(res, -res)))
    })
    expect_equal(forecast_tbl$.conf_hi, expected_hi)

})


# INTERVALS AND FALLBACKS WITH TWO DIFFERENT MODELS ----

# Monthly series a, and series b with twice its values
cbi_panel <- dplyr::bind_rows(
    tibble::tibble(
        id    = "a",
        date  = seq(as.Date("1949-01-01"), by = "month", length.out = 144),
        value = as.numeric(datasets::AirPassengers)
    ),
    tibble::tibble(
        id    = "b",
        date  = seq(as.Date("1949-01-01"), by = "month", length.out = 144),
        value = 2 * as.numeric(datasets::AirPassengers)
    )
)
cbi_train <- dplyr::filter(cbi_panel, date <= as.Date("1958-12-01"))
cbi_test  <- dplyr::filter(cbi_panel, date >= as.Date("1959-01-01"))

# A trend model and a trend and month model, so the residuals differ
cbi_models <- function(train) {
    fc_table(
        parsnip::linear_reg() %>%
            parsnip::set_engine("lm") %>%
            parsnip::fit(value ~ as.numeric(date) + id, data = train),
        parsnip::linear_reg() %>%
            parsnip::set_engine("lm") %>%
            parsnip::fit(value ~ as.numeric(date) + factor(format(date, "%m")) + id, data = train)
    )
}

# The interval of a value from finite residuals, written out from the
# documented formulas
cbi_bounds <- function(value, residuals, level, method) {
    r <- residuals[is.finite(residuals)]
    if (method == "conformal_default") {
        s <- stats::sd(c(r, -r))
        return(cbind(
            lo = stats::qnorm((1 - level) / 2, mean = value, sd = s),
            hi = stats::qnorm((1 + level) / 2, mean = value, sd = s)
        ))
    }
    q <- sort(abs(r))[min(ceiling(level * (length(r) + 1) - 1e-8), length(r))]
    cbind(lo = value - q, hi = value + q)
}

# Expected bounds of every prediction row: the residuals of its model, and of
# its series when `by_id`
cbi_expected <- function(fcast, calib_tbl, level, method, by_id) {
    out <- matrix(NA_real_, nrow(fcast), 2, dimnames = list(NULL, c("lo", "hi")))
    pred <- which(fcast$.key == "prediction")
    for (row in pred) {
        cal <- calib_tbl$.calibration_data[[fcast$.model_id[row]]]
        res <- if (by_id) cal$.residuals[cal$id == fcast$id[row]] else cal$.residuals
        out[row, ] <- cbi_bounds(fcast$.value[row], res, level, method)
    }
    out
}

test_that("intervals use each model's residuals, by series with conf_by_id", {

    model_tbl <- cbi_models(cbi_train)
    calib_tbl <- fc_calibrate(model_tbl, new_data = cbi_test, id = "id")

    expect_false(isTRUE(all.equal(
        calib_tbl$.calibration_data[[1]]$.residuals,
        calib_tbl$.calibration_data[[2]]$.residuals
    )))

    for (method in c("conformal_default", "conformal_split")) {
        widths <- list()
        for (level in c(0.8, 0.95)) {
            for (by_id in c(FALSE, TRUE)) {
                fcast <- fc_forecast(
                    calib_tbl, new_data = cbi_test, actual_data = cbi_panel,
                    conf_interval = level, conf_method = method, conf_by_id = by_id
                )
                pred <- fcast$.key == "prediction"
                expected <- cbi_expected(fcast, calib_tbl, level, method, by_id)

                expect_equal(fcast$.conf_lo[pred], expected[pred, "lo"])
                expect_equal(fcast$.conf_hi[pred], expected[pred, "hi"])
                expect_true(all(is.na(fcast$.conf_lo[!pred])))

                # Every prediction lies inside its interval
                expect_true(all(fcast$.conf_lo[pred] <= fcast$.value[pred]))
                expect_true(all(fcast$.value[pred] <= fcast$.conf_hi[pred]))

                widths[[paste(level, by_id)]] <- fcast$.conf_hi[pred] - fcast$.conf_lo[pred]
            }
        }
        # A 95% interval is wider than an 80% interval on every row
        expect_true(all(widths[["0.95 FALSE"]] > widths[["0.8 FALSE"]]))
        expect_true(all(widths[["0.95 TRUE"]] > widths[["0.8 TRUE"]]))
    }
})

test_that("conf_by_id falls back to each model's global interval", {

    model_tbl <- cbi_models(cbi_train)

    # Calibration without id: a warning, then the global interval of each model
    calib_tbl <- fc_calibrate(model_tbl, new_data = cbi_test)
    for (method in c("conformal_default", "conformal_split")) {
        expect_warning(
            fcast <- fc_forecast(
                calib_tbl, new_data = cbi_test, conf_by_id = TRUE, conf_method = method
            ),
            "not detected"
        )
        expected <- cbi_expected(fcast, calib_tbl, 0.95, method, by_id = FALSE)
        expect_equal(fcast$.conf_hi, expected[, "hi"])
        expect_false(attr(fcast, "conf_by_id"))
    }

    # Forecast rows without an id (h on single-series models): the same
    m750 <- timetk::m4_monthly %>% dplyr::filter(id == "M750")
    m750_train <- dplyr::filter(m750, date < as.Date("2013-01-01"))
    m750_test  <- dplyr::filter(m750, date >= as.Date("2013-01-01"))
    single_tbl <- fc_table(
        parsnip::linear_reg() %>%
            parsnip::set_engine("lm") %>%
            parsnip::fit(value ~ as.numeric(date), data = m750_train),
        parsnip::linear_reg() %>%
            parsnip::set_engine("lm") %>%
            parsnip::fit(value ~ as.numeric(date) + factor(format(date, "%m")), data = m750_train)
    )
    calib_single <- suppressMessages(fc_calibrate(single_tbl, new_data = m750_test, id = "id"))

    expect_warning(
        fcast <- fc_forecast(calib_single, h = 6, actual_data = m750, conf_by_id = TRUE),
        "no 'id' values"
    )
    pred <- fcast$.key == "prediction"
    expect_equal(sum(pred), 12)
    for (row in which(pred)) {
        res <- calib_single$.calibration_data[[fcast$.model_id[row]]]$.residuals
        expect_equal(
            fcast$.conf_hi[row],
            stats::qnorm(0.975, mean = fcast$.value[row], sd = stats::sd(c(res, -res)))
        )
    }
})

test_that("an NA actual value is left out of the interval of its model and series only", {

    model_tbl <- cbi_models(cbi_train)

    # One missing actual value in series a: model 1 and model 2 each lose
    # one residual of series a
    test_na <- cbi_test
    test_na$value[3] <- NA
    calib_tbl <- fc_calibrate(model_tbl, new_data = test_na, id = "id")
    expect_equal(sum(is.na(calib_tbl$.calibration_data[[1]]$.residuals)), 1)

    expect_warning(
        fcast <- fc_forecast(calib_tbl, new_data = cbi_test, conf_by_id = TRUE),
        "Dropped 2 NA or infinite calibration residual\\(s\\) before computing intervals for: model 1 \\(a\\), model 2 \\(a\\)."
    )
    expected <- cbi_expected(fcast, calib_tbl, 0.95, "conformal_default", by_id = TRUE)
    expect_equal(fcast$.conf_lo, expected[, "lo"])
    expect_false(anyNA(fcast$.conf_lo))
})
