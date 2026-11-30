# User columns named like the columns of a forecast or of the predictions
#
# keep_data = TRUE, and conf_by_id = TRUE, bind the columns of new_data and
# actual_data to the forecast columns. Columns with the name of a forecast
# column are kept under a new name (`.value` as `data.value`), and the
# forecast columns do not change.

fcn_forecast_cols <- c(".model_id", ".model_desc", ".key", ".index", ".value", ".conf_lo", ".conf_hi")
fcn_names <- c(fcn_forecast_cols, ".nested.col")

fcn_single <- tibble::tibble(
    date  = seq(as.Date("2020-01-01"), by = "month", length.out = 36),
    value = round(100 + 2 * (1:36) + 10 * sin(2 * pi * (1:36) / 12), 2)
)
fcn_train <- fcn_single[1:30, ]
fcn_test  <- fcn_single[31:36, ]

fcn_panel <- dplyr::bind_rows(
    dplyr::mutate(fcn_single, id = "a", .before = 1),
    dplyr::mutate(fcn_single, id = "b", value = value + 50, .before = 1)
)
fcn_panel_train <- fcn_panel[fcn_panel$date <= as.Date("2022-06-01"), ]
fcn_panel_test  <- fcn_panel[fcn_panel$date >  as.Date("2022-06-01"), ]

fcn_add <- function(data, name) {
    data[[name]] <- 1000 + seq_len(nrow(data))
    data
}

fcn_single_tbl <- function() {
    fc_table(
        parsnip::linear_reg() %>%
            parsnip::set_engine("lm") %>%
            parsnip::fit(value ~ as.numeric(date), data = fcn_train),
        naive_reg(seasonal_period = 12) %>%
            parsnip::set_engine("snaive") %>%
            parsnip::fit(value ~ date, data = fcn_train)
    )
}

fcn_panel_tbl <- function() {
    fc_table(
        parsnip::linear_reg() %>%
            parsnip::set_engine("lm") %>%
            parsnip::fit(value ~ as.numeric(date), data = fcn_panel_train),
        window_reg(id = "id", window_size = 3) %>%
            parsnip::set_engine("window_function") %>%
            parsnip::fit(value ~ date + id, data = fcn_panel_train)
    )
}

test_that("keep_data keeps user columns named like forecast columns under a new name", {

    cal      <- fc_calibrate(fcn_single_tbl(), new_data = fcn_test)
    expected <- fc_forecast(cal, new_data = fcn_test, actual_data = fcn_single, keep_data = TRUE)

    for (nm in fcn_names) {
        new_data    <- fcn_add(fcn_test, nm)
        actual_data <- fcn_add(fcn_single, nm)
        kept        <- paste0("data", nm)

        expect_warning(
            fcast <- fc_forecast(cal, new_data = new_data, actual_data = actual_data, keep_data = TRUE),
            kept, fixed = TRUE, info = nm
        )

        expect_equal(names(fcast), c(names(expected), kept), info = nm)
        expect_equal(fcast[names(expected)], expected, ignore_attr = TRUE, info = nm)

        # The user's values: actual rows from actual_data, prediction rows from new_data
        expect_equal(fcast[[kept]][fcast$.key == "actual"], actual_data[[nm]], info = nm)
        expect_equal(
            fcast[[kept]][fcast$.key == "prediction"],
            rep(new_data[[nm]], 2),
            info = nm
        )
    }
})

test_that("conf_by_id ignores user columns named like forecast columns", {

    cal      <- fc_calibrate(fcn_panel_tbl(), new_data = fcn_panel_test, id = "id")
    expected <- fc_forecast(cal, new_data = fcn_panel_test, actual_data = fcn_panel, conf_by_id = TRUE)
    expected_keep <- fc_forecast(
        cal, new_data = fcn_panel_test, actual_data = fcn_panel, conf_by_id = TRUE, keep_data = TRUE
    )

    for (nm in fcn_names) {
        new_data    <- fcn_add(fcn_panel_test, nm)
        actual_data <- fcn_add(fcn_panel, nm)

        # Without keep_data, the user's columns are not returned: no warning
        expect_no_warning(
            fcast <- fc_forecast(cal, new_data = new_data, actual_data = actual_data, conf_by_id = TRUE)
        )
        expect_equal(fcast, expected, info = nm)

        expect_warning(
            fcast_keep <- fc_forecast(
                cal, new_data = new_data, actual_data = actual_data, conf_by_id = TRUE, keep_data = TRUE
            ),
            paste0("data", nm), fixed = TRUE, info = nm
        )
        expect_equal(fcast_keep[names(expected_keep)], expected_keep, ignore_attr = TRUE, info = nm)
        expect_true(paste0("data", nm) %in% names(fcast_keep), info = nm)
    }
})

test_that("a column with the new name already in the data gets another prefix", {

    cal <- fc_calibrate(fcn_single_tbl(), new_data = fcn_test)
    new_data <- fcn_add(fcn_add(fcn_test, ".value"), "data.value")
    actual_data <- fcn_add(fcn_add(fcn_single, ".value"), "data.value")

    expect_warning(
        fcast <- fc_forecast(cal, new_data = new_data, actual_data = actual_data, keep_data = TRUE),
        "datadata.value", fixed = TRUE
    )
    expect_true(all(c(".value", "data.value", "datadata.value") %in% names(fcast)))
    expect_equal(sum(names(fcast) == ".value"), 1)
    expect_equal(fcast$data.value[fcast$.key == "actual"], actual_data$data.value)
    expect_equal(fcast$datadata.value[fcast$.key == "actual"], actual_data$.value)
})

test_that("a column renamed in new_data and in actual_data gets the same new name in both", {

    # `data.value` is only in new_data, so `.value` cannot become `data.value`
    # in actual_data either: one forecast column holds one user column
    wflw <- workflows::workflow() %>%
        workflows::add_recipe(
            recipes::recipe(value ~ date, data = fcn_train) %>%
                recipes::step_mutate(date = as.numeric(date))
        ) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        parsnip::fit(fcn_train)
    tables <- list(
        model_fit = fcn_single_tbl(),
        workflow  = fc_table(wflw)
    )

    new_data    <- dplyr::mutate(fcn_test, .value = -1, data.value = -2)
    actual_data <- dplyr::mutate(fcn_single, .value = -1)

    for (kind in names(tables)) {
        cal <- fc_calibrate(tables[[kind]], new_data = fcn_test)
        expect_warning(
            fcast <- fc_forecast(cal, new_data = new_data, actual_data = actual_data, keep_data = TRUE),
            "`.value` as `datadata.value`", fixed = TRUE, info = kind
        )
        actual <- fcast$.key == "actual"
        expect_equal(sum(actual), nrow(actual_data), info = kind)
        expect_true(all(fcast$datadata.value == -1), info = kind)
        expect_true(all(is.na(fcast$data.value[actual])), info = kind)
        expect_true(all(fcast$data.value[!actual] == -2), info = kind)
    }

    # conf_by_id = TRUE keeps the columns of new_data under the same names
    cal <- fc_calibrate(fcn_panel_tbl(), new_data = fcn_panel_test, id = "id")
    expect_warning(
        fcast <- fc_forecast(
            cal,
            new_data    = dplyr::mutate(fcn_panel_test, .value = -1, data.value = -2),
            actual_data = dplyr::mutate(fcn_panel, .value = -1),
            conf_by_id  = TRUE,
            keep_data   = TRUE
        ),
        "`.value` as `datadata.value`", fixed = TRUE
    )
    actual <- fcast$.key == "actual"
    expect_equal(sum(actual), nrow(fcn_panel))
    expect_true(all(fcast$datadata.value == -1))
    expect_true(all(is.na(fcast$data.value[actual])))
    expect_true(all(fcast$data.value[!actual] == -2))
})

test_that("user columns named .pred or .pred_res do not change calibration or forecasts", {

    tbl      <- fcn_single_tbl()
    cal      <- fc_calibrate(tbl, new_data = fcn_test)
    expected <- list(
        accuracy = fc_accuracy(cal),
        forecast = fc_forecast(cal, new_data = fcn_test, actual_data = fcn_single)
    )

    for (nm in c(".pred", ".pred_res")) {
        for (as_kind in list(tibble::as_tibble, as.data.frame)) {
            new_data    <- as_kind(fcn_add(fcn_test, nm))
            actual_data <- as_kind(fcn_add(fcn_single, nm))

            cal_nm <- fc_calibrate(tbl, new_data = new_data)
            expect_equal(cal_nm$.calibration_data, cal$.calibration_data, info = nm)
            expect_equal(fc_accuracy(cal_nm), expected$accuracy, info = nm)
            expect_equal(
                fc_forecast(cal_nm, new_data = new_data, actual_data = actual_data),
                expected$forecast,
                info = nm
            )
        }
    }
})

test_that("a recipe predictor named .pred or .pred_res does not change the actual values", {

    # The same predictor under a plain name gives the expected results. The
    # actual values come from the outcome, and the predictions from the
    # model, whatever the name of its predictor.
    fcn_x <- function(data, name) {
        data[[name]] <- round(10 * cos(seq_len(nrow(data))), 2)
        data
    }
    fcn_wflw <- function(train, date_predictor) {
        rec <- recipes::recipe(value ~ ., data = train) %>%
            recipes::step_naomit(recipes::all_predictors(), skip = FALSE)
        # Without a date predictor, the dates come from new_data
        if (!date_predictor) rec <- recipes::step_mutate(rec, date = as.numeric(date))
        workflows::workflow() %>%
            workflows::add_recipe(rec) %>%
            workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
            parsnip::fit(train)
    }
    fcn_results <- function(name, date_predictor) {
        data <- fcn_x(fcn_single, name)
        test <- data[31:36, ]
        # A missing predictor in actual_data: the recipe drops that row, and
        # the forecast fills it to keep every actual row
        data_na <- data
        data_na[[name]][5] <- NA
        tbl <- fc_table(fcn_wflw(data[1:30, ], date_predictor))
        cal <- fc_calibrate(tbl, new_data = test)
        list(
            calibration = cal$.calibration_data,
            accuracy    = fc_accuracy(cal),
            new_data    = fc_forecast(cal, new_data = test),
            actual_data = fc_forecast(cal, new_data = test, actual_data = data),
            actual_na   = fc_forecast(tbl, new_data = test, actual_data = data_na)
        )
    }

    for (date_predictor in c(TRUE, FALSE)) {
        expected <- fcn_results("x", date_predictor)
        actual   <- expected$actual_data$.key == "actual"
        expect_equal(expected$actual_data$.value[actual], fcn_single$value)
        expect_equal(expected$actual_na$.value[actual], fcn_single$value)
        expect_equal(expected$calibration[[1]]$.actual, fcn_test$value)

        for (nm in c(".pred", ".pred_res")) {
            info <- paste(nm, "date predictor:", date_predictor)
            got  <- fcn_results(nm, date_predictor)
            expect_equal(got, expected, info = info)
        }
    }
})

test_that("conf_by_id = TRUE keeps the columns found only in actual_data, as the warning says", {

    cal <- fc_calibrate(fcn_panel_tbl(), new_data = fcn_panel_test, id = "id")

    for (as_kind in list(tibble::as_tibble, as.data.frame)) {
        new_data    <- as_kind(fcn_panel_test)
        # A plain column and one named like a forecast column, not in new_data
        actual_data <- as_kind(fcn_add(fcn_add(fcn_panel, "extra"), ".conf_hi"))

        fcasts <- list()
        for (by_id in c(FALSE, TRUE)) {
            info <- paste("conf_by_id:", by_id, "data frame:", !tibble::is_tibble(new_data))
            expect_warning(
                fcast <- fc_forecast(
                    cal, new_data = new_data, actual_data = actual_data,
                    conf_by_id = by_id, keep_data = TRUE
                ),
                "`.conf_hi` as `data.conf_hi`", fixed = TRUE, info = info
            )
            actual <- fcast$.key == "actual"
            expect_true(all(c("extra", "data.conf_hi") %in% names(fcast)), info = info)
            expect_equal(fcast$extra[actual], actual_data$extra, info = info)
            expect_equal(fcast$data.conf_hi[actual], actual_data$.conf_hi, info = info)
            expect_true(all(is.na(fcast$extra[!actual])), info = info)
            fcasts[[as.character(by_id)]] <- fcast
        }

        # The same columns with and without intervals by id
        expect_setequal(names(fcasts[["TRUE"]]), names(fcasts[["FALSE"]]))
    }
})
