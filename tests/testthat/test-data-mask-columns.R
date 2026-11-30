# User columns named like local variables of the package
#
# dplyr verbs look up a name among the columns of the data before the
# variables of the calling function. These tests add a column for each local
# variable that R/ uses inside a verb and expect the same results as without
# them, for tibbles and plain data frames.

dmc_locals <- c(
    "x", "d", "idx", "calibration_list", "results", "acc_results", "ids", ".set",
    "id_subset", "split_list"
)

dmc_add_locals <- function(data) {
    for (nm in dmc_locals) data[[nm]] <- 1000 + seq_len(nrow(data))
    data
}

# Drop the added columns, also inside list columns of data frames, the
# fitted models and the run times
dmc_drop <- function(x) {
    if (!is.data.frame(x)) return(x)
    attr(x, "time_elapsed") <- NULL
    x <- x[setdiff(names(x), c(dmc_locals, ".model"))]
    for (nm in names(x)) {
        if (is.list(x[[nm]])) x[[nm]] <- lapply(x[[nm]], dmc_drop)
    }
    x
}

dmc_kinds <- list(tibble = tibble::as_tibble, data.frame = as.data.frame)

# Monthly series and a panel of two of them
dmc_single <- tibble::tibble(
    date  = seq(as.Date("2020-01-01"), by = "month", length.out = 40),
    value = round(100 + 1:40 + 5 * sin(1:40), 2)
)
dmc_train <- dmc_single[1:34, ]
dmc_test  <- dmc_single[35:40, ]

dmc_panel <- dplyr::bind_rows(
    dplyr::mutate(dmc_single, id = "a"),
    dplyr::mutate(dmc_single, id = "b", value = 2 * value)
)
dmc_panel_train <- dmc_panel[dmc_panel$date <= as.Date("2022-10-01"), ]
dmc_panel_test  <- dmc_panel[dmc_panel$date >  as.Date("2022-10-01"), ]

dmc_tables <- function() {
    fit_lm <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ as.numeric(date), data = dmc_train)
    wflw <- workflows::workflow() %>%
        workflows::add_recipe(
            recipes::recipe(value ~ date, data = dmc_train) %>%
                recipes::step_mutate(t = as.numeric(date)) %>%
                recipes::step_rm(date)
        ) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        parsnip::fit(dmc_train)
    fit_snaive <- naive_reg(seasonal_period = 12) %>%
        parsnip::set_engine("snaive") %>%
        parsnip::fit(value ~ date, data = dmc_train)

    panel_lm <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ as.numeric(date) + id, data = dmc_panel_train)
    panel_window <- window_reg(id = "id", window_size = 3) %>%
        parsnip::set_engine("window_function") %>%
        parsnip::fit(value ~ date + id, data = dmc_panel_train)

    list(
        single = fc_table(fit_lm, wflw, fit_snaive),
        panel  = fc_table(panel_lm, panel_window)
    )
}

test_that("P3-13: calibration, accuracy and forecasts ignore columns named like locals", {

    tbls <- dmc_tables()

    for (kind in names(dmc_kinds)) {
        as_kind <- dmc_kinds[[kind]]

        run <- function(add) {
            test   <- as_kind(add(dmc_test))
            actual <- as_kind(add(dmc_single))
            cal    <- fc_calibrate(tbls$single, new_data = test)
            refit  <- fc_refit(cal, data = actual)
            list(
                calibrate     = cal,
                accuracy      = fc_accuracy(cal),
                forecast      = fc_forecast(cal, new_data = test, actual_data = actual),
                forecast_keep = fc_forecast(cal, new_data = test, actual_data = actual, keep_data = TRUE),
                forecast_h    = fc_forecast(refit, h = 6, actual_data = actual)
            )
        }

        expected <- suppressWarnings(run(identity))
        got      <- suppressWarnings(run(dmc_add_locals))

        for (nm in names(expected)) {
            expect_equal(dmc_drop(got[[nm]]), dmc_drop(expected[[nm]]), info = paste(kind, nm))
        }

        # The kept columns hold the user's values
        keep <- got$forecast_keep
        expect_equal(
            keep$idx[keep$.key == "prediction"],
            rep(1000 + seq_len(nrow(dmc_test)), 3),
            info = kind
        )
    }
})

test_that("P3-13: calibration, accuracy and forecasts by id ignore columns named like locals", {

    tbls <- dmc_tables()

    for (kind in names(dmc_kinds)) {
        as_kind <- dmc_kinds[[kind]]

        run <- function(add) {
            test   <- as_kind(add(dmc_panel_test))
            actual <- as_kind(add(dmc_panel))
            cal    <- fc_calibrate(tbls$panel, new_data = test, id = "id")
            list(
                calibrate = cal,
                accuracy  = fc_accuracy(cal, acc_by_id = TRUE),
                forecast  = fc_forecast(cal, new_data = test, actual_data = actual, conf_by_id = TRUE),
                forecast_keep = fc_forecast(
                    cal, new_data = test, actual_data = actual, conf_by_id = TRUE, keep_data = TRUE
                )
            )
        }

        expected <- suppressWarnings(run(identity))
        got      <- suppressWarnings(run(dmc_add_locals))

        for (nm in names(expected)) {
            expect_equal(dmc_drop(got[[nm]]), dmc_drop(expected[[nm]]), info = paste(kind, nm))
        }
    }
})

test_that("P3-13: model table columns named like locals do not reach the verb fallbacks", {

    tbls <- dmc_tables()

    # A `.nested.col` column sends the tables to the dplyr fallbacks
    masked <- tbls$single
    masked$.nested.col      <- NA
    masked$calibration_list <- "x"
    masked$acc_results      <- "x"

    cal        <- fc_calibrate(tbls$single, new_data = dmc_test)
    cal_masked <- fc_calibrate(masked, new_data = dmc_test)
    expect_equal(cal_masked$.calibration_data, cal$.calibration_data)
    expect_equal(cal_masked$calibration_list, rep("x", 3))

    acc_masked <- fc_accuracy(cal_masked)
    expect_equal(acc_masked$mae, fc_accuracy(cal)$mae)
    expect_equal(acc_masked$acc_results, rep("x", 3))
})

test_that("P3-13: a model table column named results does not reach the forecast fallback", {

    tbls <- dmc_tables()
    cal  <- fc_calibrate(tbls$single, new_data = dmc_test)
    expected <- fc_forecast(cal, new_data = dmc_test, actual_data = dmc_single)

    # A `.nested.col` column sends the forecast to the dplyr fallback
    masked <- cal
    masked$.nested.col <- NA
    masked$results     <- "x"

    fcast <- fc_forecast(masked, new_data = dmc_test, actual_data = dmc_single)
    expect_equal(fcast[names(expected)], expected, ignore_attr = TRUE)
})

test_that("P3-13: residual rows never take the id values from a date column named ids", {

    # The id values come from test_data when the forecast rows do not carry
    # them. Rows that do not match stop with an error instead of filling the
    # id column with the dates.
    dates <- as.Date("2021-01-01") + 0:2
    forecast_data <- tibble::tibble(
        .key   = rep(c("actual", "prediction"), each = 3),
        .index = rep(dates, 2),
        .value = c(1, 2, 3, 1.5, 2.5, 3.5)
    )
    test_data <- data.frame(ids = as.Date("2021-01-01") + 0:3, id = c("a", "a", "b", "b"))

    expect_error(
        fcflow:::fc_model_forecast_to_residuals(forecast_data, test_data, idx_var_text = "ids", id_var_text = "id")
    )
})

# NESTED ----

dmc_nested <- function(data, id_name = "id", length_test = 6) {
    data <- dplyr::rename(data, !!id_name := id)
    id_sym <- rlang::sym(id_name)
    data %>%
        extend_timeseries(.id_var = !!id_sym, .date_var = date, .length_future = length_test) %>%
        nest_timeseries(.id_var = !!id_sym, .length_future = length_test) %>%
        split_nested_timeseries(.length_test = length_test)
}

dmc_nested_wflw <- function(train) {
    workflows::workflow() %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        workflows::add_recipe(
            recipes::recipe(value ~ date, train) %>%
                recipes::step_mutate(date_num = as.numeric(date)) %>%
                recipes::step_rm(date)
        )
}

dmc_nested_results <- function(nested) {
    train <- extract_nested_train_split(nested)
    fit   <- fc_nested_fit(nested, dmc_nested_wflw(train))
    list(
        train    = train,
        test     = extract_nested_test_split(nested, 2),
        accuracy = extract_nested_test_accuracy(fit),
        forecast = extract_nested_test_forecast(fit),
        errors   = extract_nested_error_report(fit),
        refit    = extract_nested_future_forecast(fc_nested_refit(fit))
    )
}

test_that("P3-12: nested fit, extractors and refit ignore columns named like locals", {

    skip_on_cran()

    expected <- dmc_nested_results(dmc_nested(dmc_panel))

    for (kind in names(dmc_kinds)) {
        data <- dmc_kinds[[kind]](dmc_add_locals(dmc_panel))
        got  <- dmc_nested_results(dmc_nested(data))

        expect_equal(nrow(got$errors), 0, info = kind)
        for (nm in names(expected)) {
            expect_equal(dmc_drop(got[[nm]]), dmc_drop(expected[[nm]]), info = paste(kind, nm))
        }
    }
})

test_that("P3-12: nested subsets work when the id column has the name of a local", {

    skip_on_cran()

    for (id_name in c("id_subset", ".id_subset", ".row_id", "fc_list", ".length_test")) {

        nested <- dmc_nested(dmc_panel, id_name = id_name)
        expect_equal(nrow(nested), 2, info = id_name)
        expect_false(any(purrr::map_lgl(nested$.splits, is.null)), info = id_name)

        fit <- fc_nested_fit(nested, dmc_nested_wflw(extract_nested_train_split(nested)))
        expect_equal(nrow(extract_nested_error_report(fit)), 0, info = id_name)

        # The second row of the table
        tbl_2 <- extract_nested_fc_table(fit, .row_id = 2)
        expect_equal(unique(tbl_2[[id_name]]), "b", info = id_name)

        fcast <- extract_nested_test_forecast(fit, .id_subset = "b")
        expect_equal(unique(fcast[[id_name]]), "b", info = id_name)

        refit <- fc_nested_refit(fit)
        expect_equal(nrow(extract_nested_error_report(refit)), 0, info = id_name)

        fcast_h <- fc_nested_forecast(refit, h = 3, id_subset = "a")
        expect_equal(unique(fcast_h[[id_name]]), "a", info = id_name)
        expect_equal(sum(fcast_h$.key == "prediction"), 3, info = id_name)
    }
})
