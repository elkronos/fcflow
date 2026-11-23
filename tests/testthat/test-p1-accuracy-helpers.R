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


# P1-7: update_modeltime_model() and calibration ----

test_that("update_modeltime_model() removes the replaced model's calibration", {

    calib_tbl <- modeltime_table(p1_fit_lm, p1_fit_lm_month) %>%
        modeltime_calibrate(p1_test)

    expect_message(
        updated_tbl <- update_modeltime_model(calib_tbl, 1, p1_fit_lm_month),
        "Model 1 was replaced"
    )

    expect_s3_class(updated_tbl, "mdl_time_tbl")
    expect_identical(updated_tbl$.model[[1]], p1_fit_lm_month)
    expect_true(is.na(updated_tbl$.type[1]))

    # The calibration window stays, without the old model's predictions
    cal_1 <- updated_tbl$.calibration_data[[1]]
    expect_equal(cal_1[[1]], calib_tbl$.calibration_data[[1]][[1]])
    expect_equal(cal_1$.actual, calib_tbl$.calibration_data[[1]]$.actual)
    expect_true(all(is.na(cal_1$.prediction)))
    expect_true(all(is.na(cal_1$.residuals)))

    # The other model keeps its calibration
    expect_equal(updated_tbl$.type[2], "Test")
    expect_identical(updated_tbl$.calibration_data[[2]], calib_tbl$.calibration_data[[2]])

    # An uncalibrated table is updated without a message
    expect_no_message(
        plain_tbl <- update_modeltime_model(modeltime_table(p1_fit_lm), 1, p1_fit_lm_month)
    )
    expect_identical(plain_tbl$.model[[1]], p1_fit_lm_month)
})

test_that("an updated model is still forecast with h, with NA intervals and NA accuracy", {

    calib_tbl <- modeltime_table(p1_fit_lm, p1_fit_lm_month) %>%
        modeltime_calibrate(p1_test)
    updated_tbl <- suppressMessages(update_modeltime_model(calib_tbl, 1, p1_fit_lm_month))

    expect_warning(
        fc_h <- modeltime_forecast(updated_tbl, h = "1 year"),
        "intervals are NA"
    )
    expect_equal(sum(fc_h$.model_id %in% 1), 12)
    expect_true(all(is.na(fc_h$.conf_lo[fc_h$.model_id %in% 1])))
    expect_true(all(is.finite(fc_h$.conf_lo[fc_h$.model_id %in% 2])))

    # The default forecast covers the calibration window for both models
    fc_default <- suppressWarnings(modeltime_forecast(updated_tbl, actual_data = p1_m750))
    expect_equal(sum(fc_default$.model_id %in% 1), nrow(p1_test))
    expect_equal(sum(fc_default$.model_id %in% 2), nrow(p1_test))

    # A table that holds only the updated model
    single_tbl <- modeltime_table(p1_fit_lm) %>% modeltime_calibrate(p1_test)
    single_tbl <- suppressMessages(update_modeltime_model(single_tbl, 1, p1_fit_lm_month))
    fc_single  <- suppressWarnings(modeltime_forecast(single_tbl, h = "1 year"))
    expect_equal(nrow(fc_single), 12)

    # After a refit
    refit_tbl <- modeltime_refit(updated_tbl, p1_m750)
    fc_refit  <- suppressWarnings(modeltime_forecast(refit_tbl, h = "1 year"))
    expect_equal(sum(fc_refit$.model_id %in% 1), 12)

    # Accuracy is NA, and the warning says the model was replaced
    expect_warning(
        acc_tbl <- modeltime_accuracy(updated_tbl),
        "Model 1: it was replaced", fixed = TRUE
    )
    expect_true(is.na(acc_tbl$mae[1]))
    expect_true(is.finite(acc_tbl$mae[2]))

    expect_warning(
        acc_mae <- modeltime_accuracy(updated_tbl, metric_set = yardstick::metric_set(yardstick::mae)),
        "Model 1: it was replaced", fixed = TRUE
    )
    expect_true(is.na(acc_mae$mae[1]))
})


# P1-46: argument validation in helpers ----

test_that("table helpers need a single .model_id that is in the table", {

    model_tbl <- modeltime_table(p1_fit_lm, p1_fit_lm_month, p1_fit_lm)

    expect_error(update_modeltime_model(model_tbl, 9, p1_fit_lm), "No model has")
    expect_error(update_modeltime_model(model_tbl, c(1, 2), p1_fit_lm), "single number")
    expect_error(update_modeltime_description(model_tbl, 9, "X"), "No model has")
    expect_error(update_modeltime_description(model_tbl, c(1, 2), "X"), "single number")
    expect_error(pluck_modeltime_model(model_tbl, 9), "No model has")
    expect_error(pluck_modeltime_model(model_tbl, c(1, 2)), "single number")

    expect_equal(update_modeltime_description(model_tbl, 2, "X")$.model_desc, c("LM", "X", "LM"))
    expect_identical(pluck_modeltime_model(model_tbl, 2L), p1_fit_lm_month)
})

test_that("add_modeltime_model() rejects an unknown location", {

    model_tbl <- modeltime_table(p1_fit_lm)

    expect_error(
        add_modeltime_model(model_tbl, p1_fit_lm_month, location = "Bottom"),
        "must be one of"
    )

    top_tbl <- add_modeltime_model(model_tbl, p1_fit_lm_month, location = "top")
    expect_identical(top_tbl$.model[[1]], p1_fit_lm_month)
})

test_that("create_model_grid() accepts namespaced, local and quoted functions", {

    grid <- tibble::tibble(penalty = c(0.1, 0.2))

    grid_ns <- create_model_grid(grid, parsnip::linear_reg, "glmnet")
    expect_s3_class(grid_ns$.models[[1]], "linear_reg")

    local_spec <- function(...) parsnip::linear_reg(...)
    grid_local <- create_model_grid(grid, local_spec, "glmnet")
    expect_equal(rlang::eval_tidy(grid_local$.models[[2]]$args$penalty), 0.2)

    grid_quoted <- create_model_grid(grid, "linear_reg", "glmnet")
    expect_s3_class(grid_quoted$.models[[1]], "linear_reg")

    expect_error(create_model_grid(grid, 42, "glmnet"), "f_model_spec")
})

test_that("new_modeltime_bridge() needs a named models list", {

    data <- tibble::tibble(
        date = as.Date("2020-01-01") + 0:2, .actual = 1:3, .fitted = 1:3, .residuals = 0
    )

    expect_error(new_modeltime_bridge("x_impl", list(1), data), "list names")
    expect_s3_class(new_modeltime_bridge("x_impl", list(model_1 = 1), data), "modeltime_bridge")
})

test_that("modeltime_calibrate() recalibrates a table that lost its .type column", {

    calib_tbl <- modeltime_table(p1_fit_lm) %>%
        modeltime_calibrate(p1_test)

    recal_tbl <- modeltime_calibrate(dplyr::select(calib_tbl, -.type), p1_test)

    expect_equal(
        names(recal_tbl),
        c(".model_id", ".model", ".model_desc", ".type", ".calibration_data")
    )
    expect_equal(recal_tbl$.calibration_data[[1]], calib_tbl$.calibration_data[[1]])
})

test_that("forecasting with h works when model 1 failed calibration", {

    fit_x <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        fit(value ~ x, data = dplyr::mutate(p1_train, x = seq_len(dplyr::n())))

    calib_tbl <- suppressWarnings(
        modeltime_table(fit_x, p1_fit_lm) %>% modeltime_calibrate(p1_test)
    )
    expect_false(is.data.frame(calib_tbl$.calibration_data[[1]]))

    forecast_tbl <- suppressWarnings(
        modeltime_forecast(calib_tbl, h = "1 year", actual_data = p1_m750)
    )

    expect_equal(sum(forecast_tbl$.model_id %in% 2), 12)
})


# P1-34: accuracy and residual entry points report failures and forward arguments ----

p1_fit_x <- parsnip::linear_reg() %>%
    parsnip::set_engine("lm") %>%
    fit(value ~ x, data = dplyr::mutate(p1_train, x = seq_len(dplyr::n())))

test_that("modeltime_accuracy() warns about failed models without the intermittent alert", {

    calib_tbl <- suppressWarnings(
        modeltime_table(p1_fit_x, p1_fit_lm) %>% modeltime_calibrate(p1_test)
    )

    expect_no_message(
        expect_warning(
            acc_tbl <- modeltime_accuracy(calib_tbl),
            "could not be calculated for model(s) 1.", fixed = TRUE
        )
    )

    expect_true(is.na(acc_tbl$mae[1]))
    expect_true(is.finite(acc_tbl$mae[2]))
})

test_that("modeltime_accuracy() shows the intermittent alert when MAPE is 0 / 0", {

    # The last training value is 0, so the naive forecast is 0 and the zero
    # actual values give 0 / 0 in MAPE and SMAPE and a constant-estimate rsq
    set.seed(1)
    demand <- tibble::tibble(
        date  = seq(as.Date("2015-01-01"), by = "month", length.out = 120),
        value = ifelse(stats::runif(120) < 0.7, 0, stats::rpois(120, 5))
    )
    demand$value[96] <- 0

    fit_naive <- naive_reg() %>%
        parsnip::set_engine("naive") %>%
        fit(value ~ date, data = demand[1:96, ])

    calib_tbl <- modeltime_table(fit_naive) %>%
        modeltime_calibrate(demand[97:120, ])

    expect_message(
        acc_tbl <- suppressWarnings(modeltime_accuracy(calib_tbl)),
        "possible intermittent"
    )
    expect_true(is.nan(acc_tbl$mape))
    expect_true(is.nan(acc_tbl$smape))
    expect_true(is.finite(acc_tbl$mae))
})

test_that("the accuracy warning for a model without calibration data names both causes", {

    calib_tbl <- suppressWarnings(
        modeltime_table(p1_fit_x, p1_fit_lm) %>% modeltime_calibrate(p1_test)
    )

    expect_warning(
        modeltime_accuracy(calib_tbl),
        paste0(
            "Model 1: it has no calibration data: it failed calibration ",
            "(see `modeltime_calibrate(quiet = FALSE)`) or was replaced with ",
            "`update_modeltime_model()` and needs `modeltime_calibrate()` again."
        ),
        fixed = TRUE
    )
})

test_that("modeltime_accuracy() explains a single observation when model 1 failed calibration", {

    calib_tbl <- suppressWarnings(
        modeltime_table(p1_fit_x, p1_fit_lm) %>% modeltime_calibrate(p1_test[1, ])
    )

    expect_warning(
        acc_tbl <- modeltime_accuracy(calib_tbl),
        "single forecast observation"
    )
    expect_equal(nrow(acc_tbl), 2)
})

test_that("modeltime_accuracy() and modeltime_residuals() pass quiet and ... to modeltime_calibrate()", {

    model_tbl <- modeltime_table(p1_fit_x, p1_fit_lm)

    # quiet = FALSE prints the failure report instead of the short warning
    expect_message(
        suppressWarnings(modeltime_accuracy(model_tbl, new_data = p1_test, quiet = FALSE)),
        "Calibration Failure Report"
    )
    expect_message(
        modeltime_residuals(model_tbl, new_data = p1_test, quiet = FALSE),
        "Calibration Failure Report"
    )

    # `id` reaches modeltime_calibrate()
    test_id <- dplyr::mutate(p1_test, series = "A")
    resid_tbl <- modeltime_residuals(modeltime_table(p1_fit_lm), new_data = test_id, id = "series")
    expect_true("series" %in% names(resid_tbl))
})


# P1-47: columns are selected by name ----

test_that("modeltime_residuals() finds .index by name when the table has extra columns", {

    calib_tbl <- modeltime_table(p1_fit_lm) %>%
        dplyr::mutate(.resample_results = list(tibble::tibble(a = 1))) %>%
        modeltime_calibrate(p1_test)

    resid_tbl <- modeltime_residuals(calib_tbl)

    expect_s3_class(resid_tbl$.index, "Date")
    expect_equal(resid_tbl$.type, rep("Test", nrow(p1_test)))
    expect_false("date" %in% names(resid_tbl))
})

test_that("modeltime_accuracy() warns when no metrics are returned and the table has extra columns", {

    calib_tbl <- modeltime_table(p1_fit_lm) %>%
        dplyr::mutate(.resample_results = list(tibble::tibble(a = 1))) %>%
        modeltime_calibrate(p1_test)
    calib_tbl$.calibration_data <- list(NA)

    expect_warning(modeltime_accuracy(calib_tbl), "could not be calculated")
})

test_that("modeltime_fit_workflowset() selects workflows by name", {
    skip_if_not_installed("workflowsets")

    rec <- recipes::recipe(value ~ date, p1_train) %>%
        recipes::step_mutate(date_num = as.numeric(date)) %>%
        recipes::step_rm(date)

    wfs <- workflowsets::workflow_set(
        preproc = list(rec = rec),
        models  = list(lm = parsnip::linear_reg())
    )

    # Same workflow set with its columns in another order
    wfs_reordered <- wfs[, c("info", "wflow_id", "option", "result")]
    class(wfs_reordered) <- class(wfs)

    model_tbl <- modeltime_fit_workflowset(
        wfs_reordered, p1_train,
        control = control_fit_workflowset(allow_par = FALSE)
    )

    expect_equal(model_tbl$.model_desc, "REC_LM")
    expect_s3_class(model_tbl$.model[[1]], "workflow")
    expect_true(model_tbl$.model[[1]]$trained)
})

test_that("parallel modeltime_fit_workflowset() selects workflows by name", {
    skip_on_cran()
    skip_if_not_installed("workflowsets")

    rec <- recipes::recipe(value ~ date, p1_train) %>%
        recipes::step_mutate(date_num = as.numeric(date)) %>%
        recipes::step_rm(date)

    wfs <- workflowsets::workflow_set(
        preproc = list(rec = rec),
        models  = list(lm = parsnip::linear_reg())
    )

    # An id column moved to the front pushes info to column 3
    wfs_reordered <- wfs %>% dplyr::mutate(.model_id = dplyr::row_number())
    wfs_reordered <- wfs_reordered[, c(".model_id", "wflow_id", "info", "option", "result")]
    class(wfs_reordered) <- class(wfs)

    model_tbl <- modeltime_fit_workflowset(
        wfs_reordered, p1_train,
        control = control_fit_workflowset(allow_par = TRUE, cores = 2)
    )

    expect_equal(model_tbl$.model_desc, "REC_LM")
    expect_s3_class(model_tbl$.model[[1]], "workflow")
    expect_true(model_tbl$.model[[1]]$trained)
})


# P1-15: pooled MASE ----

# Two series, A and B, in one region. The region is an id coarser than the
# series.
p1_panel_calibration <- function(id = "series") {
    panel_test <- dplyr::bind_rows(
        dplyr::mutate(p1_test, series = "A"),
        dplyr::mutate(p1_test, series = "B", value = value * 10)
    ) %>%
        dplyr::mutate(region = "R1")
    modeltime_table(p1_fit_lm) %>%
        modeltime_calibrate(panel_test, id = id)
}

test_that("modeltime_accuracy() warns when MASE pools several series", {

    # The warning is throttled. Show it on every call, so this test does not
    # depend on earlier calls in the session.
    rlang::local_options(rlib_warning_verbosity = "verbose")

    calib_tbl <- p1_panel_calibration()

    expect_warning(
        acc_pooled <- modeltime_accuracy(calib_tbl),
        "pools them"
    )

    # The pooled value itself is unchanged
    cal <- calib_tbl$.calibration_data[[1]]
    expect_equal(acc_pooled$mase, yardstick::mase_vec(cal$.actual, cal$.prediction))

    expect_no_warning(acc_by_id <- modeltime_accuracy(calib_tbl, acc_by_id = TRUE))
    expect_equal(nrow(acc_by_id), 2)

    # No id, but repeated timestamps
    calib_no_id <- p1_panel_calibration(id = NULL)
    expect_warning(modeltime_accuracy(calib_no_id), "pools them")

    # Without MASE in the metric set there is nothing to warn about
    expect_no_warning(
        modeltime_accuracy(calib_tbl, metric_set = yardstick::metric_set(yardstick::mae))
    )

    # A single series does not warn
    calib_single <- modeltime_table(p1_fit_lm) %>%
        modeltime_calibrate(p1_test)
    expect_no_warning(modeltime_accuracy(calib_single))
})

test_that("the pooled-MASE warning of a global model is shown once per R session", {

    rlang::local_options(rlib_warning_verbosity = NULL)

    calib_tbl   <- p1_panel_calibration()
    calib_no_id <- p1_panel_calibration(id = NULL)

    # The first call warns unless an earlier call in this session did. A call
    # wrapped in suppressWarnings() uses up that one showing.
    suppressWarnings(modeltime_accuracy(calib_tbl))
    expect_no_warning(modeltime_accuracy(calib_tbl))
    expect_no_warning(modeltime_accuracy(calib_no_id))

    # With verbose warnings it is shown on every call, with rlang's note on
    # how often it is shown otherwise
    rlang::local_options(rlib_warning_verbosity = "verbose")
    for (i in 1:2) {
        w <- tryCatch(modeltime_accuracy(calib_tbl), warning = function(w) w)
        expect_s3_class(w, "warning")
        expect_match(conditionMessage(w), "pools them")
        expect_match(conditionMessage(w), "is displayed once")
    }
})

test_that("the pooled-MASE warning with acc_by_id = TRUE is shown on every call", {

    rlang::local_options(rlib_warning_verbosity = NULL)

    calib_global <- p1_panel_calibration()
    calib_region <- p1_panel_calibration(id = "region")

    # Use up the one showing of the global-model warning
    suppressWarnings(modeltime_accuracy(calib_global))
    expect_no_warning(modeltime_accuracy(calib_global))

    # An id coarser than the series still warns, on every call, without
    # rlang's frequency note
    for (i in 1:2) {
        w <- tryCatch(
            modeltime_accuracy(calib_region, acc_by_id = TRUE),
            warning = function(w) w
        )
        expect_s3_class(w, "warning")
        expect_match(conditionMessage(w), "pools them")
        expect_no_match(conditionMessage(w), "is displayed once")
    }

    # The same data pooled without acc_by_id is the throttled global case
    expect_no_warning(modeltime_accuracy(calib_region, acc_by_id = FALSE))
})


# P1-30: residual tests and plots per series, centered Durbin-Watson ----

p1_panel_residuals <- function() {
    set.seed(123)
    n     <- 60
    dates <- seq(as.Date("2020-01-01"), by = "day", length.out = n)
    resid <- c(stats::rnorm(n, mean = 3), stats::rnorm(n, mean = -3))
    tibble::tibble(
        .model_id   = 1L,
        .model_desc = "M",
        .type       = "Test",
        .index      = rep(dates, 2),
        .actual     = resid,
        .prediction = 0,
        .residuals  = resid,
        id          = rep(c("A", "B"), each = n)
    )
}

p1_has_label <- function(df, label) {
    any(vapply(df, function(col) any(as.character(col) == label), logical(1)))
}

test_that("modeltime_residuals_test() tests each series when the residuals have an id", {

    resid_tbl <- p1_panel_residuals()

    res_tbl <- modeltime_residuals_test(resid_tbl)

    expect_equal(nrow(res_tbl), 2)
    expect_equal(res_tbl$id, c("A", "B"))
    for (i in c("A", "B")) {
        x <- resid_tbl$.residuals[resid_tbl$id == i]
        expect_equal(
            res_tbl$ljung_box[res_tbl$id == i],
            stats::Box.test(x, lag = 1, type = "Ljung-Box")$p.value
        )
    }

    # Rows in date order (series interleaved) give the same result
    interleaved_tbl <- resid_tbl[order(resid_tbl$.index), ]
    expect_equal(modeltime_residuals_test(interleaved_tbl), res_tbl)

    # Without the id the series are pooled, with a warning
    expect_warning(
        modeltime_residuals_test(dplyr::select(resid_tbl, -id)),
        "repeated timestamps"
    )
})

test_that("modeltime_residuals_test() centers residuals for Durbin-Watson", {

    set.seed(1)
    x <- stats::rnorm(200, mean = 2)

    resid_tbl <- tibble::tibble(
        .model_id   = 1L,
        .model_desc = "M",
        .type       = "Test",
        .index      = seq(as.Date("2020-01-01"), by = "day", length.out = 200),
        .actual     = x,
        .prediction = 0,
        .residuals  = x
    )

    x_centered <- x - mean(x)
    expect_equal(
        modeltime_residuals_test(resid_tbl)$durbin_watson,
        sum(diff(x_centered)^2) / sum(x_centered^2)
    )
})

test_that("ACF and seasonality residual plots have one panel per id", {

    resid_tbl <- p1_panel_residuals()

    g_acf <- suppressMessages(
        plot_modeltime_residuals(resid_tbl, .type = "acf", .interactive = FALSE)
    )
    expect_true(p1_has_label(g_acf$data, "1_M | A"))
    expect_true(p1_has_label(g_acf$data, "1_M | B"))

    g_season <- plot_modeltime_residuals(resid_tbl, .type = "seasonality", .interactive = FALSE)
    expect_true(p1_has_label(g_season$data, "1_M | A"))
    expect_true(p1_has_label(g_season$data, "1_M | B"))

    expect_warning(
        suppressMessages(
            plot_modeltime_residuals(dplyr::select(resid_tbl, -id), .type = "acf", .interactive = FALSE)
        ),
        "repeated timestamps"
    )
})

# timetk names the panel column differently in each diagnostic plot
p1_panel_column <- function(df, label) {
    Find(function(col) any(as.character(col) == label), df)
}

test_that("plot_modeltime_residuals(.by_id = FALSE) draws one panel per model", {

    resid_tbl <- p1_panel_residuals()
    resid_tbl <- dplyr::bind_rows(
        resid_tbl,
        dplyr::mutate(resid_tbl, .model_id = 2L, .model_desc = "N", .residuals = rev(.residuals))
    )

    # .by_id comes after the existing named arguments, so positional calls still work
    expect_equal(utils::tail(names(formals(plot_modeltime_residuals)), 2), c(".by_id", "..."))

    # The series of each model are pooled in row order, without a warning
    expect_no_warning(
        g_acf <- suppressMessages(
            plot_modeltime_residuals(resid_tbl, .type = "acf", .by_id = FALSE, .interactive = FALSE)
        )
    )
    panel_acf <- p1_panel_column(g_acf$data, "1_M")
    expect_setequal(unique(as.character(panel_acf)), c("1_M", "2_N"))

    x <- resid_tbl$.residuals[resid_tbl$.model_id == 1]
    expect_equal(
        g_acf$data$value[panel_acf == "1_M" & g_acf$data$lag == 1 & g_acf$data$name == "ACF"],
        stats::acf(x, lag.max = 1, plot = FALSE)$acf[2]
    )

    expect_no_warning(
        g_season <- plot_modeltime_residuals(
            resid_tbl, .type = "seasonality", .by_id = FALSE, .interactive = FALSE
        )
    )
    expect_setequal(unique(as.character(p1_panel_column(g_season$data, "1_M"))), c("1_M", "2_N"))

    # The default keeps one panel per model and id
    g_default <- plot_modeltime_residuals(resid_tbl, .type = "seasonality", .interactive = FALSE)
    expect_setequal(
        unique(as.character(p1_panel_column(g_default$data, "1_M | A"))),
        c("1_M | A", "1_M | B", "2_N | A", "2_N | B")
    )

    expect_error(
        plot_modeltime_residuals(resid_tbl, .by_id = NA),
        "`.by_id` must be TRUE or FALSE", fixed = TRUE
    )

    # The residual tests stay per series
    expect_equal(nrow(modeltime_residuals_test(resid_tbl)), 4)
})

test_that("columns added to the residuals are not taken for series ids", {

    resid_tbl <- modeltime_table(p1_fit_lm) %>%
        modeltime_calibrate(p1_test) %>%
        modeltime_residuals()
    res_tbl <- modeltime_residuals_test(resid_tbl)
    expect_equal(nrow(res_tbl), 1)

    resid_extra <- resid_tbl %>%
        dplyr::mutate(
            abs_res = abs(.residuals),
            month   = lubridate::month(.index),
            half    = ifelse(dplyr::row_number() <= 18, "first", "second")
        )

    expect_equal(modeltime_residuals_test(resid_extra), res_tbl)

    has_id_label <- function(df) {
        any(vapply(df, function(col) any(grepl("1_LM | ", as.character(col), fixed = TRUE)), logical(1)))
    }

    g_acf <- suppressMessages(
        plot_modeltime_residuals(resid_extra, .type = "acf", .interactive = FALSE)
    )
    expect_equal(sum(g_acf$data$lag == 1 & g_acf$data$name == "ACF"), 1)
    expect_false(has_id_label(g_acf$data))

    g_season <- plot_modeltime_residuals(resid_extra, .type = "seasonality", .interactive = FALSE)
    expect_true(p1_has_label(g_season$data, "1_LM"))
    expect_false(has_id_label(g_season$data))

    # A residuals tibble built by hand: numeric columns are not ids
    hand_tbl <- dplyr::select(resid_extra, -half)
    attr(hand_tbl, "modeltime_id_cols") <- NULL
    expect_equal(modeltime_residuals_test(hand_tbl), res_tbl)

    # Calibration with `id` records the id, also when it is constant
    resid_id <- modeltime_table(p1_fit_lm) %>%
        modeltime_calibrate(dplyr::mutate(p1_test, series = "A"), id = "series") %>%
        modeltime_residuals() %>%
        dplyr::mutate(abs_res = abs(.residuals))
    res_id <- modeltime_residuals_test(resid_id)
    expect_equal(res_id$series, "A")
    expect_equal(res_id$ljung_box, res_tbl$ljung_box)
})

# Four AR(0.8) series in two regions. The test rows are sorted by series,
# then date, as a date filter on panel data leaves them.
p1_ar_panel_calibration <- function(id = NULL) {
    set.seed(1)
    dates <- seq(as.Date("2000-01-01"), by = "month", length.out = 120)
    panel <- purrr::map_dfr(1:4, function(i) {
        tibble::tibble(
            series = factor(paste0("S", i)),
            region = ifelse(i <= 2, "R1", "R2"),
            date   = dates,
            value  = 100 * i + as.numeric(stats::arima.sim(list(ar = 0.8), n = 120))
        )
    })
    train <- dplyr::filter(panel, date <  as.Date("2008-01-01"))
    test  <- dplyr::filter(panel, date >= as.Date("2008-01-01"))

    fit <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        fit(value ~ series, data = train)

    modeltime_table(fit) %>% modeltime_calibrate(test, id = id)
}

p1_durbin_watson <- function(x) {
    x <- x - mean(x)
    sum(diff(x)^2) / sum(x^2)
}

test_that("pooled residuals without an id are tested in their row order", {

    resid_tbl <- modeltime_residuals(p1_ar_panel_calibration())
    x <- resid_tbl$.residuals

    expect_warning(
        res_tbl <- modeltime_residuals_test(resid_tbl),
        "repeated timestamps"
    )
    expect_equal(res_tbl$ljung_box, stats::Box.test(x, lag = 1, type = "Ljung-Box")$p.value)
    expect_equal(res_tbl$durbin_watson, p1_durbin_watson(x))

    expect_warning(
        g_acf <- suppressMessages(
            plot_modeltime_residuals(resid_tbl, .type = "acf", .interactive = FALSE)
        ),
        "repeated timestamps"
    )
    expect_equal(
        g_acf$data$value[g_acf$data$lag == 1 & g_acf$data$name == "ACF"],
        stats::acf(x, lag.max = 1, plot = FALSE)$acf[2]
    )
})

test_that("an id with repeated timestamps warns and keeps the row order within the id", {

    calib_region <- p1_ar_panel_calibration(id = "region")
    metrics      <- yardstick::metric_set(yardstick::mae, yardstick::mase)

    # With acc_by_id = TRUE the pooled-MASE warning is shown on every call,
    # whether or not the throttled global-model warning was shown before
    expect_warning(
        modeltime_accuracy(calib_region, metric_set = metrics, acc_by_id = TRUE),
        "pools them"
    )

    resid_tbl <- modeltime_residuals(calib_region)
    expect_warning(
        res_tbl <- modeltime_residuals_test(resid_tbl),
        "repeated timestamps"
    )
    expect_equal(res_tbl$region, c("R1", "R2"))
    for (r in c("R1", "R2")) {
        x <- resid_tbl$.residuals[resid_tbl$region == r]
        expect_equal(
            res_tbl$ljung_box[res_tbl$region == r],
            stats::Box.test(x, lag = 1, type = "Ljung-Box")$p.value
        )
        expect_equal(res_tbl$durbin_watson[res_tbl$region == r], p1_durbin_watson(x))
    }

    # An id that identifies single series does not warn
    calib_series <- p1_ar_panel_calibration(id = "series")
    expect_no_warning(
        modeltime_accuracy(calib_series, metric_set = metrics, acc_by_id = TRUE)
    )
    expect_no_warning(
        res_series <- modeltime_residuals_test(modeltime_residuals(calib_series))
    )
    expect_equal(nrow(res_series), 4)
})

test_that("a renamed id column still splits the residuals by series", {

    resid_tbl <- modeltime_residuals(p1_ar_panel_calibration(id = "series"))
    res_tbl   <- modeltime_residuals_test(resid_tbl)

    resid_renamed <- dplyr::rename(resid_tbl, store = series)
    expect_no_warning(
        res_renamed <- modeltime_residuals_test(resid_renamed)
    )
    expect_equal(nrow(res_renamed), 4)
    expect_equal(as.character(res_renamed$store), as.character(res_tbl$series))
    expect_equal(res_renamed$ljung_box, res_tbl$ljung_box)
    expect_equal(res_renamed$durbin_watson, res_tbl$durbin_watson)

    expect_no_warning(
        g_acf <- suppressMessages(
            plot_modeltime_residuals(resid_renamed, .type = "acf", .interactive = FALSE)
        )
    )
    expect_true(p1_has_label(g_acf$data, "1_LM | S1"))
    expect_true(p1_has_label(g_acf$data, "1_LM | S4"))
})

# Three series with an integer store id, calibrated with id = "store"
p1_store_residuals <- function() {
    set.seed(2)
    dates <- seq(as.Date("2000-01-01"), by = "month", length.out = 60)
    panel <- purrr::map_dfr(1:3, function(i) {
        tibble::tibble(
            store = i,
            date  = dates,
            value = 100 * i + as.numeric(stats::arima.sim(list(ar = 0.8), n = 60))
        )
    })
    train <- dplyr::filter(panel, date <  as.Date("2004-01-01"))
    test  <- dplyr::filter(panel, date >= as.Date("2004-01-01"))
    fit   <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        fit(value ~ factor(store), data = train)

    modeltime_table(fit) %>%
        modeltime_calibrate(test, id = "store") %>%
        modeltime_residuals()
}

test_that("the pooled-residuals warning names a numeric id that was renamed", {

    resid_tbl <- p1_store_residuals()
    expect_true(is.integer(resid_tbl$store))

    expect_no_warning(res_tbl <- modeltime_residuals_test(resid_tbl))
    expect_equal(nrow(res_tbl), 3)

    lost_msg <- "`store` recorded by `modeltime_residuals()` is no longer in the residuals"

    # Renamed, or suffixed by a join: the series are pooled and the warning
    # names the lost id instead of asking for calibration with `id`
    resid_renamed <- dplyr::rename(resid_tbl, store_nbr = store)
    resid_joined  <- dplyr::left_join(
        resid_tbl, tibble::tibble(.model_id = 1L, store = 99L), by = ".model_id"
    )
    for (tbl in list(resid_renamed, resid_joined)) {
        w <- tryCatch(modeltime_residuals_test(tbl), warning = function(w) w)
        expect_s3_class(w, "warning")
        expect_match(conditionMessage(w), "repeated timestamps")
        expect_match(conditionMessage(w), lost_msg, fixed = TRUE)
        expect_no_match(conditionMessage(w), "modeltime_calibrate(id = ...)", fixed = TRUE)
    }

    w_acf <- tryCatch(
        suppressMessages(
            plot_modeltime_residuals(resid_renamed, .type = "acf", .interactive = FALSE)
        ),
        warning = function(w) w
    )
    expect_s3_class(w_acf, "warning")
    expect_match(conditionMessage(w_acf), lost_msg, fixed = TRUE)

    # A renamed character id that is found but holds several series keeps
    # the hint about an id that does not identify single series
    resid_region <- modeltime_residuals(p1_ar_panel_calibration(id = "region")) %>%
        dplyr::rename(area = region)
    w_region <- tryCatch(modeltime_residuals_test(resid_region), warning = function(w) w)
    expect_s3_class(w_region, "warning")
    expect_match(conditionMessage(w_region), "does not identify single time series")
    expect_no_match(conditionMessage(w_region), "no longer in the residuals")
})

test_that("grouped residuals keep a numeric id in the ACF and seasonality plots", {

    resid_tbl     <- p1_store_residuals()
    resid_grouped <- dplyr::group_by(resid_tbl, store)
    labels        <- c("1_LM | 1", "1_LM | 2", "1_LM | 3")

    # The plot runs mutate() on the grouped residuals, which drops the
    # attribute that records the id. The id must still split the series.
    expect_no_warning(
        g_acf <- suppressMessages(
            plot_modeltime_residuals(resid_grouped, .type = "acf", .interactive = FALSE)
        )
    )
    panel_acf <- p1_panel_column(g_acf$data, "1_LM | 2")
    expect_setequal(unique(as.character(panel_acf)), labels)

    x <- resid_tbl$.residuals[resid_tbl$store == 2]
    expect_equal(
        g_acf$data$value[panel_acf == "1_LM | 2" & g_acf$data$lag == 1 & g_acf$data$name == "ACF"],
        stats::acf(x, lag.max = 1, plot = FALSE)$acf[2]
    )

    expect_no_warning(
        g_season <- plot_modeltime_residuals(
            resid_grouped, .type = "seasonality", .interactive = FALSE
        )
    )
    expect_setequal(
        unique(as.character(p1_panel_column(g_season$data, "1_LM | 2"))),
        labels
    )

    # The residual tests on the same grouped tibble also give one row per store
    expect_equal(nrow(modeltime_residuals_test(resid_grouped)), 3)
})


test_that("ACF and seasonality plots leave out a series with a single residual", {

    # Store C closed in the first month of the test window, so it has one row
    # in the calibration data
    set.seed(1)
    dates <- seq(as.Date("2020-01-01"), by = "month", length.out = 48)
    panel <- tidyr::crossing(store = c("A", "B", "C"), date = dates) %>%
        dplyr::filter(!(store == "C" & date > as.Date("2023-01-01"))) %>%
        dplyr::mutate(
            value = 100 * as.integer(factor(store)) + as.numeric(date) / 100 + stats::rnorm(dplyr::n())
        )
    train <- dplyr::filter(panel, date <  as.Date("2023-01-01"))
    test  <- dplyr::filter(panel, date >= as.Date("2023-01-01"))
    fit   <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        fit(value ~ as.numeric(date) + store, data = train)

    resid_tbl <- modeltime_table(fit) %>%
        modeltime_calibrate(test, id = "store") %>%
        modeltime_residuals()
    expect_equal(as.vector(table(resid_tbl$store)), c(12, 12, 1))

    expect_warning(
        g_acf <- suppressMessages(
            plot_modeltime_residuals(resid_tbl, .type = "acf", .interactive = FALSE)
        ),
        "Left out 1 panel with a single residual: model 1 / store C.", fixed = TRUE
    )
    expect_setequal(
        unique(as.character(p1_panel_column(g_acf$data, "1_LM | A"))),
        c("1_LM | A", "1_LM | B")
    )

    cnd <- rlang::catch_cnd(
        g_season <- plot_modeltime_residuals(resid_tbl, .type = "seasonality", .interactive = FALSE),
        classes = "warning"
    )
    expect_match(conditionMessage(cnd), "Left out 1 panel with a single timestamp: model 1 / store C.", fixed = TRUE)
    expect_match(conditionMessage(cnd), "Use `.by_id = FALSE`", fixed = TRUE)
    g_season <- suppressWarnings(
        plot_modeltime_residuals(resid_tbl, .type = "seasonality", .interactive = FALSE)
    )
    expect_setequal(
        unique(as.character(p1_panel_column(g_season$data, "1_LM | A"))),
        c("1_LM | A", "1_LM | B")
    )

    # With .by_id = FALSE store C is pooled with the other stores
    expect_no_warning(
        g_pooled <- suppressMessages(
            plot_modeltime_residuals(resid_tbl, .type = "acf", .by_id = FALSE, .interactive = FALSE)
        )
    )
    expect_equal(unique(as.character(p1_panel_column(g_pooled$data, "1_LM"))), "1_LM")

    # Model 1 needs a column that the test data lacks, so it fails calibration
    # and keeps one placeholder row without residuals or a store. The warning
    # names it as failed, not as a panel with a single residual.
    fit_bad <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        fit(value ~ as.numeric(date) + x, data = dplyr::mutate(train, x = seq_len(dplyr::n())))
    expect_warning(
        resid_failed <- modeltime_table(fit_bad, fit) %>%
            modeltime_calibrate(test, id = "store") %>%
            modeltime_residuals(),
        "Some models failed during calibration", fixed = TRUE
    )
    expect_true(is.na(resid_failed$.type[resid_failed$.model_id == 1]))

    cnd <- rlang::catch_cnd(
        g_failed <- plot_modeltime_residuals(resid_failed, .type = "acf", .interactive = FALSE),
        classes = "warning"
    )
    expect_match(conditionMessage(cnd), "Left out model 1, which failed calibration and has no residuals.", fixed = TRUE)
    expect_match(conditionMessage(cnd), "Left out 1 panel with a single residual: model 2 / store C.", fixed = TRUE)
    expect_match(conditionMessage(cnd), "Use `.by_id = FALSE`", fixed = TRUE)
    expect_no_match(conditionMessage(cnd), "store NA", fixed = TRUE)
    g_failed <- suppressMessages(suppressWarnings(
        plot_modeltime_residuals(resid_failed, .type = "acf", .interactive = FALSE)
    ))
    expect_setequal(
        unique(as.character(p1_panel_column(g_failed$data, "2_LM | A"))),
        c("2_LM | A", "2_LM | B")
    )

    cnd <- rlang::catch_cnd(
        plot_modeltime_residuals(resid_failed, .type = "seasonality", .interactive = FALSE),
        classes = "warning"
    )
    expect_match(conditionMessage(cnd), "Left out model 1, which failed calibration and has no residuals.", fixed = TRUE)
    expect_match(conditionMessage(cnd), "Left out 1 panel with a single timestamp: model 2 / store C.", fixed = TRUE)
    expect_no_match(conditionMessage(cnd), "store NA", fixed = TRUE)

    # Pooled, store C has a panel, so only the failed model is left out
    cnd <- rlang::catch_cnd(
        suppressMessages(
            plot_modeltime_residuals(resid_failed, .type = "acf", .by_id = FALSE, .interactive = FALSE)
        ),
        classes = "warning"
    )
    expect_equal(
        conditionMessage(cnd),
        "plot_modeltime_residuals(): Left out model 1, which failed calibration and has no residuals."
    )

    # A one-month test window gives each store a single row. The ACF of the
    # pooled stores can be drawn, but their seasonality needs two timestamps.
    resid_one <- modeltime_table(fit) %>%
        modeltime_calibrate(dplyr::filter(test, date == as.Date("2023-01-01")), id = "store") %>%
        modeltime_residuals()

    cnd <- rlang::catch_cnd(
        plot_modeltime_residuals(resid_one, .type = "acf", .interactive = FALSE),
        classes = "error"
    )
    expect_match(conditionMessage(cnd), "Every panel has a single residual, so the plot cannot be drawn.", fixed = TRUE)
    expect_match(conditionMessage(cnd), "Use `.by_id = FALSE`", fixed = TRUE)

    cnd <- rlang::catch_cnd(
        plot_modeltime_residuals(resid_one, .type = "seasonality", .interactive = FALSE),
        classes = "error"
    )
    expect_match(conditionMessage(cnd), "Every panel has a single timestamp, so the plot cannot be drawn.", fixed = TRUE)
    expect_no_match(conditionMessage(cnd), ".by_id", fixed = TRUE)

    expect_error(
        plot_modeltime_residuals(resid_one, .type = "seasonality", .by_id = FALSE, .interactive = FALSE),
        "Every panel has a single timestamp", fixed = TRUE
    )
})


# P1-37: plot fixes ----

p1_forecast_tbl <- function() {
    modeltime_table(p1_fit_lm, p1_fit_lm_month) %>%
        modeltime_calibrate(p1_test) %>%
        modeltime_forecast(new_data = p1_test, actual_data = p1_m750)
}

test_that("plot_modeltime_forecast() draws the ribbon below the other layers", {

    forecast_tbl <- p1_forecast_tbl()

    for (smooth in c(FALSE, TRUE)) {
        g <- suppressMessages(
            plot_modeltime_forecast(forecast_tbl, .smooth = smooth, .interactive = FALSE)
        )
        is_ribbon <- vapply(g$layers, function(l) inherits(l$geom, "GeomRibbon"), logical(1), USE.NAMES = FALSE)
        expect_equal(which(is_ribbon), 1L)
        expect_true(length(g$layers) >= 2 + smooth)
    }
})

test_that("plot_modeltime_forecast() marks a model as failed only when all its values are NA", {

    forecast_tbl <- p1_forecast_tbl()

    # A missing actual value and one missing prediction
    na_tbl <- forecast_tbl
    na_tbl$.value[which(na_tbl$.key == "actual")[5]] <- NA
    na_tbl$.value[which(na_tbl$.model_id %in% 1)[3]] <- NA

    g <- plot_modeltime_forecast(na_tbl, .interactive = FALSE)
    expect_equal(levels(g$data$.model_desc), c("ACTUAL", "1_LM", "2_LM"))

    # The missing actual value stays in the data as a gap in the ACTUAL line
    na_actual <- g$data$.key == "actual" & is.na(g$data$.value)
    expect_equal(sum(na_actual), 1)
    expect_equal(as.character(g$data$.model_desc[na_actual]), "ACTUAL")

    # Every prediction of model 2 is missing
    fail_tbl <- forecast_tbl
    fail_tbl$.value[fail_tbl$.model_id %in% 2] <- NA

    g_fail <- plot_modeltime_forecast(fail_tbl, .interactive = FALSE, .conf_interval_show = FALSE)
    expect_equal(levels(g_fail$data$.model_desc), c("ACTUAL", "1_LM", "(ERROR) 2_LM"))
})

test_that("a grouped forecast plot marks a model that fails for one series in that panel", {

    forecast_tbl <- p1_forecast_tbl()

    # Model 2 predicts NA for every row of series B and has one NA in series A
    panel_tbl <- dplyr::bind_rows(
        dplyr::mutate(forecast_tbl, id = "A"),
        dplyr::mutate(forecast_tbl, id = "B")
    )
    panel_tbl$.value[panel_tbl$id == "B" & panel_tbl$.model_id %in% 2] <- NA
    panel_tbl$.value[which(panel_tbl$id == "A" & panel_tbl$.model_id %in% 2)[3]] <- NA

    g <- panel_tbl %>%
        dplyr::group_by(id) %>%
        plot_modeltime_forecast(.interactive = FALSE, .conf_interval_show = FALSE)

    desc_a <- unique(as.character(g$data$.model_desc[g$data$id == "A"]))
    desc_b <- unique(as.character(g$data$.model_desc[g$data$id == "B"]))
    expect_setequal(desc_a, c("ACTUAL", "1_LM", "2_LM"))
    expect_setequal(desc_b, c("ACTUAL", "1_LM", "(ERROR) 2_LM"))
})

test_that("a forecast plot keeps missing actual values and labels them ACTUAL", {

    forecast_tbl <- p1_forecast_tbl()

    # Series B has no actual values in the plotted window
    panel_tbl <- dplyr::bind_rows(
        dplyr::mutate(forecast_tbl, id = "A"),
        dplyr::mutate(forecast_tbl, id = "B")
    )
    panel_tbl$.value[panel_tbl$id == "A" & panel_tbl$.key == "actual"][10:12] <- NA
    panel_tbl$.value[panel_tbl$id == "B" & panel_tbl$.key == "actual"] <- NA

    g <- panel_tbl %>%
        dplyr::group_by(id) %>%
        plot_modeltime_forecast(.interactive = FALSE, .conf_interval_show = FALSE)

    expect_equal(nrow(g$data), nrow(panel_tbl))

    na_actual <- g$data$.key == "actual" & is.na(g$data$.value)
    expect_equal(sum(na_actual & g$data$id == "A"), 3)
    expect_equal(sum(na_actual & g$data$id == "B"), sum(panel_tbl$id == "B" & panel_tbl$.key == "actual"))
    expect_equal(unique(as.character(g$data$.model_desc[na_actual])), "ACTUAL")
    expect_false(any(grepl("(ERROR) ACTUAL", levels(g$data$.model_desc), fixed = TRUE)))

    desc_b <- unique(as.character(g$data$.model_desc[g$data$id == "B"]))
    expect_setequal(desc_b, c("ACTUAL", "1_LM", "2_LM"))
})

test_that("plot_modeltime_residuals() hides the legend when .legend_show = FALSE", {

    resid_tbl <- modeltime_table(p1_fit_lm, p1_fit_lm_month) %>%
        modeltime_calibrate(p1_test) %>%
        modeltime_residuals()

    for (type in c("timeplot", "acf", "seasonality")) {
        g <- suppressMessages(
            plot_modeltime_residuals(resid_tbl, .type = type, .legend_show = FALSE, .interactive = FALSE)
        )
        expect_equal(g$theme$legend.position, "none")
    }
})


# P1-38: formula lookup helpers ----

test_that("the formula of glm and gam fits is found, so actual data is transformed", {

    fit_glm <- parsnip::linear_reg() %>%
        parsnip::set_engine("glm") %>%
        fit(log(value) ~ as.numeric(date), data = p1_train)

    expect_equal(find_formula_lhs(fit_glm$fit), quote(log(value)))

    expect_no_warning(
        forecast_tbl <- modeltime_table(fit_glm) %>%
            modeltime_forecast(new_data = p1_test, actual_data = p1_m750)
    )
    expect_equal(forecast_tbl$.value[forecast_tbl$.key == "actual"], log(p1_m750$value))

    skip_if_not_installed("mgcv")

    fit_gam <- parsnip::gen_additive_mod() %>%
        parsnip::set_engine("mgcv") %>%
        parsnip::set_mode("regression") %>%
        fit(log(value) ~ s(as.numeric(date)), data = p1_train)

    expect_equal(find_formula_lhs(fit_gam$fit), quote(log(value)))
})

test_that("find_parsnip_formula_form() uses exact names and returns NULL without a formula", {

    no_formula <- structure(list(fit = list(a = 1, b = "x")), class = "model_fit")
    expect_null(find_parsnip_formula_form(no_formula))

    nested <- structure(list(fit = list(a = 1, formula = list(f = y ~ x))), class = "model_fit")
    expect_equal(deparse(find_parsnip_formula_form(nested)), "y ~ x")

    # `$` would partially match "formulas"
    partial <- structure(list(fit = list(a = 1, formulas = list(f = y ~ x))), class = "model_fit")
    expect_null(find_parsnip_formula_form(partial))

    # One-sided formula: no left-hand side
    expect_null(find_formula_lhs(list(f = ~ x)))
})
