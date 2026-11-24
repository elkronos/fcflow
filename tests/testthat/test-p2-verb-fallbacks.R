context("P2 PERFORMANCE: VERB FALLBACKS")

# modeltime_calibrate(), modeltime_accuracy() and modeltime_forecast() build
# their tables with vctrs when the inputs have the usual shapes, and keep the
# former dplyr and tidyr verbs for other inputs. Shape predicates choose the
# path, and helpers return NULL to ask for the verbs. Each test turns one of
# them off and expects the results, warnings and messages of the vctrs paths.

# Monthly series
fb_tbl <- tibble::tibble(
    date  = seq(as.Date("1949-01-01"), by = "month", length.out = 144),
    value = as.numeric(datasets::AirPassengers)
)
fb_train <- dplyr::filter(fb_tbl, date <= as.Date("1958-12-01"))
fb_test  <- dplyr::filter(fb_tbl, date >= as.Date("1959-01-01"))

fb_lm <- function(formula, data) {
    parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(formula, data = data)
}

fb_wflw <- function(rec, data) {
    workflows::workflow() %>%
        workflows::add_recipe(rec) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        parsnip::fit(data)
}

fb_snaive <- function(data, ...) {
    naive_reg(seasonal_period = 12, ...) %>%
        parsnip::set_engine("snaive") %>%
        parsnip::fit(value ~ ., data = data)
}

fb_window <- function(data, ...) {
    window_reg(window_size = 6, ...) %>%
        parsnip::set_engine("window_function", window_function = median) %>%
        parsnip::fit(value ~ ., data = data)
}

# Single series: workflows without and with a date predictor, lm with the
# outcome and with log(outcome), seasonal naive and window models. The first
# model binds the actual rows of a forecast.
fb_fit_lm <- fb_lm(value ~ as.numeric(date), fb_train)
fb_single_tbl <- modeltime_table(
    fb_wflw(
        recipes::recipe(value ~ date, data = fb_train) %>%
            recipes::step_mutate(t = as.numeric(date)) %>%
            recipes::step_rm(date),
        fb_train
    ),
    fb_wflw(recipes::recipe(value ~ date, data = fb_train), fb_train),
    fb_fit_lm,
    fb_lm(log(value) ~ as.numeric(date), fb_train),
    fb_snaive(fb_train),
    fb_window(fb_train)
)
fb_single_refit <- modeltime_table(fb_fit_lm, fb_snaive(fb_train), fb_window(fb_train)) %>%
    modeltime_calibrate(fb_test) %>%
    modeltime_refit(fb_tbl)

# Panel of 3 series: global workflow (dummy ids, no date predictor) and lm,
# grouped seasonal naive and window models
fb_panel <- dplyr::bind_rows(
    dplyr::mutate(fb_tbl, id = "a"),
    dplyr::mutate(fb_tbl, id = "b", value = 2 * value),
    dplyr::mutate(fb_tbl, id = "c", value = value + 100)
)
fb_panel_train <- dplyr::filter(fb_panel, date <= as.Date("1958-12-01"))
fb_panel_test  <- dplyr::filter(fb_panel, date >= as.Date("1959-01-01"))
fb_panel_tbl <- modeltime_table(
    fb_wflw(
        recipes::recipe(value ~ date + id, data = fb_panel_train) %>%
            recipes::step_mutate(t = as.numeric(date)) %>%
            recipes::step_rm(date) %>%
            recipes::step_dummy(id),
        fb_panel_train
    ),
    fb_lm(value ~ as.numeric(date) + id, fb_panel_train),
    fb_snaive(fb_panel_train, id = "id"),
    fb_window(fb_panel_train, id = "id")
)
fb_panel_refit <- fb_panel_tbl %>%
    modeltime_calibrate(fb_panel_test, id = "id") %>%
    modeltime_refit(fb_panel)
fb_panel_future <- fb_panel %>%
    dplyr::group_by(id) %>%
    timetk::future_frame(date, .length_out = 6) %>%
    dplyr::ungroup()

# A model that needs a regressor the test data does not have, first in the
# table, so the actual rows come from the next model
fb_fail_tbl <- modeltime_table(
    fb_lm(value ~ x, dplyr::mutate(fb_train, x = seq_along(date))),
    fb_fit_lm,
    fb_snaive(fb_train)
)

# The value of `expr` with its warnings and messages, or its error message
fb_capture <- function(expr) {
    warnings <- character(0)
    messages <- character(0)
    value <- withCallingHandlers(
        tryCatch(expr, error = function(e) structure(list(conditionMessage(e)), class = "fb_error")),
        warning = function(w) {
            warnings <<- c(warnings, conditionMessage(w))
            invokeRestart("muffleWarning")
        },
        message = function(m) {
            messages <<- c(messages, conditionMessage(m))
            invokeRestart("muffleMessage")
        }
    )
    list(value = value, warnings = warnings, messages = messages)
}

# Calibration, accuracy, forecasts and residuals of the three tables
fb_results <- function() {

    # Conditions that rlang shows once per session appear every time
    withr::local_options(rlib_message_verbosity = "verbose", rlib_warning_verbosity = "verbose")

    out <- list()
    run <- function(name, expr) {
        out[[name]] <<- fb_capture(expr)
        out[[name]]$value
    }

    # Single series
    cal <- run("single_calibrate", modeltime_calibrate(fb_single_tbl, fb_test))
    run("single_calibrate_in_sample", modeltime_calibrate(fb_single_tbl, utils::tail(fb_train, 12)))
    run("single_accuracy", modeltime_accuracy(cal))
    run("single_forecast_actual", modeltime_forecast(cal, new_data = fb_test, actual_data = fb_tbl))
    run("single_forecast_keep", modeltime_forecast(
        cal, new_data = fb_test, actual_data = fb_tbl, keep_data = TRUE, conf_method = "conformal_split"
    ))
    run("single_residuals", modeltime_residuals(cal))
    run("single_refit_forecast_h", modeltime_forecast(fb_single_refit, h = 12, actual_data = fb_tbl))
    run("single_refit_forecast_h_keep", modeltime_forecast(fb_single_refit, h = 12, actual_data = fb_tbl, keep_data = TRUE))

    # Panel with a global model
    cal_id <- run("panel_calibrate_id", modeltime_calibrate(fb_panel_tbl, fb_panel_test, id = "id"))
    cal    <- run("panel_calibrate", modeltime_calibrate(fb_panel_tbl, fb_panel_test))
    run("panel_accuracy", modeltime_accuracy(cal_id))
    run("panel_accuracy_by_id", modeltime_accuracy(cal_id, acc_by_id = TRUE))
    run("panel_forecast_conf_by_id", modeltime_forecast(
        cal_id, new_data = fb_panel_test, actual_data = fb_panel, conf_by_id = TRUE
    ))
    run("panel_forecast_conf_by_id_keep", modeltime_forecast(
        cal_id, new_data = fb_panel_test, actual_data = fb_panel, conf_by_id = TRUE, keep_data = TRUE
    ))
    run("panel_forecast_keep", modeltime_forecast(cal, new_data = fb_panel_test, actual_data = fb_panel, keep_data = TRUE))
    run("panel_residuals", modeltime_residuals(cal_id))
    run("panel_refit_forecast", modeltime_forecast(
        fb_panel_refit, new_data = fb_panel_future, actual_data = fb_panel, conf_by_id = TRUE
    ))

    # A table with a failing model
    cal <- run("fail_calibrate", modeltime_calibrate(fb_fail_tbl, fb_test))
    run("fail_accuracy", modeltime_accuracy(cal))
    run("fail_forecast", modeltime_forecast(cal, new_data = fb_test, actual_data = fb_tbl, keep_data = TRUE))
    run("fail_forecast_uncalibrated", modeltime_forecast(fb_fail_tbl, new_data = fb_test, actual_data = fb_tbl))
    run("fail_residuals", modeltime_residuals(cal))

    out
}

# Each predicate turned off (FALSE) and each helper asking for the verbs (NULL)
fb_switches <- list(
    is_tbl_df_class           = function(x) FALSE,
    is_plain_tibble           = function(x) FALSE,
    is_check_unique_names     = function(nms) FALSE,
    is_simple_prediction_rows = function(data_formatted) FALSE,
    is_simple_actual_forge    = function(actual_forged, new_forged, data_formatted) FALSE,
    index_types_combine       = function(actual_index, pred_index) FALSE,
    is_unchanged_outcome      = function(formula_lhs, target_sym, data) FALSE,
    unnest_model_results      = function(data, results, drop = character(0)) NULL,
    pivot_metrics_wider       = function(metrics_tbl, group_nms) NULL
)

# The results with each switch watched: `hits` counts, for each predicate
# and helper, the calls that chose the vctrs path (TRUE, or a result other
# than NULL)
fb_watched <- function() {
    ns   <- asNamespace("modeltime")
    hits <- stats::setNames(integer(length(fb_switches)), names(fb_switches))
    spies <- lapply(names(fb_switches), function(nm) {
        f <- get(nm, envir = ns)
        function(...) {
            ret <- f(...)
            if (isTRUE(ret) || (!is.logical(ret) && !is.null(ret))) hits[[nm]] <<- hits[[nm]] + 1L
            ret
        }
    })
    names(spies) <- names(fb_switches)
    do.call(local_mocked_bindings, c(spies, list(.package = "modeltime")))
    list(results = fb_results(), hits = hits)
}

# Results of the vctrs paths, computed once
fb_fast <- local({
    cache <- NULL
    function() {
        if (is.null(cache)) cache <<- fb_watched()
        cache
    }
})

# The results with the switches `nms` turned off, and the number of calls of
# each switch
fb_fallback <- function(nms) {
    hits  <- stats::setNames(integer(length(nms)), nms)
    mocks <- lapply(nms, function(nm) {
        off <- fb_switches[[nm]]
        function(...) {
            hits[[nm]] <<- hits[[nm]] + 1L
            off(...)
        }
    })
    names(mocks) <- nms
    do.call(local_mocked_bindings, c(mocks, list(.package = "modeltime")))
    list(results = fb_results(), hits = hits)
}

expect_same_results <- function(fallback, fast) {
    expect_identical(names(fallback), names(fast))
    for (step in names(fast)) {
        expect_identical(fallback[[step]], fast[[step]], label = step)
    }
}

test_that("the fixtures take every vctrs path and give the expected conditions", {

    fast <- fb_fast()

    # Each predicate and helper chooses the vctrs path somewhere
    expect_true(all(fast$hits > 0), label = paste(names(fast$hits)[fast$hits == 0], collapse = ", "))

    # The switches are not left mocked
    ns <- asNamespace("modeltime")
    expect_false(any(vapply(names(fb_switches), function(nm) {
        "hits" %in% all.names(body(get(nm, envir = ns)))
    }, logical(1))))

    # No step failed, and the failing model is reported
    errors <- vapply(fast$results, function(x) inherits(x$value, "fb_error"), logical(1))
    expect_false(any(errors), label = paste(names(errors)[errors], collapse = ", "))
    expect_true(any(grepl("Some models failed during calibration", fast$results$fail_calibrate$warnings)))
    expect_true(any(grepl("Some models failed to forecast", fast$results$fail_forecast_uncalibrated$warnings)))
    expect_identical(fast$results$fail_calibrate$value$.type, c(NA, "Test", "Test"))
    expect_identical(unique(fast$results$fail_forecast$value$.model_id), c(NA, 2L, 3L))
})

for (fb_nm in names(fb_switches)) {
    local({
        nm <- fb_nm
        test_that(paste0("results are the same with ", nm, "() turned off"), {
            fast     <- fb_fast()$results
            fallback <- fb_fallback(nm)
            expect_gt(fallback$hits[[nm]], 0)
            expect_same_results(fallback$results, fast)
        })
    })
}

test_that("results are the same with every predicate and helper turned off", {
    fast     <- fb_fast()$results
    fallback <- fb_fallback(names(fb_switches))
    expect_gt(sum(fallback$hits), 0)
    expect_same_results(fallback$results, fast)
})
