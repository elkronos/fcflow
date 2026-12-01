# ---- BROWN ENGINE: TUNING, TABLES, NESTED FITS AND WORKFLOWS ----
#
# The brown engine of exp_smoothing() goes through the package's flows:
# tune_grid() over smooth_level, the model table cycle (calibrate, accuracy,
# refit, forecast), nested fits and refits, recipe workflows with regressors,
# and a saved fit used where the package is loaded but not attached. Each
# result is compared with a direct fit of the same spec on the same rows, and
# forecasts with the last level plus the step times the last slope.

brown_fl_series <- function(n = 60, start = "2012-01-01", level = 50, slope = 1.5, seed = 11) {
    set.seed(seed)
    tibble::tibble(
        date  = seq(as.Date(start), by = "month", length.out = n),
        value = level + slope * seq_len(n) + stats::rnorm(n, sd = 2)
    )
}

brown_fl_spec <- function(alpha = NULL, ...) {
    exp_smoothing(smooth_level = !!alpha) %>%
        parsnip::set_engine("brown", ...)
}

brown_fl_fit <- function(data, alpha = NULL, ...) {
    brown_fl_spec(alpha, ...) %>%
        fit(value ~ date, data = data)
}

brown_fl_months <- function(after, h) {
    seq(after, by = "month", length.out = h + 1)[-1]
}

# The bridge of a fitted model or a fitted workflow
brown_fl_model <- function(object) {
    bridge <- if (inherits(object, "workflow")) object$fit$fit$fit else object$fit
    bridge$models$model_1
}

brown_fl_path <- function(model, h) {
    model$level + model$slope * seq_len(h)
}


# TUNING ----

test_that("tune_grid() tunes smooth_level of the brown engine sequentially on time series CV splits", {

    skip_if_not_installed("tune")
    skip_if_not_installed("rsample")

    data      <- brown_fl_series(60)
    resamples <- timetk::time_series_cv(
        data, date_var = date,
        initial = 36, assess = 6, skip = 6, cumulative = TRUE, slice_limit = 3
    )

    # A recipe keeps the date a date (a formula preprocessor makes it numeric)
    wf <- workflows::workflow() %>%
        workflows::add_model(brown_fl_spec(tune::tune())) %>%
        workflows::add_recipe(recipes::recipe(value ~ date, data = data))

    params <- tune::extract_parameter_set_dials(wf)
    expect_identical(params$id, "smooth_level")
    expect_identical(params$object[[1]]$range, list(lower = 0.001, upper = 0.999))

    grid <- tibble::tibble(smooth_level = c(0.05, 0.2, 0.5, 0.8))
    res  <- tune::tune_grid(
        wf,
        resamples = resamples,
        grid      = grid,
        metrics   = yardstick::metric_set(yardstick::rmse, yardstick::mae),
        control   = tune::control_grid(allow_par = FALSE)
    )
    expect_identical(nrow(tune::collect_notes(res)), 0L)

    # Every slice and weight equals a direct fit on the analysis rows
    got <- tune::collect_metrics(res, summarize = FALSE) %>%
        dplyr::filter(.metric == "rmse") %>%
        dplyr::arrange(id, smooth_level)
    expected <- purrr::map_dfr(seq_along(resamples$splits), function(i) {
        analysis   <- rsample::analysis(resamples$splits[[i]])
        assessment <- rsample::assessment(resamples$splits[[i]])
        purrr::map_dfr(grid$smooth_level, function(a) {
            pred <- predict(brown_fl_fit(analysis, a), new_data = assessment)$.pred
            tibble::tibble(
                id           = resamples$id[i],
                smooth_level = a,
                rmse         = sqrt(mean((assessment$value - pred)^2))
            )
        })
    }) %>%
        dplyr::arrange(id, smooth_level)
    expect_identical(got$id, expected$id)
    expect_identical(got$smooth_level, expected$smooth_level)
    expect_equal(got$.estimate, expected$rmse, tolerance = 1e-12)

    # The best weight becomes a fixed alpha, and a refit keeps it
    best      <- tune::select_best(res, metric = "rmse")
    final_fit <- tune::finalize_workflow(wf, best) %>% fit(data[1:54, ])
    model     <- brown_fl_model(final_fit)
    expect_identical(model$alpha, best$smooth_level)
    expect_true(model$alpha_fixed)

    refit <- fc_table(final_fit) %>%
        fc_calibrate(data[55:60, ]) %>%
        fc_refit(data)
    expect_identical(brown_fl_model(refit$.model[[1]])$alpha, best$smooth_level)
    expect_identical(brown_fl_model(refit$.model[[1]])$n, 60L)

    # A grid drawn from the parameter's range
    res_auto <- tune::tune_grid(
        wf,
        resamples = resamples,
        grid      = 3,
        metrics   = yardstick::metric_set(yardstick::rmse),
        control   = tune::control_grid(allow_par = FALSE)
    )
    expect_identical(nrow(tune::collect_notes(res_auto)), 0L)
    alphas <- unique(tune::collect_metrics(res_auto)$smooth_level)
    expect_length(alphas, 3)
    expect_true(all(alphas >= 0.001 & alphas <= 0.999))
})


# MODEL TABLE CYCLE ----

test_that("brown models go through calibrate, accuracy, refit and forecast", {

    data   <- brown_fl_series(60)
    train  <- data[1:48, ]
    test   <- data[49:60, ]
    future <- tibble::tibble(date = brown_fl_months(max(data$date), 6))

    fixed    <- brown_fl_fit(train, alpha = 0.35)
    searched <- brown_fl_fit(train, init = "first")
    tbl      <- fc_table(fixed, searched)
    expect_identical(
        tbl$.model_desc,
        c("BROWN [0.350]", sprintf("BROWN [%.3f]", brown_fl_model(searched)$alpha))
    )

    # Calibration on the test split: the forecast from the end of training
    calib <- fc_calibrate(tbl, test)
    expect_identical(calib$.type, c("Test", "Test"))
    for (i in 1:2) {
        cal   <- calib$.calibration_data[[i]]
        model <- brown_fl_model(tbl$.model[[i]])
        expect_identical(cal$date, test$date)
        expect_equal(cal$.actual, test$value)
        expect_equal(cal$.prediction, brown_fl_path(model, 12))
        expect_equal(cal$.residuals, test$value - cal$.prediction)
    }

    acc <- fc_accuracy(calib)
    expect_identical(acc$.type, c("Test", "Test"))
    res_1 <- calib$.calibration_data[[1]]$.residuals
    expect_equal(acc$mae[1], mean(abs(res_1)))
    expect_equal(acc$rmse[1], sqrt(mean(res_1^2)))

    # In-sample calibration uses the one-step fitted values; the first
    # observation has none, so accuracy leaves it out
    calib_in <- fc_calibrate(tbl, train)
    expect_identical(calib_in$.type, c("Fitted", "Fitted"))
    cal_in <- calib_in$.calibration_data[[1]]
    expect_identical(cal_in$date, train$date)
    expect_true(is.na(cal_in$.prediction[1]))
    expect_false(anyNA(cal_in$.prediction[-1]))
    expect_equal(cal_in$.prediction, fixed$fit$data$.fitted)
    acc_in <- fc_accuracy(calib_in)
    expect_equal(acc_in$mae[1], mean(abs(cal_in$.residuals[-1])))

    # Intervals from in-sample residuals drop each model's missing first one
    expect_warning(
        fc_in <- fc_forecast(calib_in, new_data = test, actual_data = data),
        "Dropped 2 NA.*model 1, model 2"
    )
    pred_in <- fc_in[fc_in$.key == "prediction" & fc_in$.model_id == 1, ]
    expect_equal(pred_in$.value, calib$.calibration_data[[1]]$.prediction)
    expect_true(all(pred_in$.conf_lo < pred_in$.value & pred_in$.value < pred_in$.conf_hi))

    # Refit: the fixed alpha stays fixed, the searched alpha is searched again
    refit <- fc_refit(calib, data)
    expect_identical(refit$.model_desc[1], "BROWN [0.350]")
    model_fixed    <- brown_fl_model(refit$.model[[1]])
    model_searched <- brown_fl_model(refit$.model[[2]])
    expect_identical(model_fixed$alpha, 0.35)
    expect_true(model_fixed$alpha_fixed)
    expect_equal(model_fixed, brown_fl_model(brown_fl_fit(data, alpha = 0.35)))
    expect_false(model_searched$alpha_fixed)
    expect_identical(model_searched$init, "first")
    expect_equal(model_searched, brown_fl_model(brown_fl_fit(data, init = "first")))
    expect_identical(model_fixed$n, 60L)

    # Forecast with h continues the monthly dates and the last level and slope
    fc_h <- fc_forecast(refit, h = 6, actual_data = data)
    expect_identical(sum(fc_h$.key == "actual"), 60L)
    pred <- fc_h[fc_h$.key == "prediction", ]
    expect_identical(pred$.model_id, rep(1:2, each = 6))
    expect_identical(pred$.index, rep(future$date, 2))
    expect_equal(pred$.value, c(brown_fl_path(model_fixed, 6), brown_fl_path(model_searched, 6)))
    expect_true(all(pred$.conf_lo < pred$.value & pred$.value < pred$.conf_hi))

    # Forecast with new_data gives the same result
    fc_new <- fc_forecast(refit, new_data = future, actual_data = data)
    expect_equal(fc_new, fc_h)
})


# NESTED ----

test_that("fc_nested_fit() and fc_nested_refit() fit brown per series and keep a fixed alpha", {

    skip_on_cran()

    panel <- dplyr::bind_rows(
        brown_fl_series(48, level = 50, slope = 1.5, seed = 1) %>% dplyr::mutate(id = "a"),
        brown_fl_series(48, level = 200, slope = -2, seed = 2) %>% dplyr::mutate(id = "b"),
        brown_fl_series(40, start = "2013-01-01", level = 10, slope = 0.5, seed = 3) %>% dplyr::mutate(id = "c")
    ) %>%
        dplyr::select(id, date, value)

    nested <- panel %>%
        extend_timeseries(.id_var = id, .date_var = date, .length_future = 6) %>%
        nest_timeseries(.id_var = id, .length_future = 6) %>%
        split_nested_timeseries(.length_test = 6)

    rec <- recipes::recipe(value ~ date, data = extract_nested_train_split(nested))
    wf_fixed <- workflows::workflow() %>%
        workflows::add_model(brown_fl_spec(0.3)) %>%
        workflows::add_recipe(rec)
    wf_searched <- workflows::workflow() %>%
        workflows::add_model(brown_fl_spec(init = "first")) %>%
        workflows::add_recipe(rec)

    nested_fit <- fc_nested_fit(
        nested, wf_fixed, wf_searched,
        control = control_nested_fit(verbose = FALSE)
    )
    expect_identical(nrow(extract_nested_error_report(nested_fit)), 0L)

    test_fc  <- extract_nested_test_forecast(nested_fit)
    test_acc <- extract_nested_test_accuracy(nested_fit)
    for (i in seq_len(nrow(nested_fit))) {
        id    <- nested_fit$id[i]
        train <- extract_nested_train_split(nested_fit, i)
        test  <- extract_nested_test_split(nested_fit, i)
        for (m in 1:2) {
            direct <- if (m == 1) brown_fl_fit(train, alpha = 0.3) else brown_fl_fit(train, init = "first")
            expected <- brown_fl_path(brown_fl_model(direct), 6)
            pred <- test_fc[test_fc$id == id & test_fc$.key == "prediction" & test_fc$.model_id == m, ]
            expect_identical(pred$.index, test$date, info = id)
            expect_equal(pred$.value, expected, info = paste(id, m))
            acc <- test_acc[test_acc$id == id & test_acc$.model_id == m, ]
            expect_equal(acc$mae, mean(abs(test$value - expected)), info = paste(id, m))
        }
    }

    nested_refit <- fc_nested_refit(nested_fit, control = control_nested_refit(verbose = FALSE))
    expect_identical(nrow(extract_nested_error_report(nested_refit)), 0L)

    future_fc <- extract_nested_future_forecast(nested_refit)
    for (i in seq_len(nrow(nested_refit))) {
        id     <- nested_refit$id[i]
        actual <- nested_refit$.actual_data[[i]]
        tbl    <- extract_nested_fc_table(nested_refit, i)

        model_fixed <- brown_fl_model(tbl$.model[[1]])
        expect_identical(model_fixed$alpha, 0.3, info = id)
        expect_true(model_fixed$alpha_fixed, info = id)
        expect_identical(model_fixed$n, nrow(actual), info = id)

        model_searched <- brown_fl_model(tbl$.model[[2]])
        expect_equal(model_searched, brown_fl_model(brown_fl_fit(actual, init = "first")), info = id)

        for (m in 1:2) {
            model <- if (m == 1) model_fixed else model_searched
            pred  <- future_fc[future_fc$id == id & future_fc$.key == "prediction" & future_fc$.model_id == m, ]
            expect_identical(pred$.index, brown_fl_months(max(actual$date), 6), info = id)
            expect_equal(pred$.value, brown_fl_path(model, 6), info = paste(id, m))
        }
    }
})


# RECIPE WORKFLOW ----

test_that("a recipe workflow with regressors fits brown on the outcome alone through the table cycle", {

    data <- brown_fl_series(60)
    set.seed(5)
    data$x1    <- stats::rnorm(60)
    data$promo <- factor(rep(c("no", "yes"), 30))
    train  <- data[1:48, ]
    test   <- data[49:60, ]
    future <- tibble::tibble(
        date  = brown_fl_months(max(data$date), 6),
        x1    = stats::rnorm(6),
        promo = factor(c("no", "yes", "no", "yes", "no", "yes"))
    )

    rec <- recipes::recipe(value ~ date + x1 + promo, data = train) %>%
        recipes::step_date(date, features = "month") %>%
        recipes::step_dummy(recipes::all_nominal_predictors()) %>%
        recipes::step_normalize(x1)

    wf_fit <- function(spec, rows) {
        workflows::workflow() %>%
            workflows::add_model(spec) %>%
            workflows::add_recipe(rec) %>%
            fit(rows)
    }
    fixed    <- wf_fit(brown_fl_spec(0.25), train)
    searched <- wf_fit(brown_fl_spec(lead = 2), train)

    # The regressors are ignored: the same model as a fit on the dates alone
    expect_equal(brown_fl_model(fixed), brown_fl_model(brown_fl_fit(train, alpha = 0.25)))
    expect_equal(brown_fl_model(searched), brown_fl_model(brown_fl_fit(train, lead = 2)))

    calib <- fc_table(fixed, searched) %>% fc_calibrate(test)
    expect_identical(calib$.type, c("Test", "Test"))
    expect_equal(
        calib$.calibration_data[[1]]$.prediction,
        brown_fl_path(brown_fl_model(fixed), 12)
    )
    acc <- fc_accuracy(calib)
    expect_true(all(is.finite(acc$rmse)))

    refit <- fc_refit(calib, data)
    model_fixed    <- brown_fl_model(refit$.model[[1]])
    model_searched <- brown_fl_model(refit$.model[[2]])
    expect_identical(model_fixed$alpha, 0.25)
    expect_true(model_fixed$alpha_fixed)
    expect_equal(model_fixed, brown_fl_model(brown_fl_fit(data, alpha = 0.25)))
    expect_equal(model_searched, brown_fl_model(brown_fl_fit(data, lead = 2)))

    fc   <- fc_forecast(refit, new_data = future, actual_data = data)
    pred <- fc[fc$.key == "prediction", ]
    expect_identical(pred$.index, rep(future$date, 2))
    expect_equal(pred$.value, c(brown_fl_path(model_fixed, 6), brown_fl_path(model_searched, 6)))
})


# UNATTACHED PACKAGE ----

test_that("a saved brown fit is calibrated, refit and forecast when the package is loaded but not attached", {

    skip_on_cran()

    # The child process loads the installed package (see test-registry.R)
    libs <- .libPaths()
    skip_if_not(
        any(file.exists(file.path(libs, "fcflow", "DESCRIPTION"))),
        "the package is not installed in a library"
    )

    data      <- brown_fl_series(60)
    model_fit <- brown_fl_fit(data[1:48, ], alpha = 0.35)
    saved     <- withr::local_tempfile(fileext = ".rds")
    result    <- withr::local_tempfile(fileext = ".rds")
    saveRDS(list(fit = model_fit, data = data), saved)

    script <- withr::local_tempfile(fileext = ".R")
    writeLines(c(
        paste0(".libPaths(", paste(deparse(libs), collapse = ""), ")"),
        paste0("saved <- readRDS(", deparse(saved), ")"),
        "fit  <- saved$fit",
        "data <- saved$data",
        "stopifnot(!'package:fcflow' %in% search())",
        "pred  <- predict(fit, new_data = data[49:54, ])",
        "calib <- fcflow::fc_calibrate(fcflow::fc_table(fit), data[49:60, ])",
        "acc   <- fcflow::fc_accuracy(calib)",
        "refit <- fcflow::fc_refit(calib, data)",
        "fc    <- fcflow::fc_forecast(refit, h = 6, actual_data = data)",
        "spec  <- parsnip::set_engine(fcflow::exp_smoothing(smooth_level = 0.35), 'brown')",
        "fresh <- parsnip::fit(spec, value ~ date, data = data)",
        "params <- if (requireNamespace('tune', quietly = TRUE)) {",
        "    tune::extract_parameter_set_dials(",
        "        parsnip::set_engine(fcflow::exp_smoothing(smooth_level = tune::tune()), 'brown')",
        "    )$id",
        "} else {",
        "    'smooth_level'",
        "}",
        "stopifnot(!'package:fcflow' %in% search())",
        paste0(
            "saveRDS(list(pred = pred$.pred, acc = acc, model = refit$.model[[1]]$fit$models$model_1, ",
            "fresh = fresh$fit$models$model_1, fc = fc, params = params), ", deparse(result), ")"
        ),
        "cat('brown flow ok\\n')"
    ), script)

    out <- suppressWarnings(system2(
        file.path(R.home("bin"), "Rscript"),
        c("--vanilla", shQuote(script)),
        stdout = TRUE, stderr = TRUE
    ))
    expect_true(any(out == "brown flow ok"), info = paste(out, collapse = "\n"))
    if (!file.exists(result)) {
        return(invisible())
    }

    child <- readRDS(result)
    expect_equal(child$pred, predict(model_fit, new_data = data[49:54, ])$.pred)
    expect_equal(child$acc, fc_accuracy(fc_calibrate(fc_table(model_fit), data[49:60, ])))
    expect_identical(child$model$alpha, 0.35)
    expect_true(child$model$alpha_fixed)
    expect_identical(child$model$n, 60L)
    expect_equal(child$model, child$fresh)
    pred <- child$fc[child$fc$.key == "prediction", ]
    expect_identical(pred$.index, brown_fl_months(max(data$date), 6))
    expect_equal(pred$.value, brown_fl_path(child$model, 6))
    expect_identical(child$params, "smooth_level")
})
