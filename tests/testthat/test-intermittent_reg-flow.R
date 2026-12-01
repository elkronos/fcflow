# ---- INTERMITTENT_REG(): TUNING, TABLES, NESTED FITS AND WORKFLOWS ----
#
# The engines of intermittent_reg() go through the package's flows:
# tune_grid() over the weights and the aggregation period, the model table
# cycle (calibrate, accuracy, refit, forecast) for one series and for a
# panel, nested fits and refits, and recipe workflows with regressors. Each
# result is compared with a direct fit of the same spec on the same rows.
# The forecasts of every engine are flat, so a forecast of h rows is h copies
# of the stored forecast.

imf_series <- function(n = 72, start = "2014-01-01", rate = 0.3, size = 4, seed = 21) {
    set.seed(seed)
    tibble::tibble(
        date  = seq(as.Date(start), by = "month", length.out = n),
        value = ifelse(stats::runif(n) < rate, stats::rpois(n, size) + 1, 0)
    )
}

imf_panel <- function() {
    dplyr::bind_rows(
        imf_series(60, seed = 1) %>% dplyr::mutate(id = "a"),
        imf_series(60, rate = 0.15, size = 8, seed = 2) %>% dplyr::mutate(id = "b"),
        imf_series(48, start = "2015-01-01", rate = 0.5, size = 2, seed = 3) %>% dplyr::mutate(id = "c")
    ) %>%
        dplyr::select(id, date, value)
}

imf_spec <- function(engine, ...) {
    intermittent_reg(...) %>% parsnip::set_engine(engine)
}

imf_fit <- function(engine, data, ...) {
    imf_spec(engine, ...) %>% fit(value ~ date, data = data)
}

imf_bridge <- function(object) {
    if (inherits(object, "workflow")) object$fit$fit$fit else object$fit
}

imf_forecast <- function(object) {
    imf_bridge(object)$models$model_1$forecast
}

imf_months <- function(after, h) {
    seq(after, by = "month", length.out = h + 1)[-1]
}

# One spec per engine, with weights the user set for three of them
imf_specs <- function(id = NULL) {
    list(
        imf_spec("croston", id = id),
        imf_spec("sba", smooth_level = 0.2, id = id),
        imf_spec("tsb", smooth_level = 0.2, smooth_probability = 0.05, id = id),
        imf_spec("adida", aggregation_period = 3, id = id),
        imf_spec("adida", id = id)
    )
}


# TUNING ----

test_that("tune_grid() tunes the weights and the aggregation period sequentially on time series CV splits", {

    skip_if_not_installed("tune")
    skip_if_not_installed("rsample")

    data      <- imf_series(72)
    resamples <- timetk::time_series_cv(
        data, date_var = date,
        initial = 36, assess = 12, skip = 12, cumulative = TRUE, slice_limit = 3
    )
    rec <- recipes::recipe(value ~ date, data = data)

    check_grid <- function(spec, grid) {
        wf  <- workflows::workflow() %>% workflows::add_model(spec) %>% workflows::add_recipe(rec)
        res <- tune::tune_grid(
            wf,
            resamples = resamples,
            grid      = grid,
            metrics   = yardstick::metric_set(yardstick::rmse, yardstick::mae),
            control   = tune::control_grid(allow_par = FALSE)
        )
        expect_identical(nrow(tune::collect_notes(res)), 0L)

        params <- names(grid)
        got <- tune::collect_metrics(res, summarize = FALSE) %>%
            dplyr::filter(.metric == "rmse") %>%
            dplyr::arrange(dplyr::across(dplyr::all_of(c("id", params))))

        # Every slice and grid row equals a direct fit on the analysis rows
        expected <- purrr::map_dfr(seq_along(resamples$splits), function(i) {
            analysis   <- rsample::analysis(resamples$splits[[i]])
            assessment <- rsample::assessment(resamples$splits[[i]])
            purrr::map_dfr(seq_len(nrow(grid)), function(j) {
                direct <- tune::finalize_model(spec, grid[j, ]) %>% fit(value ~ date, data = analysis)
                pred   <- predict(direct, new_data = assessment)$.pred
                dplyr::bind_cols(
                    tibble::tibble(id = resamples$id[i]),
                    grid[j, ],
                    tibble::tibble(rmse = sqrt(mean((assessment$value - pred)^2)))
                )
            })
        }) %>%
            dplyr::arrange(dplyr::across(dplyr::all_of(c("id", params))))

        expect_identical(got$id, expected$id)
        for (p in params) expect_equal(got[[p]], expected[[p]])
        expect_equal(got$.estimate, expected$rmse, tolerance = 1e-12)
        res
    }

    # TSB: both weights
    tsb_spec <- imf_spec("tsb", smooth_level = tune::tune(), smooth_probability = tune::tune())
    tsb_grid <- tidyr::expand_grid(smooth_level = c(0.05, 0.3), smooth_probability = c(0.02, 0.2))
    tsb_res  <- check_grid(tsb_spec, tsb_grid)

    # The best weights become fixed weights, and a refit keeps them
    best      <- tune::select_best(tsb_res, metric = "rmse")
    final_wf  <- workflows::workflow() %>%
        workflows::add_model(tsb_spec) %>%
        workflows::add_recipe(rec) %>%
        tune::finalize_workflow(best)
    final_fit <- fit(final_wf, data[1:60, ])
    expect_identical(imf_bridge(final_fit)$extras$alpha, best$smooth_level)
    expect_identical(imf_bridge(final_fit)$extras$beta, best$smooth_probability)
    refit <- fc_table(final_fit) %>%
        fc_calibrate(data[61:72, ]) %>%
        fc_refit(data)
    expect_identical(imf_bridge(refit$.model[[1]])$extras$beta, best$smooth_probability)
    expect_identical(imf_bridge(refit$.model[[1]])$models$model_1$n_obs, 72L)

    # ADIDA: the aggregation period, an integer parameter
    adida_spec <- imf_spec("adida", aggregation_period = tune::tune())
    check_grid(adida_spec, tibble::tibble(aggregation_period = c(1L, 2L, 4L)))

    # SBA: a grid drawn from the range of smooth_level
    wf  <- workflows::workflow() %>%
        workflows::add_model(imf_spec("sba", smooth_level = tune::tune())) %>%
        workflows::add_recipe(rec)
    res <- tune::tune_grid(
        wf, resamples = resamples, grid = 3,
        metrics = yardstick::metric_set(yardstick::rmse),
        control = tune::control_grid(allow_par = FALSE)
    )
    expect_identical(nrow(tune::collect_notes(res)), 0L)
    alphas <- unique(tune::collect_metrics(res)$smooth_level)
    expect_length(alphas, 3)
    expect_true(all(alphas >= 0.001 & alphas <= 0.999))
})


# MODEL TABLE CYCLE ----

test_that("one series goes through calibrate, accuracy, refit and forecast with every engine", {

    data   <- imf_series(72)
    train  <- data[1:60, ]
    test   <- data[61:72, ]
    future <- tibble::tibble(date = imf_months(max(data$date), 6))

    fits <- lapply(imf_specs(), function(spec) fit(spec, value ~ date, data = train))
    tbl  <- do.call(fc_table, fits)
    adi  <- imf_bridge(fits[[5]])$models$model_1$aggregation_period
    expect_identical(
        tbl$.model_desc,
        c("CROSTON [0.100]", "SBA [0.200]", "TSB [0.200, 0.050]", "ADIDA [3, 0.100]", sprintf("ADIDA [%d, 0.100]", adi))
    )

    # Calibration on the test split: the flat forecast from the end of training
    calib <- fc_calibrate(tbl, test)
    expect_identical(calib$.type, rep("Test", 5))
    for (i in seq_along(fits)) {
        cal <- calib$.calibration_data[[i]]
        expect_identical(cal$date, test$date)
        expect_equal(cal$.prediction, rep(imf_forecast(fits[[i]]), 12), info = i)
        expect_equal(cal$.residuals, test$value - cal$.prediction, info = i)
    }
    # (rsq is left out: a flat forecast has no correlation with the actuals)
    acc <- fc_accuracy(calib, metric_set = yardstick::metric_set(yardstick::mae, yardstick::rmse))
    expect_equal(acc$mae[3], mean(abs(calib$.calibration_data[[3]]$.residuals)))

    # In-sample calibration uses the one-step fitted values
    calib_in <- fc_calibrate(tbl, train)
    expect_identical(calib_in$.type, rep("Fitted", 5))
    for (i in seq_along(fits)) {
        expect_equal(calib_in$.calibration_data[[i]]$.prediction, imf_bridge(fits[[i]])$data$.fitted, info = i)
    }

    # Intervals come from the test residuals; their lower bounds are not
    # limited to zero
    fcast <- fc_forecast(calib, new_data = test, actual_data = data)
    pred  <- fcast[fcast$.key == "prediction", ]
    expect_true(all(pred$.conf_lo < pred$.value & pred$.value < pred$.conf_hi))
    expect_true(any(pred$.conf_lo < 0))

    # Refit: the weights and period the user set stay; the default period is
    # computed again from all the data
    refit <- fc_refit(calib, data)
    expect_identical(refit$.model_desc[1:4], tbl$.model_desc[1:4])
    for (i in 1:4) {
        expect_equal(
            imf_bridge(refit$.model[[i]])$models$model_1,
            imf_bridge(fit(imf_specs()[[i]], value ~ date, data = data))$models$model_1,
            info = i
        )
    }
    expect_identical(imf_bridge(refit$.model[[4]])$models$model_1$aggregation_period, 3L)
    expect_identical(
        imf_bridge(refit$.model[[5]])$models$model_1$aggregation_period,
        as.integer(floor(max(which(data$value > 0)) / sum(data$value > 0) + 0.5))
    )

    # Forecast with h continues the monthly dates
    fc_h <- fc_forecast(refit, h = 6, actual_data = data)
    pred <- fc_h[fc_h$.key == "prediction", ]
    expect_identical(pred$.index, rep(future$date, 5))
    expected <- unlist(lapply(refit$.model, function(m) rep(imf_forecast(m), 6)))
    expect_equal(pred$.value, expected)

    # Forecast with new_data gives the same result
    expect_equal(fc_forecast(refit, new_data = future, actual_data = data), fc_h)
})

test_that("a panel goes through calibrate, accuracy, refit and forecast by id", {

    panel  <- imf_panel()
    train  <- panel %>% dplyr::group_by(id) %>% dplyr::slice_head(n = -12) %>% dplyr::ungroup()
    test   <- panel %>% dplyr::group_by(id) %>% dplyr::slice_tail(n = 12) %>% dplyr::ungroup()
    future <- panel %>%
        dplyr::group_by(id) %>%
        timetk::future_frame(date, .length_out = 6) %>%
        dplyr::ungroup()

    fits  <- lapply(imf_specs(id = "id"), function(spec) fit(spec, value ~ date + id, data = train))
    calib <- do.call(fc_table, fits) %>% fc_calibrate(test, id = "id")
    expect_identical(fits[[5]]$fit$desc, "ADIDA [auto, 0.100]")

    acc <- fc_accuracy(calib, acc_by_id = TRUE, metric_set = yardstick::metric_set(yardstick::mae))
    expect_identical(nrow(acc), 15L)
    expect_false(anyNA(acc$mae))

    fcast <- fc_forecast(calib, new_data = test, actual_data = panel, conf_by_id = TRUE, keep_data = TRUE)
    refit <- fc_refit(calib, data = panel)
    refit_fcast <- fc_forecast(refit, new_data = future, actual_data = panel, keep_data = TRUE)

    for (i in seq_along(fits)) {
        for (series in c("a", "b", "c")) {
            info   <- paste(i, series)
            single <- fit(imf_specs()[[i]], value ~ date, data = train[train$id == series, ])
            rows   <- fcast$.key == "prediction" & fcast$.model_id == i & fcast$id == series
            expect_equal(fcast$.value[rows], rep(imf_forecast(single), 12), info = info)
            expect_false(anyNA(fcast$.conf_lo[rows]), info = info)

            single <- fit(imf_specs()[[i]], value ~ date, data = panel[panel$id == series, ])
            rows   <- refit_fcast$.key == "prediction" & refit_fcast$.model_id == i & refit_fcast$id == series
            expect_equal(refit_fcast$.value[rows], rep(imf_forecast(single), 6), info = info)
        }
    }
})

test_that("a panel calibrated on its own training rows uses the in-sample fitted values", {

    panel  <- imf_panel()
    train  <- panel %>% dplyr::group_by(id) %>% dplyr::slice_head(n = -12) %>% dplyr::ungroup()
    inside <- train %>% dplyr::group_by(id) %>% dplyr::slice_tail(n = 6) %>% dplyr::ungroup()

    model_fit <- imf_spec("tsb", id = "id") %>% fit(value ~ date + id, data = train)
    calib     <- fc_table(model_fit) %>% fc_calibrate(inside, id = "id")
    expect_identical(calib$.type, "Fitted")
    cal_data <- calib$.calibration_data[[1]]
    for (series in c("a", "b", "c")) {
        single <- imf_fit("tsb", train[train$id == series, ])
        expect_equal(
            cal_data$.prediction[cal_data$id == series],
            utils::tail(imf_bridge(single)$data$.fitted, 6),
            info = series
        )
    }

    # Rows partly inside and partly after the training data of each id
    mixed <- panel %>%
        dplyr::group_by(id) %>%
        dplyr::slice_tail(n = 15) %>%
        dplyr::slice_head(n = 6) %>%
        dplyr::ungroup()
    cal_data <- fc_table(model_fit) %>%
        fc_calibrate(mixed, id = "id") %>%
        dplyr::pull(.calibration_data) %>%
        purrr::pluck(1)
    for (series in c("a", "b", "c")) {
        single <- imf_fit("tsb", train[train$id == series, ])
        expected <- c(utils::tail(imf_bridge(single)$data$.fitted, 3), rep(imf_forecast(single), 3))
        expect_equal(cal_data$.prediction[cal_data$id == series], expected, info = series)
    }
})


# NESTED ----

test_that("fc_nested_fit() and fc_nested_refit() fit each series and keep the user's arguments", {

    skip_on_cran()

    nested <- imf_panel() %>%
        extend_timeseries(.id_var = id, .date_var = date, .length_future = 6) %>%
        nest_timeseries(.id_var = id, .length_future = 6) %>%
        split_nested_timeseries(.length_test = 6)

    rec <- recipes::recipe(value ~ date, data = extract_nested_train_split(nested))
    specs <- list(
        imf_spec("croston", smooth_level = 0.2),
        imf_spec("adida", aggregation_period = 2)
    )
    wfs <- lapply(specs, function(spec) {
        workflows::workflow() %>% workflows::add_model(spec) %>% workflows::add_recipe(rec)
    })

    nested_fit <- fc_nested_fit(nested, wfs[[1]], wfs[[2]], control = control_nested_fit(verbose = FALSE))
    expect_identical(nrow(extract_nested_error_report(nested_fit)), 0L)

    test_fc <- extract_nested_test_forecast(nested_fit)
    for (i in seq_len(nrow(nested_fit))) {
        id    <- nested_fit$id[i]
        train <- extract_nested_train_split(nested_fit, i)
        test  <- extract_nested_test_split(nested_fit, i)
        for (m in 1:2) {
            expected <- imf_forecast(fit(specs[[m]], value ~ date, data = train))
            pred <- test_fc[test_fc$id == id & test_fc$.key == "prediction" & test_fc$.model_id == m, ]
            expect_identical(pred$.index, test$date, info = id)
            expect_equal(pred$.value, rep(expected, 6), info = paste(id, m))
        }
    }

    nested_refit <- fc_nested_refit(nested_fit, control = control_nested_refit(verbose = FALSE))
    expect_identical(nrow(extract_nested_error_report(nested_refit)), 0L)

    future_fc <- extract_nested_future_forecast(nested_refit)
    for (i in seq_len(nrow(nested_refit))) {
        id     <- nested_refit$id[i]
        actual <- nested_refit$.actual_data[[i]]
        tbl    <- extract_nested_fc_table(nested_refit, i)
        expect_identical(imf_bridge(tbl$.model[[1]])$extras$alpha, 0.2, info = id)
        expect_identical(imf_bridge(tbl$.model[[2]])$models$model_1$aggregation_period, 2L, info = id)
        for (m in 1:2) {
            expected <- imf_forecast(fit(specs[[m]], value ~ date, data = actual))
            pred <- future_fc[future_fc$id == id & future_fc$.key == "prediction" & future_fc$.model_id == m, ]
            expect_identical(pred$.index, imf_months(max(actual$date), 6), info = id)
            expect_equal(pred$.value, rep(expected, 6), info = paste(id, m))
        }
    }
})

test_that("nested model tables name the engines without their weights", {

    skip_on_cran()

    expect_identical(
        short_model_desc(c(
            "TSB [0.100, 0.100]", "BROWN [0.063]", "SNAIVE [12]", "CROSTON [0.100]",
            "ETS(M,AD,M)", "ARIMA(0,1,1)(0,1,1)[12] WITH DRIFT", NA
        )),
        c("TSB", "BROWN", "SNAIVE", "CROSTON", "ETSMADM", "ARIMA", NA)
    )

    nested <- imf_panel() %>%
        extend_timeseries(.id_var = id, .date_var = date, .length_future = 6) %>%
        nest_timeseries(.id_var = id, .length_future = 6) %>%
        split_nested_timeseries(.length_test = 6)

    # Two tsb models that differ only in their weights
    nested_fit <- fc_nested_fit(
        nested,
        imf_spec("tsb") %>% fit(value ~ date, data = extract_nested_train_split(nested)),
        imf_spec("tsb", smooth_level = 0.3, smooth_probability = 0.2) %>%
            fit(value ~ date, data = extract_nested_train_split(nested)),
        imf_spec("croston") %>% fit(value ~ date, data = extract_nested_train_split(nested)),
        control = control_nested_fit(verbose = FALSE)
    )
    acc <- extract_nested_test_accuracy(nested_fit)
    expect_identical(nrow(acc), 3L * nrow(nested_fit))
    expect_identical(acc$.model_desc, c("TSB", "TSB", "CROSTON")[acc$.model_id])

    nested_refit <- fc_nested_refit(nested_fit, control = control_nested_refit(verbose = FALSE))
    future_fc <- extract_nested_future_forecast(nested_refit)
    expect_setequal(future_fc$.model_desc[future_fc$.key == "prediction"], c("TSB", "CROSTON"))
})


# WORKFLOWS ----

test_that("regressors are ignored, in a formula and in a recipe workflow with an id", {

    data <- imf_series(48)
    set.seed(8)
    data$price <- stats::rnorm(48)

    for (engine in c("croston", "tsb", "adida")) {
        plain <- imf_fit(engine, data)
        with_x <- imf_spec(engine) %>% fit(value ~ date + price, data = data)
        expect_equal(imf_bridge(with_x)$models$model_1, imf_bridge(plain)$models$model_1, info = engine)
        expect_equal(imf_bridge(with_x)$data, imf_bridge(plain)$data, info = engine)
    }

    panel <- imf_panel()
    set.seed(9)
    panel$price <- stats::rnorm(nrow(panel))
    rec <- recipes::recipe(value ~ date + id + price, data = panel) %>%
        recipes::step_normalize(price)
    wf_fit <- workflows::workflow() %>%
        workflows::add_model(imf_spec("sba", id = "id")) %>%
        workflows::add_recipe(rec) %>%
        fit(panel)
    model_fit <- imf_spec("sba", id = "id") %>% fit(value ~ date + id, data = panel)

    # The recipe turns the id into a factor, the formula keeps it as text
    model_wf  <- dplyr::mutate(imf_bridge(wf_fit)$models$model_1, id = as.character(id))
    model_fml <- dplyr::mutate(imf_bridge(model_fit)$models$model_1, id = as.character(id))
    expect_equal(model_wf, model_fml)

    future <- panel %>%
        dplyr::group_by(id) %>%
        timetk::future_frame(date, .length_out = 3) %>%
        dplyr::ungroup() %>%
        dplyr::mutate(price = 0)
    expect_equal(predict(wf_fit, future)$.pred, predict(model_fit, future)$.pred)
})
