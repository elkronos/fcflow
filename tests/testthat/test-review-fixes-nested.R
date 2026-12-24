# Regression tests for nested forecasting and the forecast plot

daily_panel <- function(n = 60, ids = c("a", "b")) {
    set.seed(1)
    tidyr::expand_grid(id = ids, date = as.Date("2024-01-01") + seq_len(n) - 1) %>%
        dplyr::mutate(value = 100 + as.numeric(date - min(date)) + rnorm(dplyr::n()))
}
nest_panel <- function(data, future = 5, test = 10) {
    data %>%
        extend_timeseries(id, date, .length_future = future) %>%
        nest_timeseries(id, .length_future = future) %>%
        split_nested_timeseries(.length_test = test)
}
lm_wflw <- function(formula = value ~ date) {
    workflows::workflow() %>%
        workflows::add_model(parsnip::set_engine(parsnip::linear_reg(), "lm")) %>%
        workflows::add_recipe(recipes::recipe(formula, data = daily_panel()[-1]))
}
mean_wflw <- function() {
    workflows::workflow() %>%
        workflows::add_model(parsnip::set_engine(window_reg(window_size = 60), "window_function", window_function = mean)) %>%
        workflows::add_recipe(recipes::recipe(value ~ date, data = daily_panel()[-1]))
}

test_that("a tweaked metric keeps its direction under any name", {
    ccc_b  <- yardstick::metric_tweak("concordance_b", yardstick::ccc, bias = TRUE)
    set_b  <- yardstick::metric_set(ccc_b, yardstick::rmse)
    expect_equal(metric_direction(set_b, "concordance_b"), "maximize")
    expect_equal(metric_direction(set_b, "rmse"), "minimize")
    expect_equal(metric_direction(default_forecast_accuracy_metric_set(), "rsq"), "maximize")
    expect_equal(metric_direction(NULL, "rsq"), "minimize")
    expect_warning(metric_direction(set_b, "unknown"), class = "fc_metric_direction_unknown")

    fitted <- suppressWarnings(fc_nested_fit(
        nest_panel(daily_panel()), mean_wflw(), lm_wflw(), metric_set = set_b, control = control_nested_fit(verbose = FALSE)
    ))
    best <- extract_nested_best_model_report(fc_nested_select_best(fitted, metric = "concordance_b"))
    # The series are straight lines, so the linear model is the best one
    expect_equal(best$.model_id, c(2L, 2L))
})

test_that("nested fits report warnings that make a result unreliable", {
    nested <- nest_panel(daily_panel())
    expect_warning(
        fitted <- fc_nested_fit(nested, lm_wflw(), conf_method = "conformal_split", control = control_nested_fit(verbose = FALSE)),
        class = "fc_nested_unreliable"
    )
    report <- extract_nested_warning_report(fitted)
    expect_setequal(report$id, c("a", "b"))
    expect_match(report$.warning_desc, "at least 19")
    # Warnings are not errors
    expect_equal(nrow(extract_nested_error_report(fitted)), 0)

    # Enough test rows: nothing to report
    long <- nest_panel(daily_panel(), test = 25)
    fitted <- expect_no_warning(
        fc_nested_fit(long, lm_wflw(), conf_method = "conformal_split", control = control_nested_fit(verbose = FALSE))
    )
    expect_equal(nrow(extract_nested_warning_report(fitted)), 0)
})

test_that("the parallel nested fit reports the same warnings", {
    skip_if_quick()
    withr::defer(parallel_stop())
    parallel_start(2)
    nested <- nest_panel(daily_panel())
    run <- function(allow_par) {
        suppressWarnings(fc_nested_fit(
            nested, lm_wflw(), conf_method = "conformal_split",
            control = control_nested_fit(verbose = FALSE, allow_par = allow_par, cores = if (allow_par) 2 else 1)
        ))
    }
    expect_equal(extract_nested_warning_report(run(TRUE)), extract_nested_warning_report(run(FALSE)))
})

test_that("a refit without future data logs an error instead of a forecast", {
    nested <- nest_panel(daily_panel())
    nested$.future_data <- purrr::map(nested$.future_data, ~ .x[0, ])
    fitted <- fc_nested_fit(nested, lm_wflw(), control = control_nested_fit(verbose = FALSE))
    refit  <- suppressWarnings(fc_nested_refit(fitted, control = control_nested_refit(verbose = FALSE)))
    expect_equal(nrow(extract_nested_future_forecast(refit)), 0)
    expect_equal(extract_nested_error_report(refit)$.stage, c("future_forecast", "future_forecast"))
    # A new horizon still works
    fcast <- fc_nested_forecast(refit, h = 3, include_actual = FALSE, control = control_nested_forecast(verbose = FALSE))
    expect_equal(nrow(fcast), 6)
})

test_that("a quoted id works with .length_actual", {
    data <- daily_panel()
    expect_equal(
        suppressWarnings(nest_timeseries(data, "id", .length_future = 5, .length_actual = 20)),
        suppressWarnings(nest_timeseries(data, id, .length_future = 5, .length_actual = 20))
    )
})

test_that("nested settings are checked before the fit", {
    nested <- nest_panel(daily_panel())
    expect_error(fc_nested_fit(nested, lm_wflw(), conf_interval = 95), "conf_interval")
    expect_error(fc_nested_fit(nested, lm_wflw(), conf_method = "junk"), "conf_method")
    expect_error(split_nested_timeseries(nested, .length_test = 0), "1 row or more")

    grouped <- fc_nested_fit(dplyr::group_by(nested, id), lm_wflw(), control = control_nested_fit(verbose = FALSE))
    plain   <- fc_nested_fit(nested, lm_wflw(), control = control_nested_fit(verbose = FALSE))
    expect_equal(extract_nested_test_accuracy(grouped), extract_nested_test_accuracy(plain))
})

test_that("a nested fit without intervals forecasts without intervals", {
    fitted <- fc_nested_fit(nest_panel(daily_panel()), lm_wflw(), conf_interval = NULL, control = control_nested_fit(verbose = FALSE))
    refit  <- fc_nested_refit(fitted, control = control_nested_refit(verbose = FALSE))
    fcast  <- fc_nested_forecast(refit, h = 3, control = control_nested_forecast(verbose = FALSE))
    expect_false(".conf_lo" %in% names(fcast))
})

test_that("one-step forecasts show as points in a grouped plot", {
    end_dates <- as.Date(c("2024-01-10", "2024-01-20"))
    fcast <- purrr::map2(c("a", "b"), end_dates, function(id, end) {
        tibble::tibble(
            id = id, .model_id = c(rep(NA, 9), 1L), .model_desc = c(rep("ACTUAL", 9), "LM"),
            .key = factor(c(rep("actual", 9), "prediction"), levels = c("actual", "prediction")),
            .index = end - 9:0, .value = 1:10, .conf_lo = NA_real_, .conf_hi = NA_real_
        )
    }) %>% dplyr::bind_rows()
    g <- plot_fc_forecast(dplyr::group_by(fcast, id), .interactive = FALSE, .legend_max_width = 5)
    points <- which(purrr::map_lgl(g$layers, ~ inherits(.x$geom, "GeomPoint")))
    expect_length(points, 1)
    expect_equal(nrow(ggplot2::layer_data(g, points)), 2)
})

test_that("a model that failed is in the error report only", {
    failing <- lm_wflw() %>%
        workflows::update_recipe(
            recipes::recipe(value ~ date, data = daily_panel()[-1]) %>% recipes::step_mutate(date = stop("boom"))
        )
    fitted <- suppressWarnings(fc_nested_fit(nest_panel(daily_panel()), lm_wflw(), failing, control = control_nested_fit(verbose = FALSE)))
    expect_equal(extract_nested_error_report(fitted)$.model_id, c(2L, 2L))
    expect_equal(nrow(extract_nested_warning_report(fitted)), 0)
})
