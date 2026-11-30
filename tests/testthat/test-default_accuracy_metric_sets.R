
test_that("default_forecast_accuracy_metric_set works", {

    skip_on_cran()

    set.seed(1)
    data <- tibble(
        time  = tk_make_timeseries("2020", by = "sec", length_out = 10),
        y     = 1:10 + rnorm(10),
        y_hat = 1:10 + rnorm(10)
    )

    # Create a metric summarizer function from the metric set
    calc_default_metrics <- default_forecast_accuracy_metric_set(yardstick::mae)

    # Apply the metric summarizer to new data
    ret <- calc_default_metrics(data, y, y_hat)

    expect_equal(nrow(ret), 7)
})

test_that("summarize_accuracy_metrics works", {

    skip_on_cran()

    predictions_tbl <- tibble(
        group = c(rep("model_1", 4),
                  rep("model_2", 4)),
        truth = c(1, 2, 3, 4,
                  1, 2, 3, 4),
        estimate = c(1.2, 2.0, 2.5, 2.9,
                     0.9, 1.9, 3.3, 3.9)
    )

    accuracy_tbl <- predictions_tbl %>%
        group_by(group) %>%
        summarize_accuracy_metrics(
            truth, estimate,
            metric_set = default_forecast_accuracy_metric_set()
        )

    expect_equal(ncol(accuracy_tbl), 7)


    accuracy_tbl <- predictions_tbl %>%
        group_by(group) %>%
        summarize_accuracy_metrics(
            truth, estimate,
            metric_set = default_forecast_accuracy_metric_set(
                yardstick::mae
            )
        )

    expect_equal(ncol(accuracy_tbl), 8)

})

test_that("summarize_accuracy_metrics() stops when the metric set fails for a group", {

    # mase() cannot be computed for group b, which has one row
    predictions_tbl <- tibble(
        group    = c("a", "a", "a", "a", "b"),
        truth    = c(1, 2, 3, 4, 5),
        estimate = c(1.2, 2.0, 2.5, 4.1, 5.5)
    )
    metrics <- yardstick::metric_set(yardstick::mae, yardstick::mase)
    grouped <- group_by(predictions_tbl, group)

    expect_error(
        summarize_accuracy_metrics(grouped, truth, estimate, metric_set = metrics),
        "mase"
    )

    # The groups that can be computed give no warning and no attribute
    ok <- expect_no_warning(
        summarize_accuracy_metrics(
            dplyr::filter(grouped, group == "a"), truth, estimate,
            metric_set = metrics
        )
    )
    expect_equal(names(ok), c("group", "mae", "mase"))
    expect_null(attr(ok, "metric_errors"))

    # fc_accuracy() computes the groups one at a time instead: the metric
    # that fails is NA for its group, and the error is kept for the warning
    by_group <- fcflow:::summarize_metrics(
        grouped,
        truth_expr         = rlang::quo(truth),
        estimate_expr      = rlang::quo(estimate),
        metric_set         = metrics,
        per_group_fallback = TRUE
    )
    expect_equal(by_group$group, c("a", "b"))
    expect_equal(by_group$mae, c(mean(c(0.2, 0, 0.5, 0.1)), 0.5))
    expect_false(is.na(by_group$mase[1]))
    expect_true(is.na(by_group$mase[2]))
    errors <- attr(by_group, "metric_errors")
    expect_length(errors, 1)
    expect_equal(errors[[1]]$metric, "mase")
    expect_equal(errors[[1]]$group$group, "b")

})
