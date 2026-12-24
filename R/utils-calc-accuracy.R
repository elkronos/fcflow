# UTILITIES ----

calc_accuracy_2 <- function(train_data = NULL, test_data = NULL, metric_set, by_id = FALSE, ...) {

    metrics <- metric_set

    # Training Metrics
    train_metrics_tbl <- tibble::tibble()

    # Testing Metrics
    test_metrics_tbl <- tibble::tibble()

    # Check by_id. A model without calibration data (it failed calibration)
    # stops below and is reported as a failed model.
    group_cols <- character()
    if (by_id) {
        id_cols <- calibration_id_cols(test_data)
        if (length(id_cols) == 1) {
            group_cols <- id_cols
        } else if (is.data.frame(test_data)) {
            rlang::warn("The 'id' column in calibration data was not detected. Global accuracy is being returned.")
        }
    }

    # Resamples are measured one by one, then averaged
    resampled <- is_resampled_calibration(test_data)
    if (length(group_cols) > 0 || resampled) {
        test_data <- test_data %>%
            dplyr::group_by(dplyr::across(dplyr::all_of(c(group_cols, if (resampled) ".resample"))))
    }

    if (!is.null(test_data)) {

        # A metric that fails is NA (by id: for the ids it fails for), and the
        # other metrics are kept
        test_metrics_tbl <- summarize_metrics(
            data               = test_data,
            truth_expr         = rlang::quo(.actual),
            estimate_expr      = rlang::quo(.prediction),
            metric_set         = metrics,
            per_group_fallback = TRUE
        )
        metric_errors    <- attr(test_metrics_tbl, "metric_errors")
        test_metrics_tbl <- dplyr::ungroup(test_metrics_tbl)
        if (resampled) {
            test_metrics_tbl <- test_metrics_tbl %>%
                dplyr::group_by(dplyr::across(dplyr::all_of(group_cols))) %>%
                dplyr::summarise(dplyr::across(-dplyr::any_of(".resample"), mean), .groups = "drop")
        }
        metrics_tbl <- dplyr::bind_rows(train_metrics_tbl, test_metrics_tbl)

        # Metrics that failed for some ids (see summarize_metrics())
        attr(metrics_tbl, "metric_errors") <- metric_errors
    }

    return(metrics_tbl)
}
