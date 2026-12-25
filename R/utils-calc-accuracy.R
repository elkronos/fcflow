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

    # MASE compares each value with the one before it
    test_data <- sort_calibration_rows(test_data, c(group_cols, if (resampled) ".resample"))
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

# Calibration rows (index first) in date order within the groups of the columns
# `group_cols`. A group that repeats dates holds several series, whose rows
# keep their order: sorting them by date would mix the series.
sort_calibration_rows <- function(cal, group_cols = character()) {
    if (!is.data.frame(cal) || nrow(cal) < 2) return(cal)
    index  <- cal[[1]]
    group  <- if (length(group_cols) == 0) rep(1L, nrow(cal)) else vctrs::vec_group_id(cal[group_cols])
    group  <- as.integer(group)
    pooled <- group %in% group[vctrs::vec_duplicate_detect(vctrs::data_frame(group = group, index = index)) & !is.na(index)]
    key    <- as.numeric(xtfrm(index))
    key[pooled] <- which(pooled)
    ord <- order(group, key)
    if (is.unsorted(ord)) dplyr::dplyr_row_slice(cal, ord) else cal
}
