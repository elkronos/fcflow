# DEFAULT FORECAST ACCURACY METRIC SET ----
#' Forecast Accuracy Metrics Sets
#'
#' This is a wrapper for `metric_set()` with several common forecast / regression
#' accuracy metrics included. These are the default time series accuracy
#' metrics used with [fc_accuracy()].
#'
#' @param ... Add additional `yardstick` metrics
#'
#' @details
#'
#' # Default Forecast Accuracy Metric Set
#'
#' The primary purpose is to use the default accuracy metrics to calculate the following
#' forecast accuracy metrics using [fc_accuracy()]:
#'
#' - MAE - Mean absolute error, `mae()`
#' - MAPE - Mean absolute percentage error, `mape()`
#' - MASE - Mean absolute scaled error, `mase()`
#' - SMAPE - Symmetric mean absolute percentage error, `smape()`
#' - RMSE - Root mean squared error, `rmse()`
#' - RSQ - R-squared, `rsq()`
#'
#' Adding additional metrics is possible via `...`.
#'
#' # How MASE Is Scaled
#'
#' `mase()` is [yardstick::mase()] with its defaults, `m = 1` and no `mae_train`.
#' It divides the mean absolute error by the mean absolute lag-1 change of the
#' actual values in the data it is given. In [fc_accuracy()] that is the
#' calibration (test) data, so the scale is a non-seasonal naive forecast inside
#' the test window. This is not the definition of Hyndman and Koehler (2006),
#' which scales by the in-sample (seasonal) naive error of the training data.
#' The values rank models calibrated on the same data, but they cannot be
#' compared with MASE values computed elsewhere. MASE needs more than `m`
#' observations, so it fails for a single test observation.
#'
#' - Seasonal scaling: add a tweaked metric such as
#'   `metric_tweak("mase12", mase, m = 12)` for monthly data.
#' - Training-data scaling: compute the mean absolute (seasonal) naive error of
#'   one series' training data and pass it as
#'   `metric_tweak("mase_train", mase, mae_train = value)`.
#'
#' When the calibration data holds several time series and they are pooled,
#' the lag-1 changes run from one series into the next. Use
#' `fc_accuracy(acc_by_id = TRUE)` to get one MASE per series.
#'
#' # Extended Forecast Accuracy Metric Set
#'
#' Extends the default metric set by adding:
#'
#' - MAAPE - Mean Arctangent Absolute Percentage Error, [maape()].
#' MAAPE is designed for intermittent data where MAPE returns `Inf`.
#'
#' @seealso
#' - [yardstick::metric_tweak()] - For modifying `yardstick` metrics
#'
#' @examples
#' library(tibble)
#' library(dplyr)
#' library(timetk)
#' library(yardstick)
#'
#' fake_data <- tibble(
#'   y = c(1:12, 2*1:12),
#'   yhat = c(1 + 1:12, 2*1:12 - 1)
#' )
#'
#' # ---- HOW IT WORKS ----
#'
#' # Default Forecast Accuracy Metric Specification
#' default_forecast_accuracy_metric_set()
#'
#' # Create a metric summarizer function from the metric set
#' calc_default_metrics <- default_forecast_accuracy_metric_set()
#'
#' # Apply the metric summarizer to new data
#' calc_default_metrics(fake_data, y, yhat)
#'
#' # ---- ADD MORE PARAMETERS ----
#'
#' # Can create a version of mase() with seasonality = 12 (monthly)
#' mase12 <- metric_tweak(.name = "mase12", .fn = mase, m = 12)
#'
#' # Add it to the default metric set
#' my_metric_set <- default_forecast_accuracy_metric_set(mase12)
#' my_metric_set
#'
#' # Apply the newly created metric set
#' my_metric_set(fake_data, y, yhat)
#'
#' @name metric_sets
NULL

#' @importFrom yardstick mae mape mase smape rmse rsq
#' @export
#' @rdname metric_sets
default_forecast_accuracy_metric_set <- function(...) {
    yardstick::metric_set(
        yardstick::mae,
        yardstick::mape,
        yardstick::mase,
        yardstick::smape,
        yardstick::rmse,
        yardstick::rsq,
        ...
    )
}

# EXTENDED FORECAST ACCURACY METRIC SET ----
#' @importFrom yardstick mae mape mase smape rmse rsq
#' @export
#' @rdname metric_sets
extended_forecast_accuracy_metric_set <- function(...) {
    yardstick::metric_set(
        yardstick::mae,
        yardstick::mape,
        maape,
        yardstick::mase,
        yardstick::smape,
        yardstick::rmse,
        yardstick::rsq,
        ...
    )
}

# SUMMARIZE ACCURACY ----
#' Summarize Accuracy Metrics
#'
#' Summarizes yardstick metrics into one column per metric, one row per group.
#' `fc_accuracy()` uses the same summary, but falls back to one series at a
#' time when a metric fails (see Value).
#'
#' @param data A `data.frame` containing the truth and estimate columns.
#' @param truth The column identifier for the true results (numeric).
#' @param estimate The column identifier for the predicted results (numeric).
#' @param metric_set A `yardstick::metric_set` object specifying the metrics to compute.
#'
#' @return An ungrouped tibble with one column per metric, named by the
#'   metric's `.metric` value and holding its `.estimate`. Grouped data give one
#'   row per group, with the group columns first; other data give one row. A
#'   metric name that occurs twice gets a suffix, such as `mae_1`. When the
#'   metric set fails, for example for `mase()` of a group with one row, the
#'   function stops with that error. `fc_accuracy(acc_by_id = TRUE)` instead
#'   computes such series one at a time and returns `NA`, with a warning, for
#'   the metrics that fail.
#'
#' @examples
#' library(dplyr)
#'
#' predictions_tbl <- tibble(
#'   group = c("model 1", "model 1", "model 1",
#'             "model 2", "model 2", "model 2"),
#'   truth = c(1, 2, 3,
#'             1, 2, 3),
#'   estimate = c(1.2, 2.0, 2.5,
#'                0.9, 1.9, 3.3)
#' )
#'
#' predictions_tbl %>%
#'   dplyr::group_by(group) %>%
#'   summarize_accuracy_metrics(
#'     truth, estimate,
#'     metric_set = default_forecast_accuracy_metric_set()
#'   )
#'
#' @export
summarize_accuracy_metrics <- function(data, truth, estimate, metric_set) {
    summarize_metrics(
        data          = data,
        truth_expr    = rlang::enquo(truth),
        estimate_expr = rlang::enquo(estimate),
        metric_set    = metric_set
    )
}

# The work of summarize_accuracy_metrics(). `per_group_fallback = TRUE` is for
# fc_accuracy() only (through calc_accuracy_2()). With it, grouped data whose
# metric set fails are computed one group at a time: by id, a metric that
# fails for one series (mase() of a series with one row) would otherwise make
# every metric of every series NA. A metric that fails for a group is NA
# there, and the attribute "metric_errors" lists the group, the metric and
# the error, for fc_accuracy() to warn about. Without it, the error of the
# metric set stops the call.
summarize_metrics <- function(data, truth_expr, estimate_expr, metric_set,
                              per_group_fallback = FALSE) {
    data_tbl <- data
    metric_summarizer_fun <- metric_set
    group_nms <- dplyr::group_vars(data_tbl)

    metric_errors <- NULL
    if (length(group_nms) == 0 || !per_group_fallback) {
        metrics_tbl <- data_tbl %>%
            metric_summarizer_fun(!!truth_expr, !!estimate_expr)
    } else {
        metrics_tbl <- tryCatch(
            data_tbl %>% metric_summarizer_fun(!!truth_expr, !!estimate_expr),
            error = function(e) {
                by_group <- metrics_by_group(data_tbl, truth_expr, estimate_expr, metric_summarizer_fun)
                # Nothing could be computed: the error of the whole set
                if (by_group$n_ok == 0) stop(e)
                metric_errors <<- by_group$errors
                by_group$metrics
            }
        )
    }

    ret <- pivot_metrics_wider(metrics_tbl, group_nms)
    if (is.null(ret)) {
        ret <- metrics_tbl %>%
            dplyr::select(-dplyr::any_of(".estimator")) %>%
            dplyr::group_by(!!!rlang::syms(group_nms)) %>%
            dplyr::mutate(.metric = make.unique(.metric, sep = "_")) %>%
            dplyr::ungroup() %>%
            tidyr::pivot_wider(
                names_from = .metric,
                values_from = .estimate
            )
    }

    attr(ret, "metric_errors") <- metric_errors
    ret
}

# The metrics of grouped data, one group at a time. A group whose metric set
# fails gets one metric at a time, and a metric that fails is NA. Returns the
# metrics in the shape of the metric set's output (group columns, .metric,
# .estimator, .estimate), the errors (group, metric, message) and the number
# of metrics computed.
#
# A failed metric's row takes the .metric that the same metric reports in
# another group. That can differ from its name in the metric set: a metric
# made with yardstick::metric_tweak("mase2", mase) is `my_mase` in
# metric_set(my_mase) and reports `mase2`. The name in the metric set is used
# only when the metric failed in every group.
metrics_by_group <- function(data, truth_expr, estimate_expr, metric_set) {

    keys       <- dplyr::group_keys(data)
    parts      <- dplyr::group_split(data)
    metric_fns <- attr(metric_set, "metrics")
    fn_names   <- names(metric_fns)

    # The .metric of each metric, from a group where it was computed
    reported <- rep(NA_character_, length(metric_fns))

    errors <- list()
    n_ok   <- 0L
    rows   <- vector("list", length(parts))

    for (i in seq_along(parts)) {
        res <- tryCatch(
            metric_set(parts[[i]], !!truth_expr, !!estimate_expr),
            error = function(e) NULL
        )
        n_failed <- 0L
        if (is.null(res)) {
            res <- dplyr::bind_rows(lapply(seq_along(metric_fns), function(j) {
                tryCatch(
                    {
                        res_j <- metric_fns[[j]](parts[[i]], truth = !!truth_expr, estimate = !!estimate_expr)
                        if (nrow(res_j) == 1 && is.na(reported[j])) reported[j] <<- res_j$.metric
                        res_j
                    },
                    error = function(e) {
                        n_failed <<- n_failed + 1L
                        errors[[length(errors) + 1]] <<- list(
                            group   = keys[i, , drop = FALSE],
                            metric  = fn_names[j],
                            message = conditionMessage(e)
                        )
                        tibble::tibble(
                            .metric = fn_names[j], .estimator = "standard", .estimate = NA_real_,
                            .failed_metric = j
                        )
                    }
                )
            }))
        } else if (nrow(res) == length(metric_fns)) {
            # One row per metric, in the order of the metric set
            fill <- is.na(reported)
            reported[fill] <- res$.metric[fill]
        }
        n_ok <- n_ok + nrow(res) - n_failed
        rows[[i]] <- dplyr::bind_cols(keys[rep(i, nrow(res)), , drop = FALSE], res)
    }

    metrics <- dplyr::bind_rows(rows)
    if (".failed_metric" %in% names(metrics)) {
        j    <- metrics$.failed_metric
        name <- reported[j]
        swap <- !is.na(j) & !is.na(name)
        metrics$.metric[swap] <- name[swap]
        metrics$.failed_metric <- NULL
    }

    list(metrics = metrics, errors = errors, n_ok = n_ok)
}

# One row per group with one column per metric, for the usual yardstick
# output (the group columns, `.metric`, `.estimator` and `.estimate`, one row
# per group and metric). This is what summarize_metrics() gets from
# dropping `.estimator`, making repeated metric names unique within a group
# and tidyr::pivot_wider(), built with the vctrs calls of pivot_wider(): rows
# and columns in order of first appearance, NA for a missing pair. NULL for
# other shapes, repeated metric names, or names pivot_wider() would refuse;
# the caller then uses the verbs.
pivot_metrics_wider <- function(metrics_tbl, group_nms) {

    nms     <- setdiff(names(metrics_tbl), ".estimator")
    id_cols <- setdiff(nms, c(".metric", ".estimate"))

    usual <- is_plain_tibble(metrics_tbl) &&
        all(c(".metric", ".estimate") %in% nms) &&
        setequal(id_cols, group_nms) &&
        !anyDuplicated(names(metrics_tbl)) &&
        is.character(metrics_tbl$.metric) && !anyNA(metrics_tbl$.metric)
    if (!usual) return(NULL)

    keys   <- metrics_tbl[id_cols]
    row_id <- vctrs::vec_group_id(keys)
    if (vctrs::vec_duplicate_any(data.frame(row = row_id, metric = metrics_tbl$.metric))) return(NULL)

    n_rows  <- attr(row_id, "n")
    metrics <- vctrs::vec_unique(metrics_tbl$.metric)
    col_id  <- vctrs::vec_match(metrics_tbl$.metric, metrics)

    values <- vctrs::vec_init(metrics_tbl$.estimate, n_rows * length(metrics))
    values <- vctrs::vec_assign(values, row_id + n_rows * (col_id - 1L), metrics_tbl$.estimate)
    value_cols <- lapply(seq_along(metrics), function(j) {
        vctrs::vec_slice(values, seq_len(n_rows) + n_rows * (j - 1L))
    })
    names(value_cols) <- metrics

    out <- c(as.list(vctrs::vec_slice(keys, vctrs::vec_unique_loc(row_id))), value_cols)

    if (!is_check_unique_names(names(out))) return(NULL)

    tibble::new_tibble(out, nrow = n_rows)
}

# -------------------------------------------------------------------------
# yardstick 1.2.0+ compatibility helpers
# -------------------------------------------------------------------------
.yardstick_numeric_summarizer <- function(metric_nm, metric_fn,
                                          data, truth, estimate,
                                          na_rm = TRUE,
                                          case_weights = NULL,
                                          ...) {
    yardstick::numeric_metric_summarizer(
        name = metric_nm,
        fn = metric_fn,
        data = data,
        truth = {{ truth }},
        estimate = {{ estimate }},
        na_rm = na_rm,
        case_weights = NULL,  # Explicitly set to NULL for unweighted metrics
        fn_options = list()
    )
}

.yardstick_check_and_remove_missing <- function(truth, estimate, na_rm = TRUE, case_weights = NULL) {
    yardstick::check_numeric_metric(truth, estimate, case_weights = case_weights)
    if (isTRUE(na_rm) && yardstick::yardstick_any_missing(truth, estimate, case_weights)) {
        rm <- yardstick::yardstick_remove_missing(
            truth, estimate, case_weights = case_weights
        )
        list(truth = rm$truth, estimate = rm$estimate, case_weights = rm$case_weights)
    } else {
        list(truth = truth, estimate = estimate, case_weights = case_weights)
    }
}

# ---- MAAPE vector metric ------------------------------------------------------
#' Mean Arctangent Absolute Percentage Error
#'
#' Wrapper around `TSrepr::maape()` with yardstick-compatible interface.
#'
#' @param truth Numeric vector of ground-truth values.
#' @param estimate Numeric vector of predicted values.
#' @param na_rm Logical, whether to remove missing values before computation.
#' @param case_weights Optional numeric vector of non-negative case weights (not used by `maape_vec`).
#' @param ... Additional arguments (not used).
#'
#' @return A numeric value representing the Mean Arctangent Absolute Percentage Error.
#'
#' @export
maape_vec <- function(truth, estimate, na_rm = TRUE, case_weights = NULL, ...) {
    rlang::check_installed("TSrepr")
    chk <- .yardstick_check_and_remove_missing(truth, estimate, na_rm = na_rm, case_weights = case_weights)
    TSrepr::maape(chk$truth, chk$estimate)
}

# ---- MAAPE data.frame metric --------------------------------------------------
#' Mean Arctangent Absolute Percentage Error
#'
#' Useful when MAPE returns Inf (e.g., intermittent data with zeros).
#'
#' @param data A data frame containing the truth and estimate columns.
#' @param truth The column identifier for the true results (numeric).
#' @param estimate The column identifier for the predicted results (numeric).
#' @param na_rm Logical, whether to remove missing values before computation.
#' @param case_weights Optional column identifier for non-negative case weights (not used by `maape`).
#' @param ... Additional arguments (not used).
#'
#' @return A tibble with columns `.metric`, `.estimator`, and `.estimate`.
#'
#' @export
maape <- function(data, ...) {
    UseMethod("maape")
}

#' @export
#' @rdname maape
maape.data.frame <- function(data, truth, estimate, na_rm = TRUE, case_weights = NULL, ...) {
    .yardstick_numeric_summarizer(
        metric_nm = "maape",
        metric_fn = maape_vec,
        data = data,
        truth = {{ truth }},
        estimate = {{ estimate }},
        na_rm = na_rm,
        case_weights = NULL  # Explicitly set to NULL for unweighted metrics
    )
}

#' @export
maape <- yardstick::new_numeric_metric(maape, direction = "minimize")
