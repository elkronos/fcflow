# DEFAULT FORECAST ACCURACY METRIC SET ----
#' Forecast accuracy metric sets
#'
#' Create a [yardstick::metric_set()] with common forecast accuracy metrics.
#' [fc_accuracy()] and [fc_nested_fit()] use `default_forecast_accuracy_metric_set()`
#' unless you pass another set.
#'
#' @param ... More `yardstick` metrics to add to the set.
#'
#' @return A `yardstick` metric set, which is a function of a data frame and its truth and
#'  estimate columns.
#'
#' @details
#'
#' # Default metric set
#'
#' - MAE - Mean absolute error, [yardstick::mae()]
#' - MAPE - Mean absolute percentage error, [yardstick::mape()]
#' - MASE - Mean absolute scaled error, [yardstick::mase()]
#' - SMAPE - Symmetric mean absolute percentage error, [yardstick::smape()]
#' - RMSE - Root mean squared error, [yardstick::rmse()]
#' - RSQ - R-squared, [yardstick::rsq()]
#'
#' # Extended metric set
#'
#' `extended_forecast_accuracy_metric_set()` adds:
#'
#' - MAAPE - Mean arctangent absolute percentage error, [maape()]. Use it for intermittent
#'   data, where MAPE returns `Inf`. It needs the TSrepr package.
#'
#' # How MASE is scaled
#'
#' Both sets use [yardstick::mase()] with its defaults, `m = 1` and no `mae_train`.
#' It divides the mean absolute error by the mean absolute lag-1 change of the
#' actual values in the data it gets. In [fc_accuracy()] these are the
#' calibration (test) data, so the scale is a non-seasonal naive forecast inside
#' the test window. Hyndman and Koehler (2006) scale by the naive error of the
#' training data instead. You can rank models calibrated on the same data by these
#' values, but do not compare them with MASE values computed elsewhere.
#' MASE needs more than `m` observations, so it fails for a single test observation.
#'
#' - To scale by a season, add a tweaked metric such as
#'   `metric_tweak("mase12", mase, m = 12)` for monthly data.
#' - To scale by the training data, compute the mean absolute (seasonal) naive error of
#'   one series' training data and pass it as
#'   `metric_tweak("mase_train", mase, mae_train = value)`.
#'
#' If the calibration data pool several time series, the lag-1 changes run from one
#' series into the next. Use `fc_accuracy(acc_by_id = TRUE)` to get one MASE per series.
#'
#' @seealso
#' - [yardstick::metric_tweak()] changes the arguments of a metric.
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
#' # Create the default metric set
#' default_forecast_accuracy_metric_set()
#'
#' # A metric set is a function
#' calc_default_metrics <- default_forecast_accuracy_metric_set()
#'
#' # Apply it to data
#' calc_default_metrics(fake_data, y, yhat)
#'
#' # Make a version of mase() with seasonality = 12 (monthly)
#' mase12 <- metric_tweak(.name = "mase12", .fn = mase, m = 12)
#'
#' # Add it to the default metric set
#' my_metric_set <- default_forecast_accuracy_metric_set(mase12)
#' my_metric_set
#'
#' # Apply the new metric set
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
#' Summarize accuracy metrics in one row per group
#'
#' Computes the metrics of a yardstick metric set and returns one column per metric.
#'
#' @param data A data frame with the true and the predicted values. Group it with
#'  `dplyr::group_by()` to get one row per group.
#' @param truth The column with the true values (numeric, unquoted).
#' @param estimate The column with the predicted values (numeric, unquoted).
#' @param metric_set A `yardstick::metric_set()` with the metrics to compute.
#'
#' @return An ungrouped tibble with one column per metric, after the group
#'   columns. A metric name that occurs twice gets a suffix, such as `mae_1`.
#'
#'   If one metric fails, the function stops, for example for `mase()` of a
#'   group with one row. `fc_accuracy(acc_by_id = TRUE)` instead returns `NA`, with a
#'   warning, for each series and metric that fails.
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
    if (!per_group_fallback) {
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

# The metrics of grouped data, one metric at a time. A metric that fails for the
# grouped data is computed one group at a time, and is NA for the groups it
# fails for. Returns the metrics in the shape of the metric set's output (group
# columns, .metric, .estimator, .estimate), the errors (group, metric,
# message) and the number of metrics computed.
#
# A failed metric's row takes the .metric that the same metric reports in
# another group. That can differ from its name in the metric set: a metric
# made with yardstick::metric_tweak("mase2", mase) is `my_mase` in
# metric_set(my_mase) and reports `mase2`. The name in the metric set is used
# only when the metric failed in every group.
metrics_by_group <- function(data, truth_expr, estimate_expr, metric_set) {

    keys       <- dplyr::group_keys(data)
    parts      <- NULL
    metric_fns <- attr(metric_set, "metrics")

    errors <- list()
    n_ok   <- 0L
    rows   <- vector("list", length(metric_fns))

    for (j in seq_along(metric_fns)) {

        compute <- function(x) metric_fns[[j]](x, truth = !!truth_expr, estimate = !!estimate_expr)

        res <- tryCatch(compute(data), error = function(e) NULL)
        # A metric that ignores the groups gives one row for all of them
        if (!is.null(res) && all(names(keys) %in% names(res))) {
            n_ok      <- n_ok + nrow(res)
            rows[[j]] <- res
            next
        }

        if (is.null(parts)) parts <- dplyr::group_split(data)
        results <- lapply(parts, function(part) tryCatch(compute(part), error = identity))
        failed  <- purrr::map_lgl(results, inherits, "error")
        n_ok    <- n_ok + sum(!failed)

        reported <- if (all(failed)) names(metric_fns)[j] else results[[which(!failed)[1]]]$.metric[1]
        errors   <- c(errors, lapply(which(failed), function(i) list(
            group   = keys[i, , drop = FALSE],
            row     = i,
            metric  = names(metric_fns)[j],
            message = conditionMessage(results[[i]])
        )))
        results[failed] <- list(tibble::tibble(.metric = reported, .estimator = "standard", .estimate = NA_real_))
        rows[[j]] <- dplyr::bind_cols(
            keys[rep(seq_along(results), purrr::map_int(results, nrow)), , drop = FALSE],
            dplyr::bind_rows(results)
        )
    }

    # The errors of one group together, in the order of the groups
    errors <- errors[order(purrr::map_int(errors, "row"))]

    list(metrics = dplyr::bind_rows(rows), errors = errors, n_ok = n_ok)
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
#' Mean arctangent absolute percentage error of two vectors
#'
#' The vector version of [maape()]. It needs the TSrepr package.
#'
#' @param truth Numeric vector of true values.
#' @param estimate Numeric vector of predicted values.
#' @param na_rm `TRUE` (default) removes missing values. With `FALSE`, a missing value
#'  makes the result `NA`.
#' @param case_weights Not used in the calculation.
#' @param ... Not used.
#'
#' @return A number between 0 and 157.1. See [maape()].
#'
#' @export
maape_vec <- function(truth, estimate, na_rm = TRUE, case_weights = NULL, ...) {
    rlang::check_installed("TSrepr")
    chk <- .yardstick_check_and_remove_missing(truth, estimate, na_rm = na_rm, case_weights = case_weights)
    TSrepr::maape(chk$truth, chk$estimate)
}

# ---- MAAPE data.frame metric --------------------------------------------------
#' Mean arctangent absolute percentage error
#'
#' Use MAAPE for intermittent data, where zeros in the actual values make MAPE `Inf`.
#' MAAPE is 100 times the mean of `atan(abs((truth - estimate) / truth))`, so it
#' stays between 0 (best) and 157.1. It needs the TSrepr package.
#'
#' @param data A data frame with the true and the predicted values.
#' @param truth The column with the true values (numeric, unquoted).
#' @param estimate The column with the predicted values (numeric, unquoted).
#' @param na_rm `TRUE` (default) removes missing values. With `FALSE`, a missing value
#'  makes the result `NA`.
#' @param case_weights Not used in the calculation.
#' @param ... Not used.
#'
#' @return A tibble with the columns `.metric`, `.estimator` and `.estimate`.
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
