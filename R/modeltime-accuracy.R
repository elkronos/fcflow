# MODELTIME ACCURACY ----

#' Calculate Accuracy Metrics
#'
#' This is a wrapper for `yardstick` that simplifies time series regression accuracy metric
#' calculations from a fitted `workflow` (trained workflow) or `model_fit` (trained parsnip model).
#'
#' @param object A Modeltime Table
#' @param new_data A `tibble` to predict and calculate residuals on.
#'  If provided, overrides any calibration data.
#' @param metric_set A `yardstick::metric_set()` that is used to summarize one or more
#'  forecast accuracy (regression) metrics.
#' @param acc_by_id Should a global or local model accuracy be produced? (Default: FALSE)
#'
#'  - When `FALSE`, a global model accuracy is provided.
#'
#'  - If `TRUE`, a local accuracy is provided group-wise for each time series ID.
#'    To enable local accuracy, an `id` must be provided during `modeltime_calibrate()`.
#'
#' @param quiet Hide errors (`TRUE`, the default), or display them as they occur?
#'  Also passed to [modeltime_calibrate()] when `new_data` is provided.
#' @param ... If `new_data` is provided, these parameters are passed to `modeltime_calibrate()`
#'
#'
#' @return A tibble with accuracy estimates.
#'
#' @details
#'
#' The following accuracy metrics are included by default via [default_forecast_accuracy_metric_set()]:
#'
#' - MAE - Mean absolute error, `mae()`
#' - MAPE - Mean absolute percentage error, `mape()`
#' - MASE  - Mean absolute scaled error, `mase()`
#' - SMAPE - Symmetric mean absolute percentage error, `smape()`
#' - RMSE  - Root mean squared error, `rmse()`
#' - RSQ   - R-squared, `rsq()`
#'
#' __Failed Models__
#'
#' A model whose metrics cannot be calculated, for example because it failed
#' calibration, gets `NA` metrics. A warning names each such model with the
#' error message.
#'
#' @examples
#' library(tidymodels)
#' library(dplyr)
#' library(lubridate)
#' library(timetk)
#'
#'
#' # Data
#' m750 <- m4_monthly %>% filter(id == "M750")
#'
#' # Split Data 80/20
#' splits <- initial_time_split(m750, prop = 0.8)
#'
#' # --- MODELS ---
#'
#' # Model 1: prophet ----
#' model_fit_prophet <- prophet_reg() %>%
#'     set_engine(engine = "prophet") %>%
#'     fit(value ~ date, data = training(splits))
#'
#'
#' # ---- MODELTIME TABLE ----
#'
#' models_tbl <- modeltime_table(
#'     model_fit_prophet
#' )
#'
#' # ---- ACCURACY ----
#'
#' models_tbl %>%
#'     modeltime_calibrate(new_data = testing(splits)) %>%
#'     modeltime_accuracy(
#'         metric_set = metric_set(mae, rmse, rsq)
#'     )
#'
#'
#' @name modeltime_accuracy
NULL

#' @export
#' @rdname modeltime_accuracy
modeltime_accuracy <- function(object, new_data = NULL,
                               metric_set = default_forecast_accuracy_metric_set(),
                               acc_by_id = FALSE,
                               quiet = TRUE, ...) {
    if (!is_calibrated(object)) {
       if (is.null(new_data)) {
           rlang::abort("Modeltime Table must be calibrated (see 'modeltime_calibrate()') or include 'new_data'.")
       }
    }

    UseMethod("modeltime_accuracy")
}

#' @export
modeltime_accuracy.default <- function(object, new_data = NULL,
                                       metric_set = default_forecast_accuracy_metric_set(),
                                       acc_by_id = FALSE,
                                       quiet = TRUE, ...) {
    rlang::abort(stringr::str_glue("Received an object of class: {class(object)[1]}. Expected an object of class:\n 1. 'mdl_time_tbl' - A Model Time Table made with 'modeltime_table()' and calibrated with 'modeltime_calibrate()'."))
}


#' @export
modeltime_accuracy.mdl_time_tbl <- function(object, new_data = NULL,
                                            metric_set = default_forecast_accuracy_metric_set(),
                                            acc_by_id = FALSE,
                                            quiet = TRUE, ...) {
    data <- object

    metrics <- metric_set

    # Handle New Data ----
    if (!is.null(new_data)) {
        data <- data %>%
            modeltime_calibrate(new_data = new_data, quiet = quiet, ...)
    }

    # Accuracy Calculation ----
    safe_calc_accuracy <- purrr::safely(calc_accuracy_2, otherwise = NA, quiet = quiet)

    data <- dplyr::ungroup(data)

    acc_results <- purrr::map(
        .x = data$.calibration_data,
        .f = function(.data) {
            safe_calc_accuracy(
                test_data  = .data,
                metric_set = metrics,
                by_id      = acc_by_id,
                ...
            )
        }
    )

    ret <- data %>%
        dplyr::mutate(.nested.col = purrr::map(acc_results, "result")) %>%
        dplyr::select(-.model, -.calibration_data) %>%
        tidyr::unnest(cols = .nested.col)

    if (".nested.col" %in% names(ret)) {
        ret <- ret %>%
            dplyr::select(-.nested.col)
    }

    # Failed Models ----
    acc_failed <- !purrr::map_lgl(acc_results, ~ is.data.frame(.x$result))
    if (any(acc_failed)) {
        warn_accuracy_failures(data, acc_results, acc_failed, metrics)
    }

    # MAPE/MAAPE Check: Intermittent Series ----
    # MAPE is Inf when an actual value is 0, and NA when 0 / 0 occurs. Rows
    # of failed models are NA everywhere and are not a sign of zeros.
    if ("mape" %in% names(ret)) {
        metric_names <- names(attr(metrics, "metrics"))
        other_cols   <- setdiff(intersect(metric_names, names(ret)), "mape")
        ok_rows      <- !ret$.model_id %in% data$.model_id[acc_failed]

        others_finite <- rep(TRUE, nrow(ret))
        if (length(other_cols) > 0) {
            others_finite <- rowSums(!is.finite(as.matrix(ret[other_cols]))) == 0
        }

        mape_alert <- ok_rows & (is.infinite(ret$mape) | (is.na(ret$mape) & others_finite))

        if (any(mape_alert)) {
            cli::cli_alert_info(cli::col_yellow("We have detected a possible intermittent series, you can change the default metric set to the extended_forecast_accuracy_metric_set() containing the MAAPE metric, which is more appropriate for this type of series."))
        }
    }

    return(ret)
}

# Warns once about every model whose accuracy could not be calculated
warn_accuracy_failures <- function(data, acc_results, acc_failed, metric_set) {

    has_calibration <- purrr::map_lgl(data$.calibration_data, is.data.frame)

    reasons <- purrr::map2_chr(acc_results, has_calibration, function(res, has_cal) {
        if (!has_cal) {
            return("it has no calibration data. Run `modeltime_calibrate()` again.")
        }
        msg <- if (is.null(res$error)) "unknown error" else conditionMessage(res$error)
        gsub("\\s+", " ", trimws(gsub("\n! ", "\n", msg, fixed = TRUE)))
    })

    failed_ids <- data$.model_id[acc_failed]
    bullets    <- paste0("Model ", failed_ids, ": ", reasons[acc_failed])
    names(bullets) <- rep("*", length(bullets))

    # MASE Check: forecast must be greater than 1
    n_forecast <- purrr::map_int(data$.calibration_data, function(cal) {
        if (is.data.frame(cal)) nrow(cal) else NA_integer_
    })
    if (isTRUE(any(n_forecast[acc_failed] == 1)) && "mase" %in% names(attr(metric_set, "metrics"))) {
        bullets <- c(bullets, i = "Some metrics like `mase()` cannot be calculated with a single forecast observation. Try removing `mase` from the metrics by using: `modeltime_accuracy(metric_set = yardstick::metric_set( mae, mape, smape, rmse, rsq ))`.")
    }

    rlang::warn(c(
        paste0(
            "modeltime_accuracy(): Accuracy metrics could not be calculated for model(s) ",
            paste(failed_ids, collapse = ", "), ". Their metrics are NA."
        ),
        bullets
    ))
}
