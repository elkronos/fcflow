# FCFLOW ACCURACY ----

#' Calculate accuracy metrics
#'
#' Calculates forecast accuracy metrics for each model of a Model Table, using the yardstick
#' package.
#'
#' @param object A Model Table. Calibrate it with [fc_calibrate()] first, or give `new_data`.
#' @param new_data A tibble to calibrate the models on, or resamples
#'  (see [fc_calibrate()]). Replaces any calibration data in the table.
#' @param metric_set A [yardstick::metric_set()] of forecast accuracy (regression) metrics.
#' @param acc_by_id Whether to calculate the accuracy per time series. Default: `FALSE`.
#'  `TRUE` needs a table calibrated with `fc_calibrate(id = ...)`, and is the way to get a
#'  meaningful MASE for panel data (see Details).
#' @param quiet Hide errors (`TRUE`, the default), or display them as they occur?
#'  Also passed to [fc_calibrate()] if you give `new_data`.
#' @param ... Passed to [fc_calibrate()] if you give `new_data`: only
#'  `id`, the series identifier column, and `date_var`, the date column. `fc_accuracy()`
#'  ignores other arguments, and these two without `new_data`, with a warning.
#'
#' @return A tibble with the columns `.model_id`, `.model_desc` and `.type`, and one column per
#'  metric. With `acc_by_id = TRUE`, it also has the id column.
#'
#' @details
#'
#' [default_forecast_accuracy_metric_set()] gives these metrics:
#'
#' - MAE - Mean absolute error, `mae()`
#' - MAPE - Mean absolute percentage error, `mape()`
#' - MASE  - Mean absolute scaled error, `mase()`
#' - SMAPE - Symmetric mean absolute percentage error, `smape()`
#' - RMSE  - Root mean squared error, `rmse()`
#' - RSQ   - R-squared, `rsq()`
#'
#' __MASE__
#'
#' The default `mase()` divides by the mean absolute lag-1 change of the actual values in the
#' calibration data. The usual definition divides by the mean absolute error of the naive
#' forecast on the training data, or of the seasonal naive forecast for seasonal data. See
#' [default_forecast_accuracy_metric_set()] for seasonal or training-data scaling with
#' [yardstick::metric_tweak()].
#'
#' If you pool several time series, these changes run from one series into the next, so MASE
#' depends on the row order and the series levels. The other default metrics do not. You pool
#' series with `acc_by_id = FALSE`, without an `id` in [fc_calibrate()], or with an `id` that
#' holds several series (repeated timestamps).
#'
#' `fc_accuracy()` warns about pooled MASE: on every call if an `id` holds several series with
#' `acc_by_id = TRUE`, and once per R session otherwise. A call wrapped in
#' `suppressWarnings()` uses up that one warning. Set
#' `options(rlib_warning_verbosity = "verbose")` to see it on every call.
#'
#' __Resamples__
#'
#' For a table calibrated on resamples (see [fc_calibrate()]), `fc_accuracy()` computes each
#' metric for every resample and returns the mean. If it cannot compute a metric for one of
#' them, such as `rsq()` of a flat forecast, the mean is `NA`.
#'
#' __Models on Different Scales__
#'
#' The metrics compare the predictions with the actual values on the scale of each model. If
#' only some models transform the outcome, for example with `step_log()` or the formula
#' `log(value) ~ date`, their metrics cannot be compared with those of the others: an error of
#' 0.05 on the log scale is not better than one of 170 on the scale of the data. `fc_accuracy()`
#' then warns. It does not back-transform. To compare such models, back-transform the actual values
#' and predictions from [fc_residuals()] and use [summarize_accuracy_metrics()].
#'
#' __Failed Models__
#'
#' A model that failed calibration gets `NA` metrics, with a warning that names it and the
#' error. So does a model you replaced with [update_fc_model()], until you run [fc_calibrate()]
#' again.
#'
#' @examples
#' library(parsnip)
#' library(rsample)
#' library(yardstick)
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
#' # Models
#'
#' # Model 1: auto_arima
#' model_fit_arima <- arima_reg() %>%
#'     set_engine(engine = "auto_arima") %>%
#'     fit(value ~ date, data = training(splits))
#'
#'
#' # Model table
#'
#' models_tbl <- fc_table(
#'     model_fit_arima
#' )
#'
#' # Accuracy
#'
#' models_tbl %>%
#'     fc_calibrate(new_data = testing(splits)) %>%
#'     fc_accuracy(
#'         metric_set = metric_set(mae, rmse, rsq)
#'     )
#'
#'
#' @name fc_accuracy
NULL

#' @export
#' @rdname fc_accuracy
fc_accuracy <- function(object, new_data = NULL,
                               metric_set = default_forecast_accuracy_metric_set(),
                               acc_by_id = FALSE,
                               quiet = TRUE, ...) {
    if (!is_calibrated(object)) {
       if (is.null(new_data)) {
           rlang::abort("Model Table must be calibrated (see 'fc_calibrate()') or include 'new_data'.")
       }
    }

    UseMethod("fc_accuracy")
}

#' @export
fc_accuracy.default <- function(object, new_data = NULL,
                                       metric_set = default_forecast_accuracy_metric_set(),
                                       acc_by_id = FALSE,
                                       quiet = TRUE, ...) {
    rlang::abort(stringr::str_glue("Received an object of class: {class(object)[1]}. Expected an object of class:\n 1. 'fc_tbl' - A Model Table made with 'fc_table()' and calibrated with 'fc_calibrate()'."))
}


#' @export
fc_accuracy.fc_tbl <- function(object, new_data = NULL,
                                            metric_set = default_forecast_accuracy_metric_set(),
                                            acc_by_id = FALSE,
                                            quiet = TRUE, ...) {
    data <- object

    metrics <- metric_set

    # fc_calibrate() takes `id` from ... when new_data is given; a warning
    # names the other arguments. Only their names are read, so an unused
    # argument that cannot be evaluated gives the warning, not an error.
    calibrate_args <- calibrate_dots(
        rlang::enquos(...), fn = "fc_accuracy", calibrates = !is.null(new_data)
    )

    # Handle New Data ----
    if (!is.null(new_data)) {
        data <- rlang::eval_tidy(rlang::quo(
            fc_calibrate(data, new_data = new_data, quiet = quiet, !!!calibrate_args)
        ))
    }

    # Calibration made before fc_refit(): say so (once per session)
    inform_calibration_before_refit(data)

    # The id column goes next to the columns of the model table
    reserved_id <- if (acc_by_id) intersect(
        unlist(purrr::map(data$.calibration_data, calibration_id_cols)),
        c(".model_id", ".model_desc", ".type", ".nested.col")
    )
    if (length(reserved_id) > 0) {
        cli::cli_abort(c(
            "{.code acc_by_id = TRUE} does not work with an `id` named {.val {reserved_id}}: the accuracy table has a column with this name.",
            i = "Rename the column in the data, and calibrate again."
        ))
    }

    # Accuracy Calculation ----
    safe_calc_accuracy <- purrr::safely(calc_accuracy_2, otherwise = NA, quiet = quiet)

    data <- dplyr::ungroup(data)

    # A model replaced with update_fc_model() keeps its calibration
    # window, but has no predictions until it is calibrated again
    replaced <- is_replaced_model(data)

    acc_results <- purrr::map2(
        .x = data$.calibration_data,
        .y = replaced,
        .f = function(.data, .replaced) {
            if (.replaced) return(list(result = NA, error = NULL))
            safe_calc_accuracy(
                test_data  = .data,
                metric_set = metrics,
                by_id      = acc_by_id
            )
        }
    )

    # Metrics that failed for some ids only: their values are NA
    metric_errors <- purrr::map(acc_results, function(r) attr(r$result, "metric_errors"))
    acc_results   <- purrr::map(acc_results, function(r) {
        if (is.data.frame(r$result)) attr(r$result, "metric_errors") <- NULL
        r
    })
    single_row <- "mase" %in% names(attr(metrics, "metrics")) && !acc_by_id &&
        any(purrr::map_lgl(data$.calibration_data, ~ is.data.frame(.x) && nrow(.x) == 1))
    warn_accuracy_metric_errors(data$.model_id, metric_errors, single_row = single_row)

    # The verbs keep the expression of the former code (see
    # safe_fc_forecast_map())
    acc_tbls <- purrr::map(acc_results, "result")
    ret <- unnest_model_results(data, acc_tbls, drop = c(".model", ".calibration_data"))
    if (is.null(ret)) {
        ret <- data %>%
            dplyr::mutate(.nested.col = purrr::map(.env$acc_results, "result")) %>%
            dplyr::select(-.model, -.calibration_data) %>%
            tidyr::unnest(cols = .nested.col)
    }

    if (".nested.col" %in% names(ret)) {
        ret <- ret %>%
            dplyr::select(-.nested.col)
    }

    # Failed Models ----
    acc_failed <- !purrr::map_lgl(acc_results, ~ is.data.frame(.x$result))
    if (any(acc_failed)) {
        warn_accuracy_failures(data, acc_results, acc_failed, metrics, replaced)
    }

    # All models failed: no result had the metric columns
    metric_names <- names(attr(metrics, "metrics"))
    if (all(acc_failed)) {
        for (nm in setdiff(metric_names, names(ret))) ret[[nm]] <- rep(NA_real_, nrow(ret))
    }

    # Record the id column of `acc_by_id = TRUE` for table_fc_accuracy()
    id_cols <- intersect(calibration_id_cols(first_calibration_data(data)), names(ret))
    if (acc_by_id && length(id_cols) > 0) {
        attr(ret, "fc_id_cols") <- id_cols
        ret <- record_numeric_ids(ret, id_cols)
    }

    warn_partial_predictions(data)

    if (".model" %in% names(data)) {
        warn_outcome_scales(
            data$.model[!replaced], data$.model_id[!replaced], data$.calibration_data[!replaced],
            result = "The metrics of these models are on different scales, so they do not show which model is better."
        )
    }

    # MASE Check: several series pooled ----
    warn_pooled_mase(data$.calibration_data, metrics, acc_by_id)

    # MAPE/MAAPE Check: Intermittent Series ----
    # MAPE is Inf when an actual value is 0, and NA when 0 / 0 occurs. Rows
    # of failed models are NA everywhere and are not a sign of zeros. With
    # 0 / 0, other metrics such as SMAPE or rsq can be NA too, so one finite
    # metric is enough to show that the row was computed.
    if ("mape" %in% names(ret)) {
        other_cols   <- setdiff(intersect(metric_names, names(ret)), "mape")
        ok_rows      <- !ret$.model_id %in% data$.model_id[acc_failed]

        others_finite <- rep(TRUE, nrow(ret))
        if (length(other_cols) > 0) {
            others_finite <- rowSums(is.finite(as.matrix(ret[other_cols]))) > 0
        }

        mape_alert <- ok_rows & (is.infinite(ret$mape) | (is.na(ret$mape) & others_finite))

        if (any(mape_alert)) {
            cli::cli_alert_info(cli::col_yellow("We have detected a possible intermittent series, you can change the default metric set to the extended_forecast_accuracy_metric_set() containing the MAAPE metric, which is more appropriate for this type of series."))
        }
    }

    return(ret)
}

single_forecast_hint <- "Some metrics like `mase()` cannot be calculated with a single forecast observation. Try removing `mase` from the metrics by using: `fc_accuracy(metric_set = yardstick::metric_set( mae, mape, smape, rmse, rsq ))`."

# Rows of models replaced with update_fc_model() after calibration:
# no .type, but a calibration data frame
is_replaced_model <- function(data) {
    if (!".type" %in% names(data)) return(rep(FALSE, nrow(data)))
    is.na(data$.type) & purrr::map_lgl(data$.calibration_data, is.data.frame)
}

# Warns once about every model whose accuracy could not be calculated
warn_accuracy_failures <- function(data, acc_results, acc_failed, metric_set,
                                   replaced = rep(FALSE, nrow(data))) {

    has_calibration <- purrr::map_lgl(data$.calibration_data, is.data.frame)

    reasons <- purrr::pmap_chr(list(acc_results, has_calibration, replaced), function(res, has_cal, is_replaced) {
        if (is_replaced) {
            return("it was replaced with `update_fc_model()`. Run `fc_calibrate()` again.")
        }
        if (!has_cal) {
            return(paste0(
                "it has no calibration data: it failed calibration ",
                "(see `fc_calibrate(quiet = FALSE)`) or was replaced with ",
                "`update_fc_model()` and needs `fc_calibrate()` again."
            ))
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
        bullets <- c(bullets, i = single_forecast_hint)
    }

    signal_accuracy_problems(failed_ids, reasons[acc_failed])

    rlang::warn(c(
        paste0(
            "fc_accuracy(): Accuracy metrics could not be calculated for model(s) ",
            paste(failed_ids, collapse = ", "), ". Their metrics are NA."
        ),
        bullets
    ), class = "fc_models_failed")
}

# Warns about metrics that could not be computed for some ids (see
# summarize_metrics()). The other ids keep their metrics.
warn_accuracy_metric_errors <- function(model_ids, metric_errors, single_row = FALSE) {

    bullets    <- character()
    bullet_ids <- integer()
    by_group   <- FALSE
    for (i in seq_along(metric_errors)) {
        for (err in metric_errors[[i]]) {
            group <- paste(names(err$group), vapply(err$group, function(x) as.character(x), character(1)), collapse = ", ")
            msg   <- gsub("\\s+", " ", trimws(gsub("\n! ", "\n", err$message, fixed = TRUE)))
            if (nzchar(group)) {
                group    <- paste0(", ", group)
                by_group <- TRUE
            }
            bullets    <- c(bullets, paste0("Model ", model_ids[i], group, ": `", err$metric, "()`: ", msg))
            bullet_ids <- c(bullet_ids, model_ids[i])
        }
    }
    if (length(bullets) == 0) return(invisible(NULL))

    signal_accuracy_problems(bullet_ids, sub("^Model [0-9]+(, |: )", "", bullets))

    n_more <- length(bullets) - 10
    if (n_more > 0) bullets <- c(bullets[1:10], paste0("... and ", n_more, " more"))
    names(bullets) <- rep("*", length(bullets))
    if (isTRUE(single_row)) bullets <- c(bullets, i = single_forecast_hint)

    rlang::warn(c(
        paste0(
            "fc_accuracy(): Some metrics could not be calculated",
            if (by_group) " for some series", ". They are NA:"
        ),
        bullets
    ), class = "fc_models_failed")
}

# Warns about models without a prediction for some rows. yardstick leaves these
# rows out, so the metrics of such a model cover other rows than those of the
# other models. Fitted values are not checked: the first ones are often NA.
warn_partial_predictions <- function(data) {

    n_missing <- purrr::map_int(data$.calibration_data, function(cal) {
        if (!is.data.frame(cal) || !all(c(".actual", ".prediction") %in% names(cal))) return(0L)
        sum(!is.na(cal$.actual) & is.na(cal$.prediction))
    })
    n_actual <- purrr::map_int(data$.calibration_data, function(cal) {
        if (is.data.frame(cal)) sum(!is.na(cal$.actual)) else 0L
    })
    type    <- if (".type" %in% names(data)) data$.type else rep(NA_character_, nrow(data))
    partial <- which(n_missing > 0 & n_missing < n_actual & type %in% "Test")
    if (length(partial) == 0) return(invisible(NULL))

    text <- paste0("no prediction for ", n_missing[partial], " of ", n_actual[partial], " actual values")
    signal_accuracy_problems(data$.model_id[partial], paste0("The accuracy covers only some rows: ", text, "."))

    bullets <- paste0("Model ", data$.model_id[partial], ": ", text)
    rlang::warn(c(
        "fc_accuracy(): Some models did not predict every row. Their metrics leave these rows out, so they are not comparable with those of the other models:",
        stats::setNames(bullets, rep("*", length(bullets)))
    ), class = "fc_partial_predictions")
}

# Tells a caller that mutes warnings, fc_nested_fit(), about accuracy problems.
# Without a handler for the class this does nothing.
signal_accuracy_problems <- function(model_id, message) {
    signalCondition(structure(
        class = c("fc_accuracy_problem", "condition"),
        list(message = "Accuracy problem", call = NULL, model_id = model_id, text = message)
    ))
    invisible(NULL)
}

# Warns when MASE is computed over several series at once. The default mase()
# divides by the mean absolute lag-1 change of the actual values, and in pooled
# data these changes run from one series into the next.
warn_pooled_mase <- function(calibration_data, metric_set, acc_by_id) {

    metric_names <- names(attr(metric_set, "metrics"))
    if (!any(grepl("mase", metric_names, fixed = TRUE))) return(invisible(FALSE))

    # "within_id" when acc_by_id = TRUE pools several series within an id,
    # "global" when the series are pooled across the data, "none" otherwise
    pooling <- function(cal) {
        if (!is.data.frame(cal) || ncol(cal) == 0) return("none")
        id_cols <- calibration_id_cols(cal)
        # Each resample gets its own MASE, so look for several series within any
        # of them: a series can start or end between two resamples
        origin  <- if (is_resampled_calibration(cal)) ".resample"
        # calc_accuracy_2() groups by the id column when there is exactly one.
        # An id with repeated timestamps still holds several series.
        if (acc_by_id && length(id_cols) == 1) {
            within_id <- anyDuplicated(cal[c(names(cal)[1], id_cols, origin)]) > 0
            return(if (within_id) "within_id" else "none")
        }
        several_ids <- any(purrr::map_lgl(id_cols, function(col) {
            pairs <- dplyr::distinct(cal[c(col, origin)])
            if (is.null(origin)) nrow(pairs) > 1 else anyDuplicated(pairs[[origin]]) > 0
        }))
        if (several_ids || anyDuplicated(cal[c(names(cal)[1], origin)]) > 0) "global" else "none"
    }

    pooled <- purrr::map_chr(calibration_data, pooling)
    if (all(pooled == "none")) return(invisible(FALSE))

    msg <- c(
        "fc_accuracy(): The calibration data holds several time series (an id column, or repeated timestamps in the data or within an id), and the accuracy pools them.",
        "!" = "`mase()` is scaled by the mean absolute lag-1 change of the pooled actual values. These changes run from one series into the next, so pooled MASE depends on the row order and the series levels.",
        "i" = "Calibrate with an `id` that identifies single series and use `acc_by_id = TRUE` for one MASE per series, or remove `mase` from the metric set."
    )

    if (any(pooled == "within_id")) {
        # The user asked for one MASE per id, but the id is coarser than the
        # series. Warn on every call.
        rlang::warn(msg, .frequency = "always")
    } else {
        # Global models on panel data hit this on every call, so the warning
        # is shown once per R session: rlang's "regularly" compares a difftime
        # in automatic units with 8 * 60 * 60, so it does not repeat the
        # warning in practice. A call wrapped in suppressWarnings() uses up
        # that one showing. options(rlib_warning_verbosity = "verbose") shows
        # it on every call.
        rlang::warn(
            msg,
            .frequency    = "regularly",
            .frequency_id = "fcflow_pooled_mase"
        )
    }

    invisible(TRUE)
}
