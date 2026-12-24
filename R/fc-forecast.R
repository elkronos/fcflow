# FCFLOW FORECAST ----

#' Forecast future data
#'
#' The goal of `fc_forecast()` is to simplify the process of
#' forecasting future data.
#'
#' @param object A Model Table. Each model needs its own `.model_id`.
#' @param new_data A `tibble` containing future information to forecast.
#'  If `NULL`, forecasts the calibration data.
#' @param h The forecast horizon (can be used instead of `new_data` for
#'  time series with no exogenous regressors).
#'  Extends the calibration data `h` periods into the future.
#'  Cannot be combined with `new_data`.
#' @param actual_data Reference data that is combined with the output tibble and given a `.key = "actual"`
#' @param conf_interval An estimated confidence interval based on the calibration data.
#'  This is designed to estimate future confidence from _out-of-sample prediction error_.
#'  A single proportion between 0 and 1, such as 0.95.
#' @param conf_by_id Whether or not to produce confidence interval estimates by an ID feature.
#'
#'  - When `FALSE`, a global model confidence interval is provided.
#'
#'  - If `TRUE`, a local confidence interval is provided group-wise for each time series ID.
#'    To enable local confidence interval, an `id` must be provided during `fc_calibrate()`.
#'    Has no effect when the table is not calibrated, because no intervals are computed.
#'
#' @param conf_method Algorithm used to produce confidence intervals. Choose one of:
#'
#'  - `conformal_default`: A normal approximation. Uses `qnorm()` with a standard deviation
#'    estimated from the out-of-sample (test set) residuals. Despite the name, it is not a
#'    conformal method.
#'
#'  - `conformal_split`: Uses the split conformal inference method described by Lei _et al_ (2018)
#'
#'  - `normal_by_horizon`: A normal approximation with one standard deviation per step ahead, so
#'    intervals widen with the horizon. Needs a table calibrated on resamples (see
#'    [fc_calibrate()]). Not available for nested forecasting.
#'
#' @param keep_data Whether or not to keep the `new_data` and `actual_data` as extra columns in the results.
#'  This can be useful if there is an important feature in the `new_data` and `actual_data` needed
#'  when forecasting. A column with the name of a forecast column (`.model_id`, `.model_desc`,
#'  `.key`, `.index`, `.value`, `.conf_lo` or `.conf_hi`) is kept with the prefix `data`, for
#'  example `data.value`, with a warning.
#'  Default: `FALSE`.
#' @param arrange_index Whether or not to sort the index in rowwise chronological order (oldest to newest) or to
#'  keep the original order of the data.
#'  Default: `FALSE`.
#' @param ... Arguments passed to [timetk::future_frame()] when `h` is used:
#'  `.inspect_weekdays`, `.inspect_months`, `.skip_values` and
#'  `.insert_values`. `fc_forecast()` ignores any other argument, and any
#'  argument when `h` is not used, with a warning.
#'
#'
#' @return
#' A tibble with predictions and time-stamp data. For ease of plotting and calculations,
#'  the column names are transformed to:
#'
#' - `.key`: Values labeled either "prediction" or "actual"
#' - `.index`: The timestamp index.
#' - `.value`: The value being forecasted.
#'
#' Additionally, if the Model Table has been previously calibrated using [fc_calibrate()],
#' you will gain confidence intervals.
#' - `.conf_lo`: The lower limit of the confidence interval.
#' - `.conf_hi`: The upper limit of the confidence interval.
#'
#' Additional descriptive columns are included:
#' - `.model_id`: Model ID from the Model Table
#' - `.model_desc`: Model Description from the Model Table
#'
#' Unnecessary columns are _dropped_ to save space:
#' - `.model`
#' - `.calibration_data`
#'
#' @details
#'
#' The `fc_forecast()` function prepares a forecast for visualization with
#' with [plot_fc_forecast()]. The forecast is controlled by `new_data` or `h`,
#' which can be combined with existing data (controlled by `actual_data`).
#' Confidence intervals are included if the incoming Model Table has been
#' calibrated using [fc_calibrate()].
#' Otherwise confidence intervals are not estimated.
#'
#' __New Data__
#'
#' When forecasting you can specify future data using `new_data`.
#' This is a future tibble with date column and columns for xregs
#'  extending the trained dates and exogonous regressors (xregs) if used.
#'
#'    - __Forecasting Evaluation Data__: By default, the `new_data` will use the `.calibration_data`
#'      if `new_data` is not provided.
#'      This is the equivalent of using `rsample::testing()` for getting test data sets.
#'    - __Forecasting Future Data__: See `timetk::future_frame()` for creating future tibbles.
#'    - __Xregs__: Can be used with this method
#'    - __Outcome__: Workflows forecast `new_data` without an outcome column by filling in a
#'      placeholder outcome so the recipe can run. When the recipe computes predictors from
#'      the outcome (for example `step_lag()` on the outcome), those predictors would come
#'      from the placeholder, so the model fails to forecast with an error. Add the outcome
#'      to `new_data` or use [recursive()].
#'    - __Postprocessors__: Workflows with a tailor postprocessor are not supported.
#'    - __Single-Series Models__: ARIMA, ETS, TBATS, STLM, NNETAR, ADAM, Croston, Theta,
#'      THIEF, naive and window models (without an id) forecast the rows of `new_data` in
#'      order, as consecutive periods after the end of their training data, and do not use
#'      the dates. A warning is shown when `new_data` has rows on or before the last training
#'      date (as with an rsample split made with `lag`), skips periods, or is not in date order.
#'      Window and SNAIVE models take the rows in date order, so rows out of date order do
#'      not warn for them. SNAIVE models that place seasons by calendar time also count
#'      skipped periods, so they warn only about rows on or before the last training date.
#'      NAIVE, Croston and window models whose window function returns one value forecast
#'      the same value for every row, so they also warn only about those rows.
#'
#'
#' __H (Horizon)__
#'
#' When forecasting, you can specify `h`. This is a phrase like "1 year",
#' which extends the `.calibration_data` (1st priority) or the `actual_data` (2nd priority)
#' into the future. `h` cannot be combined with `new_data`.
#'    - __Forecasting Future Data__: All forecasts using `h` are
#'      ___extended after the calibration data or actual_data___.
#'
#'    - Extending `.calibration_data` - Calibration data is given 1st priority.
#'      The forecast starts right after the last calibration date, also after
#'      [fc_refit()], which keeps the calibration data. When `actual_data` or
#'      the refit data end later than the calibration data, the forecast overlaps
#'      observed data and a message is shown. To forecast after the end of the data,
#'      pass `new_data = timetk::future_frame(<data>, .length_out = h)` instead.
#'      Internally, a call is made to `timetk::future_frame()` to
#'      expedite creating new data using the date feature.
#'    - Extending `actual_data` - If `h` is provided, and the model table has not been
#'      calibrated, the "actual_data" will be extended into the future. This is useful
#'      in situations where you want to go directly from `fc_table()` to `fc_forecast()`
#'      without calibrating or refitting.
#'    - __Future frame options__: In both cases, the arguments `.inspect_weekdays`,
#'      `.inspect_months`, `.skip_values` and `.insert_values` in `...` are passed
#'      to `timetk::future_frame()`, for example to skip holidays. The date column
#'      is found from the data.
#'    - __Xregs__: Cannot be used because future data must include new xregs.
#'      If xregs are desired, build a future data frame and use `new_data`.
#'
#' __Actual Data__
#'
#' This is reference data that contains the true values of the time-stamp data.
#' It helps in visualizing the performance of the forecast vs the actual data.
#'
#' When `h` is used and the Model Table has _not been calibrated_, then the
#' actual data is extended into the future periods that are defined by `h`.
#'
#' For a workflow, the actual values are the outcome after the recipe is applied to
#' `actual_data`, so they are on the same scale as the predictions (for example after
#' `step_log()`). Recipe steps that clean the outcome, such as `step_ts_clean()`,
#' imputation or smoothing, also clean these actual values. When such steps changed values
#' of `actual_data`, a warning names the steps and counts the changed values. When the
#' actual rows cannot be compared with `actual_data` (for example because the recipe
#' removes rows), the warning says that the steps can change them. Set `skip = TRUE` on
#' these steps so that only the training data is processed.
#'
#' __Confidence Interval Estimation__
#'
#' Confidence intervals (`.conf_lo`, `.conf_hi`) are estimated from the testing errors
#' (out-of-sample residuals) stored by [fc_calibrate()].
#' Each model (or each series, with `conf_by_id = TRUE`) gets one interval width, which is
#' applied to every forecast row, whatever the horizon. Only `conf_method = "normal_by_horizon"`
#' gives each step ahead its own width.
#'
#' The intervals rest on two assumptions:
#'
#' - The calibration residuals behave like the future forecast errors: they come from data
#'   the model was not trained on, and the size of the errors does not change over time.
#' - The forecast horizon is no longer than the calibration window. Residuals from a
#'   12-period test set describe errors up to 12 steps ahead. Errors usually grow with the
#'   horizon, so intervals for later steps are likely too narrow. A message is shown when a
#'   forecast covers more dates than its calibration data.
#'
#' Even within the calibration window, one width for all steps is usually too wide for the
#' first steps and too narrow for the last ones. The errors of a single test set are also
#' one draw: the same model can do much worse from the next origin. Calibrate on resamples
#' (see [fc_calibrate()]) when the intervals matter.
#'
#' The confidence interval can be adjusted with the `conf_interval` parameter. The algorithm used
#' to produce confidence intervals can be changed with the `conf_method` parameter.
#'
#' _Conformal Default Method:_
#'
#' When `conf_method = "conformal_default"` (default), the interval is a normal approximation:
#' `qnorm()` with a standard deviation estimated from the out-of-sample errors (residuals).
#' Despite its name, this method is not conformal and has no distribution-free coverage guarantee.
#'
#' The interval is symmetric around the prediction. The standard deviation is computed from
#' the residuals together with their negatives, which gives the root mean squared error:
#' if the mean of the residuals is non-zero, the interval is widened instead of shifted.
#'
#' _Conformal Split Method:_
#'
#' When `conf_method = "conformal_split"`, this method uses the split conformal inference method
#' described by Lei _et al_ (2018). This is also implemented in the `probably` R package's
#' `int_conformal_split()` function. The interval half-width is the
#' `ceiling(conf_interval * (n + 1))`-th smallest absolute calibration residual. A 95% interval
#' needs at least 19 residuals; with fewer, the method uses the largest residual and warns.
#'
#' _Normal By Horizon Method:_
#'
#' When `conf_method = "normal_by_horizon"`, the interval is a normal approximation like the default,
#' but the root mean squared error is computed for each step ahead over the resamples.
#' Where it would fall from one step to the next, it is averaged with its neighbours, so the
#' intervals never get narrower with the horizon. Steps beyond the assessment window of the
#' resamples keep its last width.
#'
#' The steps of the forecast are counted from its first date (of each series with
#' `conf_by_id = TRUE`), so the forecast must start right after the data the models are fitted
#' on. The coverage is approximate. With few resamples it tends to be below `conf_interval`.
#'
#' All methods drop `NA` and infinite calibration residuals and warn when they do.
#'
#' _What happens to the confidence interval after refitting models?_
#'
#' Refitting does not change the intervals: they still come from the calibration residuals of
#' the models before the refit (see [fc_refit()]). Do not assume that they are
#' conservative. For a trending series, or a horizon longer than the calibration window, they
#' can be too narrow. To update them, calibrate the refit models on data the refit did not use.
#'
#' __Keep Data__
#'
#' Include the new data (and actual data) as extra columns with the results of the model forecasts.
#' This can be helpful when the new data includes information useful to the forecasts.
#' An example is when forecasting _Panel Data_ and the new data contains
#' ID features related to the time series group that the forecast belongs to.
#'
#' A workflow's recipe can remove rows (for example `step_naomit()`), add rows
#' (`step_ts_pad()`) or reorder them (`step_arrange()`). The rows of `new_data` are then
#' matched to the forecasts by their missing values or by date. Rows reordered by
#' `step_arrange()` or selected by `step_slice()` are matched by passing their row
#' numbers through the recipe in the outcome column, also when the recipe removes the date
#' column or when dates repeat in panel data. Rows whose dates the recipe changes (for
#' example `lubridate::floor_date()` in `step_mutate()`) are matched by their row numbers
#' in the same way. The row numbers also pass through a step that transforms the outcome
#' but keeps the order of its values, such as `step_log()`. `step_sample()` draws different
#' rows each time the recipe runs, so its rows can only be matched by a date predictor with
#' unique values.
#' When the rows cannot be matched, `keep_data = TRUE` stops with an error. A recipe that
#' removes the date column then stops the forecast as well, because the dates come from
#' the rows of `new_data`.
#'
#' __Arrange Index__
#'
#' By default, `fc_forecast()` keeps the original order of the data.
#' If desired, the user can sort the output by `.key`, `.model_id` and `.index`.
#'
#' @references
#' Lei, Jing, et al. "Distribution-free predictive inference for regression."
#' _Journal of the American Statistical Association_ 113.523 (2018): 1094-1111.
#'
#' @examples
#' library(dplyr)
#' library(timetk)
#' library(parsnip)
#' library(rsample)
#'
#' # Data
#' m750 <- m4_monthly %>% filter(id == "M750")
#'
#' # Split Data 80/20
#' splits <- initial_time_split(m750, prop = 0.9)
#'
#' # --- MODELS ---
#'
#' # Model 1: auto_arima ----
#' model_fit_arima <- arima_reg() %>%
#'     set_engine(engine = "auto_arima") %>%
#'     fit(value ~ date, data = training(splits))
#'
#'
#' # ---- MODEL TABLE ----
#'
#' models_tbl <- fc_table(
#'     model_fit_arima
#' )
#'
#' # ---- CALIBRATE ----
#'
#' calibration_tbl <- models_tbl %>%
#'     fc_calibrate(new_data = testing(splits))
#'
#' # ---- ACCURACY ----
#'
#' calibration_tbl %>%
#'     fc_accuracy()
#'
#' # ---- FUTURE FORECAST ----
#'
#' calibration_tbl %>%
#'     fc_forecast(
#'         new_data    = testing(splits),
#'         actual_data = m750
#'     )
#'
#' # ---- ALTERNATIVE: FORECAST WITHOUT CONFIDENCE INTERVALS ----
#' # Skips Calibration Step, No Confidence Intervals
#'
#' models_tbl %>%
#'     fc_forecast(
#'         new_data    = testing(splits),
#'         actual_data = m750
#'     )
#'
#' # ---- KEEP NEW DATA WITH FORECAST ----
#' # Keeps the new data. Useful if new data has information
#' #  like ID features that should be kept with the forecast data
#'
#' calibration_tbl %>%
#'     fc_forecast(
#'         new_data      = testing(splits),
#'         keep_data     = TRUE
#'     )
#'
#' @name fc_forecast
NULL

#' @export
#' @rdname fc_forecast
fc_forecast <- function(object, new_data = NULL, h = NULL, actual_data = NULL,
                               conf_interval = 0.95, conf_by_id = FALSE, conf_method = "conformal_default",
                               keep_data = FALSE, arrange_index = FALSE, ...) {

    # `h` builds its own new data, so new_data (and its regressors) would be ignored
    if (!is.null(new_data) && !is.null(h)) {
        rlang::abort(c(
            "Supply either `new_data` or `h`, not both.",
            i = "`h` extends the calibration data (or `actual_data`) and would ignore `new_data` and its regressors."
        ))
    }

    # Required arguments & messages
    if (is.null(new_data) && is.null(h)) {
        if (is_calibrated_on_resamples(object)) {
            rlang::abort(c(
                "Forecast requires `new_data` or `h`.",
                i = "The table was calibrated on resamples, whose rows overlap the data the models are fitted on, so they are not forecast again."
            ))
        } else if (all(c(".type", ".calibration_data") %in% names(object))) {
            message("Using '.calibration_data' to forecast.")
        } else if (!is.null(actual_data)) {
            message("Using 'actual_data' to forecast. This may not be desirable for sequence models such as ARIMA.")
        } else {
            rlang::abort("Forecast requires either: \n - 'new_data' \n - 'h'")
        }
    }

    # Horizon, h: Checks
    if (!is.null(h)) {

        # Check for .calibration data or actual data if using `h`
        # - h needs this to extend from
        using_actual <- FALSE
        if (!all(c(".type", ".calibration_data") %in% names(object))) {
            if (is.null(actual_data)) {
               rlang::abort("Forecasting with 'h' requires one of: \n - '.calibration_data' (see '?fc_calibrate()') \n - 'actual_data'")
            }
            using_actual <- TRUE
        }

        # Ensure no overlapping timestamps if using `h`
        # - `h` doesn't know how to handle overlapping time series
        abort_msg <- "fc_forecast(): Overlapping dates detected indicating time series groups. 'h' cannot be used to forecast. Try using 'new_data' that has been extended using `timetk::future_frame()`."
        if (using_actual) {
            validate_no_overlapping_dates(
                data          = actual_data,
                abort_message = abort_msg
            )
        } else {
            calib_data <- if (is_calibrated_on_resamples(object)) {
                latest_resample_window(object)
            } else {
                first_calibration_data(object)
            }

            validate_no_overlapping_dates(
                data          = calib_data,
                abort_message = abort_msg
            )

            # `h` starts after the calibration data, even when the observed or
            # refit data go further
            inform_h_inside_data(
                calibration_data = calib_data,
                actual_data      = actual_data,
                refit_range      = attr(object, "fc_refit")$index_range
            )
        }
    }

    check_conf_settings(conf_interval, conf_method)

    if (identical(conf_method, "normal_by_horizon") && !is.null(conf_interval) &&
        is_calibrated(object) && !is_calibrated_on_resamples(object)) {
        cli::cli_abort(c(
            "{.code conf_method = \"normal_by_horizon\"} needs a table calibrated on resamples.",
            i = "One test set has a single error per horizon. Use {.code fc_calibrate(new_data = timetk::time_series_cv(...))}."
        ))
    }

    UseMethod("fc_forecast")
}

# Stops when a nested function is asked for intervals by horizon: nested fits
# calibrate on one test set, which has no errors by horizon
check_nested_conf_method <- function(conf_method, call = rlang::caller_env()) {
    if (identical(conf_method, "normal_by_horizon")) {
        cli::cli_abort("{.code conf_method = \"normal_by_horizon\"} needs calibration on resamples, which nested forecasting does not do.", call = call)
    }
    invisible(NULL)
}

# Stops unless the interval settings can be used
check_conf_settings <- function(conf_interval, conf_method, call = rlang::caller_env()) {

    # arg_match() alone accepts a permutation of the choices, so require one string
    conf_methods <- c("conformal_default", "conformal_split", "normal_by_horizon")
    if (!rlang::is_string(conf_method)) {
        cli::cli_abort("{.arg conf_method} must be a single string: {.or {.val {conf_methods}}}.", call = call)
    }
    rlang::arg_match(conf_method, conf_methods, error_call = call)

    if (!is.null(conf_interval)) {
        valid_level <- is.numeric(conf_interval) && length(conf_interval) == 1 &&
            is.finite(conf_interval) && conf_interval > 0 && conf_interval < 1
        if (!valid_level) {
            msg <- "`conf_interval` must be a single proportion between 0 and 1, such as 0.95."
            # A percentage below 100 maps to a valid proportion
            if (is.numeric(conf_interval) && length(conf_interval) == 1 &&
                isTRUE(conf_interval > 1 && conf_interval < 100)) {
                msg <- c(msg, i = paste0("Did you mean `conf_interval = ", conf_interval / 100, "`?"))
            }
            rlang::abort(msg, call = call)
        }
    }

    invisible(NULL)
}

#' @export
fc_forecast.default <- function(object, new_data = NULL, h = NULL, actual_data = NULL,
                                       conf_interval = 0.95, conf_by_id = FALSE,  conf_method = "conformal_default",
                                       keep_data = FALSE, arrange_index = FALSE, ...) {
    cli::cli_abort(c("Received an object of class: {.obj_type_friendly {object}}.",
                     "Expected an object of class:",
                     "1. 'fc_tbl' - A Model Table made with 'fc_table()' and calibrated with 'fc_calibrate()'."))
}

#' @export
fc_forecast.fc_tbl <- function(object, new_data = NULL, h = NULL, actual_data = NULL,
                                            conf_interval = 0.95, conf_by_id = FALSE, conf_method = "conformal_default",
                                            keep_data = FALSE, arrange_index = FALSE, ...) {

    data <- object

    # Arguments in ... for timetk::future_frame() with `h`; a warning names
    # the others. The names are read without evaluating the arguments, so
    # only the arguments in use are evaluated.
    future_frame_args <- lapply(future_frame_dots(rlang::enquos(...), h = h), rlang::eval_tidy)

    # Forecasts, actual rows and calibration data are matched on .model_id
    dup_ids <- unique(data$.model_id[duplicated(data$.model_id)])
    if (length(dup_ids) > 0) {
        cli::cli_abort(c(
            "Each model needs its own {.var .model_id}, but these ids are repeated: {.val {dup_ids}}.",
            i = "Combine tables with {.fn combine_fc_tables}, or number the models again with {.code dplyr::mutate(.model_id = dplyr::row_number())}."
        ))
    }

    # The models usually share their calibration dates: extend each set of
    # dates with `h` once during this call (see future_frame_h())
    if (!is.null(h)) {
        cached_before <- future_frame_cache$entries
        future_frame_cache$entries <- list()
        on.exit(future_frame_cache$entries <- cached_before, add = TRUE)
    }

    # HANDLE CALIBRATION DATA
    if (!all(c(".type", ".calibration_data") %in% names(data))) {
        # cli::cli_abort("Expecting columns '.type' and '.calibration_data'. Try running 'fc_calibrate()' before using 'fc_forecast()'.")
        conf_interval = NULL
        data <- data %>%
            dplyr::mutate(
                .type = NA,
                .calibration_data = NA
            )
    } else {
        data_calibration <- data %>%
            dplyr::select(.model_id, .calibration_data)

        # `h` extends the latest resample
        if (is_calibrated_on_resamples(data)) {
            data$.calibration_data <- rep(list(latest_resample_window(data)), nrow(data))
        }
    }

    # Without intervals there is nothing to compute by id, so do not force
    # keep_data or report LOCAL CONFIDENCE
    if (is.null(conf_interval)) conf_by_id <- FALSE

    # Kept columns named like forecast columns get new names
    if (keep_data) warn_kept_data_names(new_data, actual_data)

    # CREATE FORECAST ----

    # Rows are taken with dplyr_row_slice(), which dplyr::slice() calls
    data <- dplyr::ungroup(data)

    # Compute first model with actual data
    ret_1 <- data %>%
        dplyr::dplyr_row_slice(seq_len(min(nrow(data), 1L))) %>%
        safe_fc_forecast_map(
            new_data      = new_data,
            h             = h,
            actual_data   = actual_data,
            keep_data     = if (conf_by_id) TRUE else keep_data,
            arrange_index = arrange_index,
            bind_actual   = TRUE, # Rowwise binds the actual data during the forecast
            future_frame_args = future_frame_args
        )

    forecast_errors <- attr(ret_1, "forecast_errors")

    ret_1 <- label_actual_rows(ret_1)

    # Row of the model whose recipe produced the actual rows
    actual_model_row <- 1

    # Compute subsequent models without actual data
    ret_2 <- tibble::tibble()

    if (nrow(data) > 1) {

        ret_2 <- data %>%
            dplyr::dplyr_row_slice(2:nrow(data)) %>%
            safe_fc_forecast_map(
                new_data      = new_data,
                h             = h,
                actual_data   = actual_data,
                keep_data     = if (conf_by_id) TRUE else keep_data,
                arrange_index = arrange_index,
                bind_actual   = FALSE, # Skips iterative rowwise binding of actual_data
                future_frame_args = future_frame_args
            )

        forecast_errors <- dplyr::bind_rows(forecast_errors, attr(ret_2, "forecast_errors"))
    }

    # Only the first model binds the actual data. When it fails, take the
    # actual rows from the first model that forecasts successfully.
    if (nrow(attr(ret_1, "forecast_errors")) > 0 && !is.null(actual_data) && nrow(data) > 1) {

        ok_rows <- which(!data$.model_id %in% forecast_errors$.model_id)

        for (k in ok_rows) {
            ret_k <- data %>%
                dplyr::ungroup() %>%
                dplyr::slice(.env$k) %>%
                safe_fc_forecast_map(
                    new_data      = new_data,
                    h             = h,
                    actual_data   = actual_data,
                    keep_data     = if (conf_by_id) TRUE else keep_data,
                    arrange_index = arrange_index,
                    bind_actual   = TRUE,
                    future_frame_args = future_frame_args
                )

            if (nrow(attr(ret_k, "forecast_errors")) == 0 && ".key" %in% names(ret_k)) {
                actual_rows <- label_actual_rows(ret_k) %>%
                    dplyr::filter(.key == "actual")
                ret_1 <- dplyr::bind_rows(actual_rows, ret_1)
                actual_model_row <- k
                break
            }
        }
    }

    # Report models that failed instead of dropping them silently
    if (nrow(forecast_errors) > 0) {
        error_lines <- paste0(
            "Model ", forecast_errors$.model_id, " (", forecast_errors$.model_desc, "): ",
            forecast_errors$.error_desc
        )
        error_lines <- stats::setNames(error_lines, rep("x", length(error_lines)))

        if (nrow(forecast_errors) == nrow(data)) {
            rlang::abort(c("All models failed to forecast.", error_lines))
        }

        rlang::warn(c("Some models failed to forecast and are not in the results:", error_lines), class = "fc_models_failed")
    }

    # If errors occur, .nested.col remains - needs removed
    if (".nested.col" %in% names(ret_1)) {
        ret_1 <- ret_1 %>%
            dplyr::select(-.nested.col)
    }

    if (".nested.col" %in% names(ret_2)) {
        ret_2 <- ret_2 %>%
            dplyr::select(-.nested.col)
    }

    ret <- dplyr::bind_rows(ret_1, ret_2)

    # Workflow actuals come from the processed outcome: warn when recipe
    # steps cleaned it. Without arrange_index the actual rows are in the order
    # the recipe returned them; with it, the outcome is processed again.
    if (!is.null(actual_data) && ".key" %in% names(ret) && any(ret$.key %in% "actual")) {
        warn_outcome_cleaning_steps(
            models    = data$.model[actual_model_row],
            model_ids = data$.model_id[actual_model_row],
            data      = actual_data,
            data_name = "actual_data",
            actual    = list(if (!arrange_index) ret$.value[ret$.key %in% "actual"]),
            result    = "The actual data rows of the forecast show the processed outcome."
        )
        warn_skipped_outcome_steps(
            models    = data$.model,
            model_ids = data$.model_id,
            data      = actual_data,
            result    = "The actual rows of the forecast are not on the scale of these predictions."
        )
    }

    # ADD CONF INTERVALS ----
    ci_id_col <- NULL
    if (!is.null(conf_interval)) {

        if (conf_by_id) {

            # Find the id column by name in the first calibrated model
            id_col <- find_calibration_id(data_calibration$.calibration_data)

            # The prediction rows need id values. Actual rows can carry the id
            # when the forecast rows do not (for example with `h`).
            id_missing_in_forecast <- FALSE
            if (!is.null(id_col)) {
                pred_ids <- if (id_col %in% names(ret)) ret[[id_col]][ret$.key %in% "prediction"] else NULL
                if (length(pred_ids) == 0 || all(is.na(pred_ids))) {
                    rlang::warn(paste0(
                        "The forecast rows have no '", id_col, "' values (for example when using `h`), ",
                        "so intervals cannot be computed by id. Global Confidence Interval is being returned."
                    ))
                    id_col <- NULL
                    id_missing_in_forecast <- TRUE
                }
            }

            # Apply CI by ID if possible
            if (!is.null(id_col)) {

                ci_id_col <- id_col

                ret <- ret %>%
                    safe_conf_interval_map_by_id(
                        data_calibration,
                        conf_interval = conf_interval,
                        conf_method   = conf_method,
                        id            = !! id_col
                    )

                # Keep the id column, plus the forecast data when `keep_data = TRUE`:
                # the columns of new_data and actual_data under the names that
                # rename_kept_data() and warn_kept_data_names() give them
                std_cols  <- c(".model_id", ".model_desc", ".key", ".index", ".value", ".conf_lo", ".conf_hi")
                data_cols <- if (!is.null(new_data)) {
                    kept_data_names(kept_data_taken(new_data, actual_data))
                } else {
                    setdiff(names(ret), std_cols)
                }
                keep_cols <- if (keep_data) unique(c(id_col, data_cols)) else id_col

                if (is_tbl_df_class(ret) && all(std_cols %in% names(ret)) && !anyDuplicated(names(ret))) {
                    ret <- ret[unique(c(std_cols, intersect(keep_cols, names(ret))))]
                } else {
                    ret <- ret %>%
                        dplyr::select(dplyr::all_of(std_cols), dplyr::any_of(keep_cols))
                }

            } else {

                if (!id_missing_in_forecast) {
                    rlang::warn("The 'id' column in calibration data was not detected. Global Confidence Interval is being returned.")
                }

                # Record what was computed, so print() shows GLOBAL CONFIDENCE
                conf_by_id <- FALSE

                ret <- ret %>%
                    safe_conf_interval_map(
                        data_calibration,
                        conf_interval = conf_interval,
                        conf_method   = conf_method
                    ) %>%
                    relocate_conf_cols()

                # Remove unnecessary columns if `keep_data = FALSE`
                if (!keep_data) ret <- select_model_id_to_conf_hi(ret)
            }



        } else {
            ret <- ret %>%
                safe_conf_interval_map(
                    data_calibration,
                    conf_interval = conf_interval,
                    conf_method   = conf_method
                ) %>%
                relocate_conf_cols()

            # Remove unnecessary columns if `keep_data = FALSE`
            if (!keep_data) ret <- select_model_id_to_conf_hi(ret)
        }

        # Errors are known up to the end of the calibration window: say so
        # when the forecast reaches further
        inform_horizon_beyond_calibration(ret, data_calibration, id_col = ci_id_col, conf_method = conf_method)

    }

    # REMOVE ANY EXTRA-ACTUAL DATA ----
    # - Happens when ensembling
    # - Also drops the NA row of a failed model

    if (all(c(".model_desc", ".key") %in% names(ret))) {
        keep <- ret$.model_desc == "ACTUAL" | ret$.key == "prediction"
        ret  <- dplyr::dplyr_row_slice(ret, !is.na(keep) & keep)
    } else {
        ret <- ret %>%
            dplyr::filter(.model_desc == "ACTUAL" | .key == "prediction")
    }


    # STRUCTURE ----
    class(ret) <- c("fc_forecast_tbl", class(ret))

    attr(ret, "conf_interval") <- conf_interval
    attr(ret, "conf_method")   <- conf_method
    attr(ret, "conf_by_id")    <- conf_by_id
    attr(ret, "error_tbl")     <- forecast_errors

    return(ret)
}

# Message when a model (or a series, with conf_by_id) is forecast for more
# dates than it has calibration rows. The interval width is the same at every
# horizon and comes from errors within the calibration window, so intervals
# further out are likely too narrow. Shown on every such forecast: a frequency
# limit would also count forecasts run inside suppressMessages(), as nested
# fits and refits do, and hide the message from the user's own forecasts.
inform_horizon_beyond_calibration <- function(forecast, data_calibration, id_col = NULL, conf_method = "conformal_default") {

    pred <- forecast[forecast$.key %in% "prediction", , drop = FALSE]
    if (nrow(pred) == 0) return(invisible(NULL))

    over <- list()
    for (i in seq_len(nrow(data_calibration))) {

        cal <- data_calibration$.calibration_data[[i]]
        if (!is.data.frame(cal) || nrow(cal) == 0) next

        # Resamples can overlap: count each horizon once
        if (is_resampled_calibration(cal)) {
            cal <- dplyr::distinct(cal[c(".horizon", if (!is.null(id_col)) intersect(id_col, names(cal)))])
        }

        model_id <- data_calibration$.model_id[i]
        pred_i   <- pred[pred$.model_id %in% model_id, , drop = FALSE]
        if (nrow(pred_i) == 0) next

        if (!is.null(id_col) && id_col %in% names(pred_i) && id_col %in% names(cal)) {
            # Per series: forecast rows against calibration rows of the same id
            n_pred <- table(as.character(pred_i[[id_col]]))
            n_cal  <- table(as.character(cal[[id_col]]))[names(n_pred)]
            n_cal[is.na(n_cal)] <- 0
            hit <- which(n_cal > 0 & n_pred > n_cal)
            for (j in hit) {
                over[[length(over) + 1]] <- list(
                    model = model_id, id = names(n_pred)[j],
                    n_pred = as.integer(n_pred[j]), n_cal = as.integer(n_cal[j])
                )
            }
        } else {
            # Global: distinct dates, so that panel data counts one series' horizon
            n_pred <- length(unique(pred_i$.index))
            n_cal  <- length(unique(cal[[1]]))
            if (n_pred > n_cal) {
                over[[length(over) + 1]] <- list(model = model_id, id = NULL, n_pred = n_pred, n_cal = n_cal)
            }
        }
    }

    if (length(over) == 0) return(invisible(NULL))

    first <- over[[1]]
    example <- paste0(
        "Model ", first$model,
        if (!is.null(first$id)) paste0(" (", id_col, " ", first$id, ")") else "",
        " is forecast for ", first$n_pred, " dates and was calibrated on ", first$n_cal, "."
    )
    if (length(over) > 1) {
        what <- if (!is.null(id_col)) "model and series pair(s)" else "model(s)"
        example <- paste0(example, " ", length(over) - 1, " more ", what, " as well.")
    }

    rlang::inform(
        c(
            "Some forecasts reach further than their calibration data.",
            "*" = example,
            i = paste0(
                "The interval width ",
                if (conf_method == "normal_by_horizon") "stays the same beyond the calibration window"
                else "is the same at every horizon and comes from errors within the calibration window",
                ", so intervals beyond it are likely too narrow."
            )
        )
    )

    invisible(NULL)
}

# Message when the forecast from `h` starts before the end of `actual_data` or
# of the refit data, so that it overlaps observed data
inform_h_inside_data <- function(calibration_data, actual_data, refit_range) {

    last_date <- function(x) {
        idx <- tryCatch(timetk::tk_index(x), error = function(e) NULL)
        if (length(idx) == 0 || all(is.na(idx))) NULL else max(idx, na.rm = TRUE)
    }

    calib_end <- if (is.data.frame(calibration_data)) last_date(calibration_data) else NULL
    if (is.null(calib_end)) return(invisible(NULL))

    ends <- list(
        "`actual_data`"  = if (is.data.frame(actual_data)) last_date(actual_data) else NULL,
        "The refit data" = if (length(refit_range) == 2) refit_range[2] else NULL
    )
    later <- purrr::map_lgl(ends, function(x) {
        !is.null(x) && identical(class(x), class(calib_end)) && isTRUE(x > calib_end)
    })

    if (any(later)) {
        lines <- purrr::map_chr(names(ends)[later], function(nm) paste0(nm, " ends on ", format(ends[[nm]]), "."))
        rlang::inform(c(
            paste0("`h` extends the calibration data, which ends on ", format(calib_end), "."),
            stats::setNames(lines, rep("*", length(lines))),
            i = paste0(
                "The forecast therefore overlaps observed data. To forecast after the end of the data, ",
                "use `new_data = timetk::future_frame(<data>, .length_out = h)`."
            )
        ))
    }

    invisible(NULL)
}

# Relabel actual rows bound by the first model
label_actual_rows <- function(x) {
    if (".key" %in% names(x) && "actual" %in% x$.key) {
        if (is_tbl_df_class(x) && all(c(".model_desc", ".model_id") %in% names(x))) {
            is_actual     <- x$.key == "actual"
            x$.model_desc <- ifelse(is_actual, "ACTUAL", x$.model_desc)
            x$.model_id   <- ifelse(is_actual, NA_integer_, x$.model_id)
        } else {
            x <- x %>%
                dplyr::mutate(.model_desc = ifelse(.key == "actual", "ACTUAL", .model_desc)) %>%
                dplyr::mutate(.model_id   = ifelse(.key == "actual", NA_integer_, .model_id))
        }
    }
    x
}

# dplyr::relocate(x, dplyr::starts_with(".conf_"), .after = .value) for a
# tibble with one `.value` column and unique names. starts_with() ignores case.
relocate_conf_cols <- function(x) {

    nms <- names(x)
    if (!is_tbl_df_class(x) || sum(nms == ".value") != 1 || anyDuplicated(nms)) {
        return(dplyr::relocate(x, dplyr::starts_with(".conf_"), .after = .value))
    }

    conf  <- which(startsWith(tolower(nms), ".conf_"))
    after <- which(nms == ".value")
    lhs   <- setdiff(seq_len(after), conf)
    rhs   <- setdiff(seq_len(length(nms))[-seq_len(after)], conf)

    x[c(lhs, conf, rhs)]
}

# dplyr::select(x, .model_id:.conf_hi) for a tibble with unique names
select_model_id_to_conf_hi <- function(x) {

    nms  <- names(x)
    from <- match(".model_id", nms)
    to   <- match(".conf_hi", nms)
    if (!is_tbl_df_class(x) || is.na(from) || is.na(to) || anyDuplicated(nms)) {
        return(dplyr::select(x, .model_id:.conf_hi))
    }

    x[seq(from, to)]
}

# Name of the id column in calibration data, or NULL. Calibration data holds the
# index, .actual, .prediction and .residuals, plus the id when calibrated with `id`.
# Failed calibrations are NA, so use the first element that is a data frame.
find_calibration_id <- function(calibration_list) {
    for (cal in calibration_list) {
        if (is.data.frame(cal)) {
            extra <- calibration_id_cols(cal)
            return(if (length(extra) == 1) extra else NULL)
        }
    }
    NULL
}

#' @export
print.fc_forecast_tbl <- function(x, ...) {

    # Collect inputs
    conf_interval <- attr(x, 'conf_interval')
    conf_method   <- attr(x, 'conf_method')
    conf_by_id    <- attr(x, 'conf_by_id')

    conf_by_id_desc <- if (conf_by_id) {
        "LOCAL CONFIDENCE"
    } else {
        "GLOBAL CONFIDENCE"
    }

    cat("# Forecast Results\n")
    cat("  ")
    cli::cli_text(cli::col_grey("Conf Method: {conf_method} | Conf Interval: {conf_interval} | Conf By ID: {conf_by_id} ({conf_by_id_desc})"))
    # cli::cli_rule()
    y <- x
    class(y) <- class(y)[!(class(y) %in% c("fc_forecast_tbl"))]
    print(y, ...)
    invisible(x)
}


# SAFE FORECAST MAPPERS ----

# `future_frame_args`: arguments for timetk::future_frame() when `h` is used
safe_fc_forecast_map <- function(data, new_data = NULL, h = NULL, actual_data = NULL, bind_actual = TRUE, keep_data = FALSE, arrange_index = FALSE, future_frame_args = list(), ...) {

    safe_fc_forecast <- purrr::safely(fc_model_forecast, otherwise = NA, quiet = TRUE)

    results <- purrr::map2(
        .x = data$.model,
        .y = data$.calibration_data,
        .f = function(obj, cal) {
            rlang::inject(safe_fc_forecast(
                obj, cal,
                new_data      = new_data,
                h             = h,
                actual_data   = actual_data,
                bind_actual   = bind_actual,
                keep_data     = keep_data,
                arrange_index = arrange_index,
                !!!future_frame_args
            ))
        }
    )

    failed    <- purrr::map_lgl(results, function(r) !is.null(r$error))
    forecasts <- purrr::map(results, "result")

    # Rows of each forecast after the model's columns, without the
    # unnecessary columns (see unnest_model_results()). The verbs keep the
    # expression of the former code, which dplyr shows in its errors. `.env$`
    # keeps a column of `data` named `results` from taking the local's place.
    ret <- unnest_model_results(data, forecasts, drop = c(".model", ".type", ".calibration_data"))
    if (is.null(ret)) {
        ret <- data %>%
            dplyr::mutate(.nested.col = purrr::map(.env$results, "result")) %>%
            dplyr::select(-.model, -.type, -.calibration_data) %>%
            tidyr::unnest(cols = .nested.col)
    }

    # Keep the errors so fc_forecast() can report them
    attr(ret, "forecast_errors") <- tibble::tibble(
        .model_id   = data$.model_id[failed],
        .model_desc = data$.model_desc[failed],
        .error_desc = purrr::map_chr(results[failed], function(r) {
            msg <- cli::ansi_strip(conditionMessage(r$error))
            gsub("\\s*\n\\s*", " ", msg)
        })
    )

    ret
}


# SAFE CONF INTERVAL MAPPERS ----

# Both mappers give each forecast row a calibration set (the calibration data
# of its model, or with conf_by_id the rows of its model and id), compute one
# interval scale per set, and then compute the bounds of all rows at once.

safe_conf_interval_map <- function(data, data_calibration, conf_interval, conf_method) {

    # Only models that forecast (failed models leave an NA placeholder row)
    pred_model_ids   <- if (".key" %in% names(data)) unique(data$.model_id[data$.key %in% "prediction"]) else unique(data$.model_id)
    used_calibration <- data_calibration[data_calibration$.model_id %in% pred_model_ids, ]
    warn_conf_interval_residuals(
        calibration_list = used_calibration$.calibration_data,
        labels           = paste("model", used_calibration$.model_id),
        conf_interval    = conf_interval,
        conf_method      = conf_method
    )

    # A forecast without rows: the former nest() and unnest() version returned
    # no .value column here, so fc_forecast() stops when it moves the
    # interval columns. Keep that until zero-row forecasts get their own fix.
    if (nrow(data) == 0) {
        return(data[".model_id"])
    }

    # Rows of each model together, models in order of first appearance
    model_group <- match(data$.model_id, unique(data$.model_id))
    if (is.unsorted(model_group)) {
        data <- data[order(model_group), ]
    }

    set <- match(data$.model_id, data_calibration$.model_id)

    if (conf_method == "normal_by_horizon") {

        cals <- purrr::map(data_calibration$.calibration_data, function(cal) {
            if (is_resampled_calibration(cal)) cal[is.finite(cal$.residuals), c(".residuals", ".horizon")]
        })
        warn_few_resamples(
            horizons = purrr::map(cals, ".horizon")[data_calibration$.model_id %in% pred_model_ids],
            labels   = paste("model", used_calibration$.model_id)
        )
        ci <- horizon_interval_cols(
            value         = forecast_values(data),
            index         = data$.index,
            residuals     = purrr::map(cals, ".residuals"),
            horizons      = purrr::map(cals, ".horizon"),
            set           = set,
            conf_interval = conf_interval
        )

    } else {

        # A failed calibration (NA) has no residuals to read
        residuals <- lapply(data_calibration$.calibration_data, function(calibration) {
            tryCatch(finite_residuals(calibration$.residuals), error = function(e) NULL)
        })

        ci <- conformal_interval_cols(
            value         = forecast_values(data),
            residuals     = residuals,
            set           = set,
            conf_interval = conf_interval,
            conf_method   = conf_method
        )
    }

    other_cols <- setdiff(names(data), ".model_id")
    bind_conf_cols(as.list(data)[c(".model_id", other_cols)], ci, nrow(data))
}

safe_conf_interval_map_by_id <- function(data, data_calibration, conf_interval, id, conf_method) {

    id_col     <- rlang::as_string(rlang::ensym(id))
    group_cols <- c(".model_id", id_col)

    # Name of the set number column, other than the id's
    set_col <- ".set"
    while (set_col %in% group_cols) set_col <- paste0(".", set_col)

    # Calibration rows of all models. A failed calibration (NA) unnests to one
    # row of NA values.
    calibration_tbl <- data_calibration %>%
        tidyr::unnest(.calibration_data)

    # Ids of types that cannot be joined, such as integer and character, are
    # matched as text
    if (!index_types_combine(calibration_tbl[[id_col]], data[[id_col]])) {
        calibration_tbl[[id_col]] <- as.character(calibration_tbl[[id_col]])
        data[[id_col]]            <- as.character(data[[id_col]])
    }

    # One calibration set per model and id, in order of first appearance
    sets <- calibration_tbl %>%
        dplyr::distinct(dplyr::across(dplyr::all_of(group_cols))) %>%
        dplyr::mutate(!!set_col := dplyr::row_number())
    set_of_row <- dplyr::left_join(calibration_tbl[group_cols], sets, by = group_cols)[[set_col]]

    residuals <- as.numeric(calibration_tbl$.residuals)
    finite    <- is.finite(residuals)
    set_residuals <- unname(split(
        residuals[finite],
        factor(set_of_row[finite], levels = sets[[set_col]])
    ))

    # Warn only for sets with prediction rows. A failed calibration unnests to
    # an NA id, which must not match a failed model's NA placeholder row.
    pred_groups <- data %>%
        dplyr::filter(.key %in% "prediction") %>%
        dplyr::distinct(dplyr::across(dplyr::all_of(group_cols)))
    used <- dplyr::semi_join(sets, pred_groups, by = group_cols, na_matches = "never")
    warn_conf_interval_counts(
        n_total       = tabulate(set_of_row, nbins = nrow(sets))[used[[set_col]]],
        n_finite      = lengths(set_residuals)[used[[set_col]]],
        labels        = paste0("model ", used$.model_id, " (", used[[id_col]], ")"),
        conf_interval = conf_interval,
        conf_method   = conf_method
    )

    # The join gives the keys the common type of both sides, as the former
    # join of the nested tables did (a factor id becomes character when the
    # calibration id is character)
    keys <- dplyr::left_join(data[group_cols], sets, by = group_cols)

    # An id without calibration rows has no residuals to compute intervals from
    calibrated <- unique(sets[[".model_id"]][!is.na(sets[[id_col]])])
    no_set     <- data$.key %in% "prediction" & is.na(keys[[set_col]]) &
        !is.na(keys[[id_col]]) & keys$.model_id %in% calibrated
    if (any(no_set)) {
        ids   <- unique(as.character(keys[[id_col]][no_set]))
        shown <- paste(utils::head(ids, 10), collapse = ", ")
        if (length(ids) > 10) shown <- paste0(shown, " and ", length(ids) - 10, " more")
        rlang::warn(paste0(
            "No calibration rows, so intervals are NA for '", id_col, "': ", shown, "."
        ), class = "fc_id_not_calibrated")
    }

    if (conf_method == "normal_by_horizon") {

        set_horizons <- unname(split(
            calibration_tbl$.horizon[finite],
            factor(set_of_row[finite], levels = sets[[set_col]])
        ))
        warn_few_resamples(
            horizons = set_horizons[used[[set_col]]],
            labels   = paste0("model ", used$.model_id, " (", used[[id_col]], ")")
        )
        ci <- horizon_interval_cols(
            value         = forecast_values(data),
            index         = data$.index,
            residuals     = set_residuals,
            horizons      = set_horizons,
            set           = keys[[set_col]],
            conf_interval = conf_interval
        )

    } else {

        ci <- conformal_interval_cols(
            value         = forecast_values(data),
            residuals     = set_residuals,
            set           = keys[[set_col]],
            conf_interval = conf_interval,
            conf_method   = conf_method
        )
    }

    other_cols <- setdiff(names(data), group_cols)
    bind_conf_cols(c(as.list(keys)[group_cols], as.list(data)[other_cols]), ci, nrow(data))
}

# The forecast columns `cols` followed by the interval columns `ci`. The former
# nest() and unnest() version stopped when the forecast already had an
# interval column (kept from new_data); give its error instead of returning
# two columns with the same name.
bind_conf_cols <- function(cols, ci, n) {
    if (any(names(ci) %in% names(cols))) {
        tibble::tibble(
            data = list(tibble::new_tibble(cols, nrow = n)),
            .ci  = list(tibble::new_tibble(ci, nrow = n))
        ) %>%
            tidyr::unnest(cols = c("data", ".ci"))
    }
    tibble::new_tibble(c(cols, ci), nrow = n)
}

# The .value column of a forecast. Without one (a kept new_data column took
# its name), NA, so that the interval columns are added and the column
# selection that follows stops as the former version did.
forecast_values <- function(data) {
    value <- data[[".value"]]
    if (is.null(value)) rep(NA_real_, nrow(data)) else value
}

# * CONF INTERVAL HELPERS ----

# Calibration residuals used for intervals: NA, NaN and Inf are dropped
finite_residuals <- function(x) {
    x <- as.numeric(x)
    x[is.finite(x)]
}

# Rank of the split conformal quantile. The small offset keeps floating point
# error (for example 0.9 * 10) from pushing the ceiling up by one.
conformal_split_rank <- function(conf_interval, n) {
    ceiling(conf_interval * (n + 1) - 1e-8)
}

# Warn about calibration residuals that change or blank the intervals.
# `labels` names each calibration set (model id, plus series id when by id).
warn_conf_interval_residuals <- function(calibration_list, labels, conf_interval, conf_method) {

    n_total  <- purrr::map_int(calibration_list, function(x) if (is.data.frame(x)) nrow(x) else 0L)
    n_finite <- purrr::map_int(calibration_list, function(x) {
        if (is.data.frame(x)) length(finite_residuals(x$.residuals)) else 0L
    })

    warn_conf_interval_counts(n_total, n_finite, labels, conf_interval, conf_method)
}

# The warnings of warn_conf_interval_residuals() from the number of residuals
# (`n_total`) and of finite residuals (`n_finite`) in each calibration set.
# A set that is not a data frame (a failed calibration) counts 0 and 0.
warn_conf_interval_counts <- function(n_total, n_finite, labels, conf_interval, conf_method) {

    dropped <- n_finite < n_total & n_finite >= 2
    if (any(dropped)) {
        rlang::warn(paste0(
            "Dropped ", sum(n_total[dropped] - n_finite[dropped]),
            " NA or infinite calibration residual(s) before computing intervals for: ",
            paste(labels[dropped], collapse = ", "), "."
        ))
    }

    no_residuals <- n_total > 0 & n_finite == 0
    if (any(no_residuals)) {
        rlang::warn(paste0(
            "No finite calibration residuals, so intervals are NA for: ",
            paste(labels[no_residuals], collapse = ", "), "."
        ))
    }

    one_residual <- n_finite == 1
    if (any(one_residual)) {
        rlang::warn(paste0(
            "Only 1 finite calibration residual, so the interval width comes from a single value for: ",
            paste(labels[one_residual], collapse = ", "), "."
        ))
    }

    # Smallest n with ceiling(level * (n + 1)) <= n. Only defined for 0 < level < 1;
    # other levels must not reach this formula.
    valid_level <- is.numeric(conf_interval) && length(conf_interval) == 1 &&
        isTRUE(conf_interval > 0 && conf_interval < 1)

    if (conf_method == "conformal_split" && valid_level) {
        small <- n_finite >= 2 & conformal_split_rank(conf_interval, n_finite) > n_finite
        if (any(small)) {
            n_min <- as.integer(ceiling(conf_interval / (1 - conf_interval) - 1e-8))
            rlang::warn(paste0(
                "conformal_split needs at least ", n_min, " calibration residuals for a ",
                conf_interval * 100, "% interval. These intervals use the largest residual ",
                "and cover less than ", conf_interval * 100, "%: ",
                paste(labels[small], collapse = ", "), "."
            ), class = "fc_conformal_few_residuals")
        }
    }

    invisible(NULL)
}

# Interval scale of one calibration set from its finite residuals. NULL when
# the set gives no interval: its residuals could not be read (`residuals` is
# NULL), or conformal_split has no residual.
# - conformal_default: the standard deviation of the residuals and their
#   negatives, for a normal interval around each prediction (NA without
#   residuals).
# - conformal_split: the split conformal quantile (Lei et al. 2018), the
#   ceiling(level * (n + 1))-th smallest absolute residual. With too few
#   residuals that rank exceeds n, and the largest residual is the best
#   available value. See
#   https://github.com/tidymodels/probably/blob/c46326651109fb2ebd1b3762b3cb086cfb96ac88/R/conformal_infer_split.R#L99
conformal_scale <- function(residuals, conf_interval, conf_method) {

    if (is.null(residuals)) return(NULL)

    if (conf_method == "conformal_default") {
        return(stats::sd(c(residuals, -residuals)))
    }

    n <- length(residuals)
    if (n == 0) return(NULL)

    residuals_sorted <- sort(abs(residuals), decreasing = FALSE)
    residuals_sorted[min(conformal_split_rank(conf_interval, n), n)]
}

# The .conf_lo and .conf_hi columns for the forecast values `value`.
# `residuals` holds the finite residuals of each calibration set (NULL when
# they could not be read) and `set` the calibration set of each value (NA for
# values without calibration data, such as actual rows).
#
# Values whose set gives no interval get NA. When no value gets an interval,
# the bounds are logical NA, as in the former group-by-group version.
conformal_interval_cols <- function(value, residuals, set, conf_interval, conf_method) {

    # Values without calibration data use an empty set
    residuals <- c(residuals, list(numeric(0)))
    set[is.na(set)] <- length(residuals)

    scales <- lapply(residuals, conformal_scale, conf_interval = conf_interval, conf_method = conf_method)
    has_ci <- !vapply(scales, is.null, logical(1))
    scale  <- rep(NA_real_, length(scales))
    scale[has_ci] <- unlist(scales[has_ci], use.names = FALSE)

    rows <- has_ci[set]
    if (!any(rows)) {
        return(list(.conf_lo = rep(NA, length(value)), .conf_hi = rep(NA, length(value))))
    }

    v  <- value[rows]
    s  <- scale[set[rows]]
    lo <- rep(NA_real_, length(value))
    hi <- lo
    if (conf_method == "conformal_default") {
        lo[rows] <- stats::qnorm((1 - conf_interval) / 2, mean = v, sd = s)
        hi[rows] <- stats::qnorm((1 + conf_interval) / 2, mean = v, sd = s)
    } else {
        lo[rows] <- v - s
        hi[rows] <- v + s
    }

    list(.conf_lo = lo, .conf_hi = hi)
}


# FUTURE FRAME FOR `h` ----

# The future frames made during one fc_forecast() call with `h`, NULL
# outside such a call
future_frame_cache <- new.env(parent = emptyenv())

# New data for `h`: `data` extended `h` periods after its date column, with
# timetk::future_frame() and its date column message suppressed. For an
# ungrouped data frame, future_frame() reads only the date column, so within
# fc_forecast() the result is reused for data with the same date
# column name and values. Other future_frame() arguments skip the reuse.
future_frame_h <- function(data, h, ...) {

    cache    <- future_frame_cache$entries
    reusable <- !is.null(cache) && ...length() == 0 && !inherits(data, "grouped_df")
    date_col <- if (reusable) timetk::tk_get_timeseries_variables(data)[1] else NA_character_

    if (is.na(date_col)) {
        return(suppressMessages(timetk::future_frame(data, .length_out = h, ...)))
    }

    key <- list(date_col, data[[date_col]], h)
    for (entry in cache) {
        if (identical(entry$key, key)) return(entry$value)
    }

    # A frame whose computation warned is not kept, so that each model gives
    # the warning, as without the reuse. The handler only sets the flag, so
    # the warning still reaches the caller.
    warned <- FALSE
    value <- withCallingHandlers(
        suppressMessages(timetk::future_frame(data, .length_out = h)),
        warning = function(w) warned <<- TRUE
    )
    if (!warned) {
        future_frame_cache$entries <- c(cache, list(list(key = key, value = value)))
    }
    value
}


# PREDICTION REUSE ----

# fc_nested_fit() calibrates each model on the test split and then
# forecasts the same rows with the same models. local_prediction_reuse() keeps
# the prediction rows that fc_model_forecast() computes for a model and new
# data until the calling function returns, so the forecast reuses those of the
# calibration. `entries` is NULL outside that scope.
prediction_reuse <- new.env(parent = emptyenv())

local_prediction_reuse <- function(frame = parent.frame()) {
    entries_before <- prediction_reuse$entries
    prediction_reuse$entries <- list()
    withr::defer(prediction_reuse$entries <- entries_before, envir = frame)
    invisible(NULL)
}

# The prediction rows that `value` computes (a forge, if any, and the
# prediction) for the model `object` and `new_data`. Within the scope, a model
# object that predicts the same new data object again gets the kept result,
# and `value` is not evaluated. Entries hold both objects, so their addresses
# cannot be reused by other objects. Errors are not kept. A result is kept
# only when computing it left the random number state unchanged: predicting
# again would draw other numbers, and skipping it would change the state for
# the code that follows.
reuse_predictions <- function(object, new_data, value) {

    if (is.null(prediction_reuse$entries)) return(value)

    key <- c(rlang::obj_address(object), rlang::obj_address(new_data))
    for (entry in prediction_reuse$entries) {
        if (identical(entry$key, key)) return(entry$value)
    }

    seed_before <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
    force(value)
    if (identical(get0(".Random.seed", envir = globalenv(), inherits = FALSE), seed_before)) {
        prediction_reuse$entries <- c(prediction_reuse$entries, list(list(
            key      = key,
            object   = object,
            new_data = new_data,
            value    = value
        )))
    }

    value
}


# FORECAST UTILITIES ----

#' fcflow Forecast Helpers
#'
#' Used for low-level forecasting of fcflow, parnsip and workflow models.
#' These functions are not intended for user use.
#'
#' @inheritParams fc_forecast
#' @param calibration_data Data that has been calibrated from a testing set
#' @param bind_actual Logical. Whether or not to skip rowwise binding of `actual_data``
#'
#' @return A tibble with forecast features
#'
#' @keywords internal
#'
#' @export
fc_model_forecast <- function(object, calibration_data, new_data = NULL, h = NULL, actual_data = NULL, bind_actual = TRUE, keep_data = FALSE, arrange_index = FALSE, ...) {
    UseMethod("fc_model_forecast", object)
}

#' @export
fc_model_forecast.model_fit <- function(object, calibration_data, new_data = NULL, h = NULL, actual_data = NULL, bind_actual = TRUE, keep_data = FALSE, arrange_index = FALSE, ...) {

    calib_provided <- FALSE
    h_provided     <- FALSE

    # MODEL OBJECT

    # If no 'new_data', forecast 'calibration_data'
    if (is.null(new_data) && is.null(h)) {
        if (is.data.frame(calibration_data)) {
            new_data <- calibration_data
            calib_provided <- TRUE
        } else if (is.data.frame(actual_data)) {
            new_data <- actual_data
        } else {
            rlang::abort("Forecast requires 'new_data', 'calibration_data', or 'actual_data'.")
        }
    }

    # Convert 'h' to 'new_data'
    if (!is.null(h)) {
        if (is.data.frame(calibration_data)) {
            tryCatch({
                new_data <- future_frame_h(calibration_data, h, ...)
            }, error = function(e) {
                rlang::abort("Attempt to extend '.calibration_data' into the future using 'h' has failed.", parent = e)
            })
        } else if (is.data.frame(actual_data)) {
            tryCatch({
                new_data <- future_frame_h(actual_data, h, ...)
            }, error = function(e) {
                rlang::abort("Attempt to extend 'actual_data' into the future using 'h' has failed.", parent = e)
            })
        } else {
            rlang::abort("Forecast requires 'new_data', '.calibration_data', or 'actual_data'.")
        }

        h_provided <- TRUE
    }

    # Rows are handled by position. Groups only matter for the future frame
    # above, and would split the rows in dplyr::mutate().
    if (dplyr::is_grouped_df(new_data))    new_data    <- dplyr::ungroup(new_data)
    if (dplyr::is_grouped_df(actual_data)) actual_data <- dplyr::ungroup(actual_data)

    # For combining new data
    actual_data_unprocessed <- actual_data
    new_data_unprocessed    <- new_data

    # Setup data for predictions
    nms_time_stamp_predictors <- timetk::tk_get_timeseries_variables(new_data)[1]
    if (!is.na(nms_time_stamp_predictors) && is_tbl_df_class(new_data)) {
        time_stamp_predictors_tbl <- tibble::new_tibble(
            list(.index = new_data[[nms_time_stamp_predictors]]),
            nrow = nrow(new_data)
        )
    } else {
        time_stamp_predictors_tbl <- new_data %>%
            dplyr::select(!! rlang::sym(nms_time_stamp_predictors)) %>%
            dplyr::rename(.index = !! rlang::sym(nms_time_stamp_predictors))
    }

    # Single-series bridges ignore the dates of new_data
    warn_positional_bridge_dates(object, time_stamp_predictors_tbl$.index)

    # PREDICTIONS ----

    # Comment this out ----
    # obj <<- object
    # print({
    #     list(
    #         object   = object,
    #         class    = class(object),
    #         new_data = new_data
    #     )
    # })

    # Prediction rows: .key, .pred and .index. In fc_nested_fit(), the
    # test forecast reuses those of the calibration (see reuse_predictions()).
    data_formatted <- reuse_predictions(object, new_data, tryCatch({

        if (detect_net(object) && inherits(object, "recursive")) {
            predictions_tbl <- object %>% predict.recursive(new_data = new_data)
        } else if (detect_net(object) && inherits(object, "recursive_panel")) {
            predictions_tbl <- object %>% predict.recursive_panel(new_data = new_data)
        } else {
            predictions_tbl <- predict_known_ids(object, new_data)
        }

        prediction_rows(predictions_tbl, time_stamp_predictors_tbl)

    }, error = function(e) {
        if (any(c(h_provided, calib_provided))) {
            # Most likely issue: need to provide external regressors
            rlang::abort(c(
                "Problem occurred during prediction.",
                i = "Most likely cause is missing external regressors. Try using 'new_data' and supply a dataset containing all required columns."
            ), parent = e)
        } else {
            rlang::abort("Problem occurred during prediction.", parent = e)
        }
    }))

    # COMBINE ACTUAL DATA

    if (!is.null(actual_data) && bind_actual) {

        # setup
        nms_final     <- names(data_formatted)

        # print(nms_final)

        if (length(object$preproc$y_var) > 0) {
            fit_interface <-  "formula"
        } else {
            fit_interface <- "xy"
        }

        vctrs_bind <- FALSE

        if (fit_interface == "formula") {
            nm_target <- outcome_column(object, actual_data)

            # Get the index and target variable symbol
            idx        <- actual_data %>% timetk::tk_index()
            target_sym <- rlang::sym(nm_target)

            # Set ID & Index
            actual_data <- add_actual_key_index(actual_data, idx)

            # Common for Data.Frame Style - Apply transformation to target variable if needed
            # If preproc, rename first variable the target name
            pp_names <- names(object$preproc)
            if (any(pp_names == "terms") | any(pp_names == "x_var")) {
                outcome_formula <- find_formula(object$preproc)
                if (!is.null(rlang::f_lhs(outcome_formula))) {
                    if (!is_unchanged_outcome(rlang::f_lhs(outcome_formula), target_sym, actual_data)) {
                        actual_data[[nm_target]] <- transform_outcome(
                            outcome_formula, actual_data, nm_target, training_outcome(object)
                        )
                    }
                } else {
                    warning(call. = FALSE, paste0("Cannot determine if transformation is required on 'actual_data'"))
                }
            }

            # Problem with Formula Style (e.g. stats::lm() ):
            # - Need to search model for formula LHS to know transformation
            # - Use find_formula_lhs() to search first level for formula
            if (object$spec$method$fit$interface == "formula") {

                outcome_formula <- find_formula(object$fit)
                if (!is.null(rlang::f_lhs(outcome_formula))) {
                    if (!is_unchanged_outcome(rlang::f_lhs(outcome_formula), target_sym, actual_data)) {
                        actual_data[[nm_target]] <- transform_outcome(
                            outcome_formula, actual_data, nm_target, training_outcome(object)
                        )
                    }
                } else {
                    warning(call. = FALSE, paste0("Cannot determine if transformation is required on 'actual_data'"))
                }
            }

            # Columns of actual_data named like the prediction columns would
            # replace the actual values (.pred) or clash with the predictions
            # (.pred_res): only the outcome, .key and .index are used
            actual_data <- actual_data[setdiff(names(actual_data), setdiff(c(".pred", ".pred_res"), nm_target))]

            # The usual shapes are bound with vctrs (see bind_actual_values())
            vctrs_bind <- is_simple_prediction_rows(data_formatted) &&
                is_plain_tibble(actual_data) &&
                nm_target %in% names(actual_data) &&
                !nm_target %in% c(".key", ".pred", ".pred_res", ".index") &&
                !any(c(".pred", ".pred_res") %in% names(actual_data)) &&
                index_types_combine(actual_data$.index, data_formatted$.index)

            if (vctrs_bind) {

                data_formatted <- bind_actual_values(data_formatted, actual_data[[nm_target]], actual_data$.index)

            } else {

                # Issure #228 - fix `.pred_res`
                data_formatted <- actual_data %>%
                    dplyr::bind_rows(data_formatted)

                if (".pred_res" %in% colnames(data_formatted)) {
                    data_formatted <- data_formatted %>%
                        dplyr::rename(.pred = .pred_res)
                }

                if (".pred_res" %in% nms_final) {
                    nms_final <- stringr::str_replace(nms_final, ".pred_res", ".pred")
                }

                data_formatted <- data_formatted %>%
                    dplyr::mutate(.pred = ifelse(is.na(.pred), !! target_sym, .pred)) %>%
                    dplyr::select(!!! rlang::syms(nms_final))
            }

        } else {
            # XY Interface

            rlang::abort("XY Interface not yet implemented for 'fc_forecast()'. Try using the Formula Interface with `fit()` or a `workflow()`.")

            # actual_data <- prepare_data(object, actual_data) %>%
            #     tibble::as_tibble() %>%
            #     dplyr::mutate(.key = "actual") %>%
            #     dplyr::rename(.index = !! rlang::sym(nms_time_stamp_predictors))

        }

        # The vctrs bind gives the final columns
        if (!vctrs_bind) {

            # Issue #228 - fix .pred_res
            if (".pred_res" %in% colnames(data_formatted)) {
                data_formatted <- data_formatted %>%
                    dplyr::rename(.pred = .pred_res)
            }

            if (".pred_res" %in% nms_final) {
                nms_final <- stringr::str_replace(nms_final, ".pred_res", ".pred")
            }

            data_formatted <- data_formatted %>%
                dplyr::select(!!! rlang::syms(nms_final))
        }

    }

    # FINALIZE
    ret <- finalize_forecast_rows(data_formatted)

    # Keep Data
    act_tbl  <- NULL
    pred_tbl <- NULL
    if (keep_data) {

        # Renamed columns get the same names in the actual and prediction rows
        kept_taken <- kept_data_taken(new_data_unprocessed, actual_data_unprocessed)

        if (!is.null(actual_data) && bind_actual) {
            act_tbl <- ret %>%
                dplyr::dplyr_row_slice(which(ret$.key == "actual")) %>%
                dplyr::bind_cols(rename_kept_data(actual_data_unprocessed, taken = kept_taken))
        }

        pred_tbl <- ret %>%
            dplyr::dplyr_row_slice(which(ret$.key == "prediction")) %>%
            dplyr::bind_cols(rename_kept_data(new_data_unprocessed, taken = kept_taken))

        ret <- dplyr::bind_rows(act_tbl, pred_tbl)

    }

    if (arrange_index) {
        ret <- ret %>%
            dplyr::arrange(.key, .index)
    }

    return(ret)

}

#' @export
fc_model_forecast.workflow <- function(object, calibration_data, new_data = NULL, h = NULL, actual_data = NULL, bind_actual = TRUE, keep_data = FALSE, arrange_index = FALSE, ...) {

    calib_provided <- FALSE
    h_provided     <- FALSE

    # Checks
    if (!object$trained) {
        rlang::abort("Workflow must be trained using the 'fit()' function.")
    }

    # workflows >= 1.2.0 stores a tailor postprocessor in post$actions (older
    # versions have no postprocessors). The forecast predicts with the parsnip
    # fit, so the postprocessor would be skipped.
    if ("tailor" %in% names(object$post$actions)) {
        rlang::abort(c(
            "Workflows with a tailor postprocessor are not supported.",
            i = "The forecast would skip the postprocessor. Remove it with `workflows::remove_tailor()`."
        ))
    }

    # WORKFLOW MOLD

    # Contains $predictors, $outcomes, $blueprint
    mld <- get_workflow_mold(object)

    # NEW DATA

    # If no 'new_data', forecast 'calibration_data' or 'actual_data'
    if (is.null(new_data) && is.null(h)) {
        if (is.data.frame(calibration_data)) {
            new_data <- calibration_data
            calib_provided <- TRUE
        } else if (is.data.frame(actual_data)) {
            new_data <- actual_data
        } else {
            rlang::abort("Forecast requires 'new_data', 'calibration_data', or 'actual_data'.")
        }
    }

    # Convert 'h' to 'new_data'
    if (!is.null(h)) {
        if (is.data.frame(calibration_data)) {
            tryCatch({
                new_data <- future_frame_h(calibration_data, h, ...)
            }, error = function(e) {
                rlang::abort("Attempt to extend '.calibration_data' into the future using 'h' has failed.", parent = e)
            })
        } else if (is.data.frame(actual_data)) {
            tryCatch({
                new_data <- future_frame_h(actual_data, h, ...)
            }, error = function(e) {
                rlang::abort("Attempt to extend 'actual_data' into the future using 'h' has failed.", parent = e)
            })
        } else {
            rlang::abort("Forecast requires 'new_data', '.calibration_data', or 'actual_data'.")
        }

        h_provided <- TRUE
    }

    # For combining new data
    actual_data_unprocessed <- actual_data
    new_data_unprocessed    <- new_data

    # Calibration passes the same data as new_data and actual_data. Then the
    # forge of new_data (with its own outcome, no placeholder) also serves
    # the actual rows.
    y_var <- names(mld$outcomes)
    actual_is_new_data <- !is.null(actual_data) && bind_actual &&
        all(y_var %in% names(new_data)) && identical(actual_data, new_data)

    # Forge new_data and predict. In fc_nested_fit(), the test forecast
    # reuses the result of the calibration (see reuse_predictions()).
    predicted <- reuse_predictions(
        object, new_data,
        workflow_prediction_rows(object, mld, new_data, h_provided, calib_provided)
    )
    new_data_forged <- predicted$new_data_forged
    row_map         <- predicted$row_map
    data_formatted  <- predicted$data_formatted

    # A recipe that draws random numbers (step_shuffle(), or step_sample()
    # with skip = FALSE) gives other rows on each forge, so its forge is not
    # reused for the actual rows. A forge that warned or sent a message is
    # not reused either, so the second forge raises its conditions again.
    if (predicted$forge_used_rng || predicted$forge_signalled) {
        actual_is_new_data <- FALSE
    }


    # COMBINE ACTUAL DATA

    # Row of actual_data behind each actual row
    actual_map <- NULL

    if (!is.null(actual_data) && bind_actual) {

        nms_final <- names(data_formatted)

        # mld <- object %>% workflows::extract_mold()

        actual_data_forged <- if (actual_is_new_data) {
            new_data_forged
        } else {
            hardhat::forge(new_data = actual_data, blueprint = mld$blueprint, outcomes = TRUE)
        }

        actual_data_forged <- check_forged_outcome(actual_data_forged, actual_data, mld)

        # The usual shapes are bound with vctrs (see bind_actual_values()).
        # The dates are then needed first; binding these shapes with the
        # verbs could not fail.
        idx_actual <- NULL
        vctrs_bind <- is_simple_actual_forge(actual_data_forged, new_data_forged, data_formatted)
        if (vctrs_bind) {
            idx_actual <- timetk::tk_index(actual_data)
            vctrs_bind <- index_types_combine(idx_actual, data_formatted$.index)
        }

        if (!vctrs_bind) {
            actual_data_prepped <- actual_data_forged$outcomes %>%
                dplyr::bind_cols(drop_reserved_predictors(actual_data_forged$predictors)) %>%
                dplyr::mutate(.key = "actual")
        }

        # ---- BUG: if NROWs before/after don't match ----
        # - This situation is likely due to missing values in predictors
        # - Predictors are irrelevant to Actual Data, so the solution implemented fills
        #   missing predictors with a downup strategy. Filling reduces the likelihood that
        #   rows will be dropped.

        nrow_before <- nrow(actual_data)
        nrow_after  <- nrow(actual_data_forged$outcomes)
        if (is.null(idx_actual)) idx_actual <- timetk::tk_index(actual_data)

        if (nrow_after == nrow_before) {

            # Rows can come back reordered (step_arrange). For the same data,
            # the map is the one found for new_data.
            actual_map <- if (actual_is_new_data) {
                row_map
            } else {
                forged_row_map(
                    actual_data, actual_data_forged$predictors,
                    timetk::tk_get_timeseries_variables(actual_data_forged$predictors)[1],
                    mld$blueprint
                )
            }
            if (is.null(actual_map)) actual_map <- seq_len(nrow_before)

            if (vctrs_bind) {
                data_formatted <- bind_actual_values(
                    data_formatted,
                    actual_value = actual_data_forged$outcomes[[1]],
                    actual_index = idx_actual[actual_map]
                )
                actual_data_prepped <- NULL
            } else {
                actual_data_prepped <- actual_data_prepped %>%
                    dplyr::mutate(.index = .env$idx_actual[.env$actual_map])
            }
            actual_data_unprocessed <- actual_data_unprocessed[actual_map, , drop = FALSE]

        } else if (nrow_after < nrow_before) {
            # message(stringr::str_glue("Transformations are resulting in a reduced number of rows in actual data.
            #                           Attempting to reconcile:
            #                           - Filling missing predictors in actual data to prevent NA values from causing rows to be dropped."))

            # Try to reconcile by filling in missing data
            # - Most likely cause is NA's being dropped by step_naomit()

            actual_data_fill_missing <- actual_data %>%
                tidyr::fill(dplyr::everything(), -names(actual_data_forged$outcomes), .direction = c("downup"))

            actual_data_reconcile_forged <- hardhat::forge(
                new_data = actual_data_fill_missing,
                blueprint = mld$blueprint,
                outcomes = TRUE
            )

            actual_data_reconcile_prepped <- actual_data_reconcile_forged$outcomes %>%
                dplyr::bind_cols(drop_reserved_predictors(actual_data_reconcile_forged$predictors)) %>%
                dplyr::mutate(.key = "actual")

            if (nrow(actual_data_reconcile_prepped) == nrow(actual_data) ) {
                # message("Reconciliation successful.")

                # Rows can come back reordered as well (step_arrange)
                actual_map <- forged_row_map(
                    actual_data_fill_missing, actual_data_reconcile_forged$predictors,
                    timetk::tk_get_timeseries_variables(actual_data_reconcile_forged$predictors)[1],
                    mld$blueprint
                )
            }

            if (!is.null(actual_map)) {

                actual_data_prepped <- actual_data_reconcile_prepped %>%
                    dplyr::mutate(.index = .env$idx_actual[.env$actual_map])
                actual_data_unprocessed <- actual_data_unprocessed[actual_map, , drop = FALSE]

            } else {
                rlang::warn("Could not reconcile actual data. To reconcile, please remove actual data from fc_forecast() and add manually using bind_rows().")
                actual_data_prepped <- NULL
            }

        } else {
            rlang::warn("Transformations are causing your actual data to increase in size. To reconcile, please remove actual data from fc_forecast() and add manually using bind_rows().")
            actual_data_prepped <- NULL
        }

        # Combine Actual Data with Data Formatted
        if (!is.null(actual_data_prepped)) {
            target_sym <- rlang::sym(names(actual_data_prepped)[1])

            # Issue #228 - fix .pred_res
            data_formatted <- actual_data_prepped %>%
                dplyr::bind_rows(data_formatted)


            if (".pred_res" %in% colnames(data_formatted)) {
                data_formatted <- data_formatted %>%
                    dplyr::rename(.pred = .pred_res)
            }

            if (".pred_res" %in% nms_final) {
                nms_final <- stringr::str_replace(nms_final, ".pred_res", ".pred")
            }

            data_formatted <- data_formatted %>%
                dplyr::mutate(.pred = ifelse(is.na(.pred), !! target_sym, .pred)) %>%
                dplyr::select(!!! rlang::syms(nms_final))
        }

    }

    # FINALIZE

    # Issue #228 - fix .pred_res
    if (".pred_res" %in% colnames(data_formatted)) {
        data_formatted <- data_formatted %>%
            dplyr::rename(.pred = .pred_res)
    }

    ret <- finalize_forecast_rows(data_formatted)

    # Keep Data
    act_tbl  <- NULL
    pred_tbl <- NULL
    if (keep_data) {

        # Renamed columns get the same names in the actual and prediction rows
        kept_taken <- kept_data_taken(new_data_unprocessed, actual_data_unprocessed)

        if (is.null(row_map)) {
            rlang::abort(c(
                "`keep_data = TRUE` could not match the forecast rows to the rows of `new_data`.",
                i = "The recipe removed, added or reordered rows of `new_data`, and they could not be matched by their missing values, by date or by row number.",
                i = "Use `keep_data = FALSE`, or remove rows with missing values from `new_data`."
            ), class = "fc_keep_data_unmatched")
        }

        if (!is.null(actual_data) && bind_actual) {
            act_rows <- ret %>%
                dplyr::dplyr_row_slice(which(ret$.key == "actual"))
            # Actual rows are left out when they could not be reconciled
            if (nrow(act_rows) == nrow(actual_data_unprocessed)) {
                act_tbl <- act_rows %>%
                    dplyr::bind_cols(rename_kept_data(actual_data_unprocessed, taken = kept_taken))
            }
        }

        pred_tbl <- ret %>%
            dplyr::dplyr_row_slice(which(ret$.key == "prediction")) %>%
            dplyr::bind_cols(rename_kept_data(new_data_unprocessed[row_map, , drop = FALSE], taken = kept_taken))

        ret <- dplyr::bind_rows(act_tbl, pred_tbl)

    }

    if (arrange_index) {
        ret <- ret %>%
            dplyr::arrange(.key, .index)
    } else if (!is.null(actual_map) && !is.null(row_map) && length(actual_map) != length(row_map)) {
        # The recipe dropped rows of new_data. fc_calibrate() pairs the actual
        # and prediction rows with these maps.
        attr(ret, "fc_row_maps") <- list(actual = actual_map, prediction = row_map)
    }

    return(ret)

}



# WORKFLOW PREDICTIONS ----

# Forge `new_data` with the workflow's blueprint and predict. Returns the
# forged data, the row of new_data behind each forged row (NULL if unknown),
# the prediction rows, and whether the forge drew random numbers or raised
# warnings or messages. Errors name the fc_model_forecast() call (`call`).
workflow_prediction_rows <- function(object, mld, new_data, h_provided, calib_provided,
                                     call = rlang::caller_env()) {

    new_data_unprocessed <- new_data

    # Issue - Forge processes all recipe steps at once, so need to have outcomes
    # Reference: https://tidymodels.github.io/hardhat/articles/forge.html

    # Prep for Forge (Assign dummy y_var if needed)
    y_var <- names(mld$outcomes)
    outcome_placeholder <- !any(y_var %in% names(new_data))

    if (outcome_placeholder) {
        new_data[,y_var] <- 1000
    }

    # Apply forge just to get predictors. The handlers only note whether the
    # forge warned or sent a message; the condition goes on to the caller.
    seed_before <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
    forge_signalled <- FALSE
    new_data_forged <- withCallingHandlers(
        tryCatch({
            hardhat::forge(new_data, mld$blueprint, outcomes = TRUE)
        }, error = function(e) {
            if (any(c(h_provided, calib_provided))) {
                # Most likely issue: need to provide external regressors
                rlang::abort(c(
                    "Problem occurred in getting predictors from new data.",
                    i = "Most likely cause is missing external regressors. Try using 'new_data' and supply a dataset containing all required columns."
                ), parent = e, call = call)
            } else {
                rlang::abort("Problem occurred getting predictors from new data.", parent = e, call = call)
            }
        }),
        warning = function(w) forge_signalled <<- TRUE,
        message = function(m) forge_signalled <<- TRUE
    )

    forge_used_rng <- !identical(get0(".Random.seed", envir = globalenv(), inherits = FALSE), seed_before)

    # Predictors computed from the placeholder outcome are not valid
    if (outcome_placeholder) {
        abort_if_predictors_use_outcome(new_data, mld$blueprint, new_data_forged$predictors, y_var)
    }

    # TIMESTAMP + PREDICTORS

    nms_time_stamp_predictors <- timetk::tk_get_timeseries_variables(new_data_forged$predictors)[1]

    # Row of new_data behind each forged row (NULL if unknown). Recipes can
    # drop rows (step_naomit) or reorder them (step_arrange).
    row_map <- forged_row_map(new_data, new_data_forged$predictors, nms_time_stamp_predictors, mld$blueprint)

    predictors_tbl_df <- is_tbl_df_class(new_data_forged$predictors)

    if (!is.na(nms_time_stamp_predictors)) {
        if (predictors_tbl_df) {
            time_stamp_predictors_tbl <- tibble::new_tibble(
                list(.index = new_data_forged$predictors[[nms_time_stamp_predictors]]),
                nrow = nrow(new_data_forged$predictors)
            )
        } else {
            time_stamp_predictors_tbl <- new_data_forged$predictors %>%
                dplyr::select(!! rlang::sym(nms_time_stamp_predictors)) %>%
                dplyr::rename(.index = !! rlang::sym(nms_time_stamp_predictors))
        }
    } else {
        # Most ML algorithms won't have time stamp
        idx <- new_data %>% timetk::tk_index()

        if (is.null(row_map)) {
            cli::cli_abort("Problem occurred combining processed data with timestamps. Most likely cause is rows being added, removed or reordered during preprocessing. Try imputing missing values to retain the full number of rows.", call = call)
        }

        # The predictors go next to the predictions, without those named
        # like the prediction columns
        if (predictors_tbl_df) {
            time_stamp_predictors_tbl <- drop_reserved_predictors(new_data_forged$predictors)
            time_stamp_predictors_tbl$.index <- idx[row_map]
        } else {
            time_stamp_predictors_tbl <- drop_reserved_predictors(new_data_forged$predictors) %>%
                dplyr::mutate(.index = .env$idx[.env$row_map])
        }
    }

    # FORGE NEW DATA -----

    # Fix - When ID is dummied
    id <- object$fit$fit$spec$id
    df_id <- NULL
    if (!is.null(id)) {
        df_id = new_data %>% dplyr::select(dplyr::all_of(id))
        if (!is.null(row_map)) df_id <- df_id[row_map, , drop = FALSE]
    }

    # The ids of a grouped model before the recipe, when the forged rows can
    # be matched to new_data (see predict_known_ids())
    grouped_id <- grouped_model_id(object$fit$fit)
    raw_ids    <- NULL
    if (!is.null(grouped_id) && !is.null(row_map) && grouped_id %in% names(new_data)) {
        raw_ids <- new_data[[grouped_id]][row_map]
    }

    # Issue - hardhat::forge defaults to outcomes = FALSE, which creates an error at predict.workflow()
    # Reuse the forge above (same data, blueprint and outcomes = TRUE)
    forged      <- new_data_forged
    forge_input <- new_data
    new_data    <- forged$predictors
    fit       <- object$fit$fit

    # PREDICTIONS ----

    # Comment this out ----
    # obj <<- object
    # print({
    #     list(
    #         object   = object,
    #         class    = class(object),
    #         new_data = new_data,
    #         id       = id,
    #         df_id    = df_id
    #     )
    # })

    # Fix - When ID is dummied
    df <- new_data
    if (!is.null(id)) {
        if (!id %in% names(new_data)) {
            df <- new_data %>%
                dplyr::bind_cols(df_id)
            fit$spec$remove_id <- TRUE
        }
    }

    # Recursive models compute lags from the raw rows and forge each chunk
    raw <- NULL
    if (inherits(fit, recursive_classes)) {
        raw <- recursive_raw_data(
            forge_input, forged$predictors, mld$blueprint,
            y_var = fit$spec$y_var, outcomes = TRUE, row_map = row_map
        )
    }

    # Single-series bridges ignore the dates of new_data
    warn_positional_bridge_dates(fit, time_stamp_predictors_tbl$.index)

    # PREDICT
    # Recursive models check the date order on the raw new_data, because the
    # forged predictors often do not include the date column
    if (inherits(fit, "recursive")) {
        check_recursive_continuity(fit$spec$train_tail, new_data_unprocessed)
        data_formatted <- fit %>% predict.recursive(new_data = df, .check_order = FALSE, .raw = raw)
    } else if (inherits(fit, "recursive_panel")) {
        check_recursive_continuity(fit$spec$train_tail, new_data_unprocessed, id = fit$spec$id)
        data_formatted <- fit %>% predict.recursive_panel(new_data = df, .check_order = FALSE, .raw = raw)
    } else {
        data_formatted <- predict_known_ids(fit, df, raw_ids = raw_ids)
    }

    data_formatted <- prediction_rows(data_formatted, time_stamp_predictors_tbl)

    list(
        new_data_forged = new_data_forged,
        row_map         = row_map,
        data_formatted  = data_formatted,
        forge_used_rng  = forge_used_rng,
        forge_signalled = forge_signalled
    )
}


# FORECAST ROW HELPERS ----

# Forged predictors without the columns named like the prediction columns
# (.pred, .pred_res) or the row key (.key). The actual and prediction rows of
# a workflow hold the predictors next to these columns. A predictor named
# .pred would replace the actual values, and one named .pred_res would clash
# with the predictions. Only .key, .index and .pred are kept in the end (see
# finalize_forecast_rows()), so the forecast does not need them.
drop_reserved_predictors <- function(predictors) {
    if (!is.data.frame(predictors)) return(predictors)
    reserved <- intersect(names(predictors), c(".key", ".pred", ".pred_res"))
    if (length(reserved) == 0) return(predictors)
    predictors[setdiff(names(predictors), reserved)]
}

# The prediction rows that fc_model_forecast() makes with
#   predictions %>%
#       dplyr::bind_cols(time_stamp_tbl) %>%
#       dplyr::mutate(.key = "prediction", .before = 0)
# built directly for the usual shapes: a tibble with only `.pred`, and a
# tibble of time stamps with `.index` (for a workflow without a date
# predictor, the processed predictors and `.index`) with as many rows and no
# column that bind_cols() would rename. Other shapes use these verbs.
prediction_rows <- function(predictions, time_stamp_tbl) {

    ts_names <- names(time_stamp_tbl)
    simple <- is_plain_tibble(predictions) &&
        identical(names(predictions), ".pred") &&
        is_tbl_df_class(time_stamp_tbl) &&
        ".index" %in% ts_names &&
        !any(c(".key", ".pred", ".pred_res") %in% ts_names) &&
        !anyDuplicated(ts_names) &&
        nrow(predictions) == nrow(time_stamp_tbl)

    if (!simple) {
        return(
            predictions %>%
                dplyr::bind_cols(time_stamp_tbl) %>%
                dplyr::mutate(.key = "prediction", .before = 0)
        )
    }

    n <- nrow(predictions)
    tibble::new_tibble(
        c(list(.key = rep("prediction", n), .pred = predictions$.pred), as.list(time_stamp_tbl)),
        nrow = n
    )
}

# TRUE for prediction rows built by prediction_rows() without the verbs
is_simple_prediction_rows <- function(data_formatted) {
    nms <- names(data_formatted)
    is_plain_tibble(data_formatted) &&
        identical(nms[1:2], c(".key", ".pred")) &&
        ".index" %in% nms &&
        !any(c(".key", ".pred", ".pred_res") %in% nms[-(1:2)]) &&
        !anyDuplicated(nms)
}

# TRUE when the forged actual data of a workflow has the usual shapes for
# bind_actual_values(): tibbles of outcomes (the first one is the actual
# value) and predictors with as many rows and no shared or reserved names.
# Without a date predictor the prediction rows hold the predictors of new
# data, which the actual rows share; their types must then be the same, so
# that binding them could not fail.
is_simple_actual_forge <- function(actual_forged, new_forged, data_formatted) {

    outcomes   <- actual_forged$outcomes
    predictors <- actual_forged$predictors
    shared     <- setdiff(names(data_formatted), c(".key", ".pred", ".index"))

    is_simple_prediction_rows(data_formatted) &&
        is_plain_tibble(outcomes) && is_plain_tibble(predictors) &&
        ncol(outcomes) >= 1 &&
        nrow(outcomes) == nrow(predictors) &&
        !any(names(outcomes) %in% names(predictors)) &&
        !any(c(".key", ".pred", ".pred_res", ".index") %in% names(outcomes)) &&
        !any(c(".key", ".pred", ".pred_res") %in% names(predictors)) &&
        (length(shared) == 0 ||
             identical(vctrs::vec_ptype(predictors), vctrs::vec_ptype(new_forged$predictors)))
}

# TRUE when the dates of the actual and prediction rows can be bound
index_types_combine <- function(actual_index, pred_index) {
    tryCatch({
        vctrs::vec_ptype2(actual_index, pred_index)
        TRUE
    }, error = function(e) FALSE)
}

# TRUE when the left-hand side of a model formula is the outcome column of
# `data` itself, so evaluating it would leave the column unchanged
is_unchanged_outcome <- function(formula_lhs, target_sym, data) {
    identical(formula_lhs, target_sym) && rlang::as_string(target_sym) %in% names(data)
}

# Name of the outcome column of a parsnip formula fit. `y_var` holds every
# variable on the left-hand side, such as "value" and "lambda" for
# box_cox_vec(value, lambda) ~ date.
outcome_column <- function(object, data) {
    y_var <- object$preproc$y_var
    found <- intersect(y_var, names(data))
    if (length(found) > 0) found[1] else y_var[1]
}

# The left-hand side of a model formula, computed from `data` as the fit did:
# with the variables and functions where the formula was written. A formula
# from another session can miss these, so the package's own search path is
# the second try. `trained` is the outcome the model was trained on, when known.
transform_outcome <- function(form, data, y_var, trained = NULL) {

    lhs <- rlang::f_lhs(form)
    env <- rlang::f_env(form) %||% globalenv()

    evaluate <- function(d) {
        tryCatch(
            rlang::eval_tidy(lhs, data = d, env = env),
            error = function(e) tryCatch(
                rlang::eval_tidy(lhs, data = d, env = rlang::ns_env("fcflow")),
                error = function(e2) stop(e)
            )
        )
    }

    drop_estimated_outcome(evaluate(data), evaluate, data, y_var, lhs, trained)
}

# The same check for the outcome of a workflow with a formula, which hardhat
# computes from the new data. Recipes keep their trained parameters.
check_forged_outcome <- function(forged, data, mld) {

    blueprint <- mld$blueprint
    if (!inherits(blueprint, "formula_blueprint") || length(forged$outcomes) != 1) return(forged)
    lhs   <- rlang::f_lhs(blueprint$formula)
    y_var <- intersect(all.vars(lhs), names(data))
    if (!is.call(lhs) || length(y_var) == 0) return(forged)

    # The check changes the outcome to values that need not be whole numbers
    ptypes <- blueprint$ptypes$outcomes
    is_int <- vapply(ptypes, function(x) is.integer(x) && !is.object(x), logical(1))
    ptypes[is_int] <- lapply(ptypes[is_int], as.double)
    blueprint$ptypes$outcomes <- ptypes

    forged$outcomes[[1]] <- drop_estimated_outcome(
        forged$outcomes[[1]],
        evaluate = function(d) hardhat::forge(d, blueprint, outcomes = TRUE)$outcomes[[1]],
        data = data, y_var = y_var[1], lhs = lhs, trained = mld$outcomes[[1]]
    )
    forged
}

# A transformation that estimates its parameters from the values, such as
# standardize_vec(value) or box_cox_vec(value) without a lambda, estimates them
# again from `data`, on another scale than the predictions. `values` are then
# NA with a warning, unless they are the values the model was trained on.
drop_estimated_outcome <- function(values, evaluate, data, y_var, lhs, trained = NULL) {

    n <- nrow(data)
    if (!is.numeric(values) || length(values) != n || n == 0) return(values)

    if (is.numeric(trained)) {
        known <- sort(as.numeric(trained))
        given <- sort(as.numeric(values))
        if (length(known) == length(given) && !any(outcome_values_differ(known, given))) return(values)
    }
    if (!estimates_box_cox_lambda(lhs) && !depends_on_other_rows(values, evaluate, data, y_var, lhs)) return(values)

    rlang::warn(c(
        paste0("The outcome transformation `", rlang::expr_deparse(lhs)[1], "` depends on all values of the data."),
        "x" = "Its parameters for the training data are not known, so the actual values cannot be put on the scale of the predictions. They are NA.",
        "i" = "Set the parameters in the formula (for example `box_cox_vec(value, lambda = 0.5)`), or use a recipe step such as `step_BoxCox()`, `step_normalize()` or `step_log()` in a workflow."
    ), class = "fc_outcome_transform_estimated")
    rep(NA_real_, n)
}

# TRUE when most of `values` change with other rows before and after them.
# log() changes none, and lags and differences only the first ones.
depends_on_other_rows <- function(values, evaluate, data, y_var, lhs) {

    n      <- nrow(data)
    # A zero stays zero on many scales
    known  <- !is.na(values) & values != 0
    differ <- function(rows, d, offset = 0) {
        part <- tryCatch(suppressWarnings(suppressMessages(evaluate(d))), error = function(e) NULL)
        if (!is.numeric(part) || length(part) != nrow(d)) return(NA)
        ref <- as.numeric(values[rows])
        new <- as.numeric(part[offset + seq_along(rows)])
        ok  <- known[rows]
        if (!any(ok)) ok <- !is.na(ref)
        any(ok) && sum(outcome_values_differ(ref[ok], new[ok])) > sum(ok) / 2
    }

    # The same rows between two copies with other numbers. A column with one
    # value, such as a lambda, is a parameter and keeps it.
    is_varying <- function(nm) {
        x <- data[[nm]]
        is.numeric(x) && !is.object(x) && (nm == y_var || length(unique(x)) > 1)
    }
    vars <- Filter(is_varying, intersect(all.vars(lhs), names(data)))
    is_time <- vapply(data, inherits, logical(1), what = c("Date", "POSIXct"))
    copies  <- rep(c(-1, 0, 1), each = n)
    between <- function(before, after) {
        wide <- data[rep(seq_len(n), 3), , drop = FALSE]
        for (nm in vars) {
            wide[[nm]] <- as.numeric(wide[[nm]]) * rep(c(before, 1, after), each = n)
        }
        # The copies are 400 years earlier and later: the same calendar
        for (nm in names(data)[is_time]) {
            days       <- 146097 * copies
            wide[[nm]] <- wide[[nm]] + if (inherits(data[[nm]], "Date")) days else days * 86400
        }
        differ(seq_len(n), wide, offset = n)
    }
    # Larger and smaller copies: each leaves some statistics as they are, such
    # as the minimum or the maximum
    if (length(vars) > 0) {
        out <- c(between(3, 7), between(1 / 3, 1 / 7))
        if (!all(is.na(out))) return(any(out, na.rm = TRUE))
    }

    # The transformation does not take such values: each half on its own
    if (n < 2) return(FALSE)
    half <- ceiling(n / 2)
    any(vapply(list(seq_len(half), (half + 1):n), function(rows) {
        isTRUE(differ(rows, data[rows, , drop = FALSE]))
    }, logical(1)))
}

# The outcome a parsnip fit was trained on, on the scale of the model, or NULL
training_outcome <- function(object) {
    fit <- object$fit
    if (!is.list(fit) || isS4(fit)) return(NULL)
    if (is.data.frame(fit[["data"]]) && ".actual" %in% names(fit[["data"]])) return(fit[["data"]][[".actual"]])
    if (is.data.frame(fit[["model"]])) {
        return(tryCatch(stats::model.response(fit[["model"]]), error = function(e) NULL))
    }
    NULL
}

# TRUE for a call of box_cox_vec() without a fixed lambda, also inside other
# calls. The estimated lambda is often at the end of its range (-1 or 2), so
# two parts of the data can give the same one by chance.
estimates_box_cox_lambda <- function(expr) {
    if (!is.call(expr)) return(FALSE)
    fn <- expr[[1]]
    if (is.call(fn) && length(fn) == 3) fn <- fn[[3]]
    if (identical(fn, quote(box_cox_vec))) {
        lambda <- tryCatch(match.call(timetk::box_cox_vec, expr)$lambda, error = function(e) 0)
        if (is.null(lambda) || identical(lambda, "auto")) return(TRUE)
    }
    any(vapply(as.list(expr)[-1], estimates_box_cox_lambda, logical(1)))
}

# IDS WITHOUT TRAINING DATA ----

# The id column of a grouped model (naive, seasonal naive or window with an
# `id`), or NULL
grouped_model_id <- function(object) {
    extras <- if (is.list(object$fit)) object$fit$extras else NULL
    id     <- if (is.list(extras)) extras$id else NULL
    if (isTRUE(extras$is_grouped) && is.character(id) && length(id) == 1) id else NULL
}

# The ids a grouped model has training values for, as character: the ids
# that its bridge stored, without those whose stored values are all missing.
# A formula drops the rows with a missing outcome before the bridge sees them,
# but a workflow's recipe keeps them; the stored data has one row per id
# value. Fits made before the bridge kept `id_values` have the id column in
# their stored series, or else the factor levels of the formula.
grouped_model_known_ids <- function(object, id) {
    bridge <- object$fit
    ids    <- bridge$extras$id_values
    actual <- if (is.data.frame(bridge$data)) bridge$data$.actual else NULL
    if (!is.null(ids) && !is.null(actual) && length(actual) == length(ids)) {
        ids <- ids[!is.na(actual)]
    }
    if (is.null(ids) && is.data.frame(bridge$models$model_1)) ids <- bridge$models$model_1[[id]]
    if (is.null(ids) && is.list(object$preproc)) ids <- object$preproc$xlevels[[id]]
    if (is.null(ids)) return(NULL)
    unique(as.character(ids))
}

# predict() of a parsnip model, also the parsnip fit of a workflow with the
# forged predictors. A grouped model has no history for an id that was not in
# its training data (or whose training values were all missing), and gave NA
# for it without a word, or with a formula failed for every id because
# model.frame() stops on a new factor level. The rows of those ids now get NA
# predictions, with a warning, and the other ids keep theirs. The check uses
# the ids of the training rows with a value, not the factor levels, so a
# level without training rows counts as unknown.
#
# `raw_ids`: for a workflow, the ids of new_data before the recipe, one per
# row of `new_data`. The recipe turns an id that is not a level of the
# training data into NA, so a missing id with a raw value is unknown too. The
# warning names the ids as new_data has them.
predict_known_ids <- function(object, new_data, raw_ids = NULL) {

    id    <- grouped_model_id(object)
    known <- if (!is.null(id)) grouped_model_known_ids(object, id) else NULL
    if (is.null(known) || !id %in% names(new_data)) {
        return(stats::predict(object, new_data = new_data))
    }

    id_values <- new_data[[id]]
    unknown   <- !is.na(id_values) & !as.character(id_values) %in% known
    labels    <- as.character(id_values)
    if (!is.null(raw_ids) && length(raw_ids) == length(id_values)) {
        unknown <- unknown | (is.na(id_values) & !is.na(raw_ids))
        labels  <- as.character(raw_ids)
    }
    if (!any(unknown)) {
        return(stats::predict(object, new_data = new_data))
    }

    model_desc <- tryCatch(get_model_description(object), error = function(e) "A model")
    new_ids    <- unique(labels[unknown])
    rlang::warn(paste0(
        model_desc, " has no training data for id: ", paste(new_ids, collapse = ", "),
        ". Its predictions for these ids are NA."
    ), class = "fc_unknown_id")

    preds <- tibble::tibble(.pred = rep(NA_real_, nrow(new_data)))
    if (!all(unknown)) {
        preds_known <- stats::predict(object, new_data = new_data[!unknown, , drop = FALSE])
        preds$.pred[!unknown] <- preds_known$.pred
    }
    preds
}

# KEPT DATA ----

# Columns of a forecast that the columns kept with keep_data = TRUE (or
# conf_by_id = TRUE) must not repeat. `.nested.col` holds the per-model
# results while they are combined.
forecast_col_names <- c(
    ".model_id", ".model_desc", ".key", ".index", ".value", ".conf_lo", ".conf_hi", ".nested.col"
)

# The names that columns of new_data or actual_data get in the forecast: the
# name of a forecast column gets the prefix "data", repeated until the name
# is new (`.value` becomes `data.value`). A prefix keeps `.conf_lo` and
# `.conf_hi` from becoming names that start with ".conf_", which the
# forecast places next to its intervals. `taken` holds the names of both
# frames (see kept_data_taken()), so a column gets the same new name in
# new_data and in actual_data, and that name is no column of either frame.
kept_data_names <- function(nms, taken = nms) {
    out <- nms
    for (i in which(nms %in% forecast_col_names)) {
        new <- paste0("data", nms[i])
        while (new %in% c(taken, out, forecast_col_names)) new <- paste0("data", new)
        out[i] <- new
    }
    out
}

# The names of new_data and actual_data, which kept_data_names() avoids
kept_data_taken <- function(new_data, actual_data) {
    unique(c(
        if (is.data.frame(new_data)) names(new_data),
        if (is.data.frame(actual_data)) names(actual_data)
    ))
}

rename_kept_data <- function(data, taken = names(data)) {
    if (!is.data.frame(data)) return(data)
    old <- names(data)
    new <- kept_data_names(old, taken = taken)
    changed <- old != new
    if (!any(changed)) return(data)
    dplyr::rename(data, dplyr::all_of(stats::setNames(old[changed], new[changed])))
}

warn_kept_data_names <- function(new_data, actual_data) {
    old <- kept_data_taken(new_data, actual_data)
    new <- kept_data_names(old)
    changed <- old != new
    if (!any(changed)) return(invisible(NULL))
    bullets <- paste0("`", old[changed], "` as `", new[changed], "`")
    names(bullets) <- rep("*", length(bullets))
    rlang::warn(c(
        "`keep_data = TRUE` keeps these columns of `new_data` or `actual_data` under a new name, because the forecast has columns of the same name:",
        bullets
    ), class = "fc_kept_data_renamed")
}

# actual_data %>%
#     dplyr::mutate(.key = "actual") %>%
#     dplyr::mutate(.index = idx)
# with base assignment when actual_data is a plain tibble and idx has one
# date per row
add_actual_key_index <- function(actual_data, idx) {

    if (!is_tbl_df_class(actual_data) || !is.atomic(idx) || length(idx) != nrow(actual_data)) {
        return(
            actual_data %>%
                dplyr::mutate(.key = "actual") %>%
                dplyr::mutate(.index = .env$idx)
        )
    }

    actual_data[[".key"]]   <- rep("actual", nrow(actual_data))
    actual_data[[".index"]] <- idx
    actual_data
}

# The actual rows bound in front of the prediction rows. With the verbs, the
# actual data is bound with dplyr::bind_rows(), `.pred` takes the actual value
# where it is missing (on all actual rows), and only `.key`, `.pred` and
# `.index` are used afterwards. This builds those three columns with the same
# vctrs type rules. index_types_combine() must hold.
bind_actual_values <- function(data_formatted, actual_value, actual_index) {

    pred   <- data_formatted$.pred
    n_act  <- length(actual_value)
    n_pred <- length(pred)

    pred_all   <- vctrs::vec_c(vctrs::vec_init(pred, n_act), pred)
    actual_all <- vctrs::vec_c(actual_value, vctrs::vec_init(actual_value, n_pred))

    tibble::new_tibble(
        list(
            .key   = c(rep("actual", n_act), data_formatted$.key),
            .pred  = ifelse(is.na(pred_all), actual_all, pred_all),
            .index = vctrs::vec_c(actual_index, data_formatted$.index)
        ),
        nrow = n_act + n_pred
    )
}

# The forecast tibble from the formatted rows:
#   data_formatted %>%
#       dplyr::select(.key, .index, .value = .pred) %>%
#       dplyr::mutate(.key = factor(.key, levels = c("actual", "prediction")))
finalize_forecast_rows <- function(data_formatted) {

    nms <- names(data_formatted)
    if (is_plain_tibble(data_formatted) && all(c(".key", ".index", ".pred") %in% nms) && !anyDuplicated(nms)) {
        return(tibble::new_tibble(
            list(
                .key   = factor(data_formatted$.key, levels = c("actual", "prediction")),
                .index = data_formatted$.index,
                .value = data_formatted$.pred
            ),
            nrow = nrow(data_formatted)
        ))
    }

    data_formatted %>%
        dplyr::select(.key, .index, .value = .pred) %>%
        dplyr::mutate(.key = factor(.key, levels = c("actual", "prediction")))
}

detect_net <- function(object){
    if (inherits(object, "_fishnet") || inherits(object, "_elnet") || inherits(object, "_multnet") || inherits(object, "_lognet")){
        res <- TRUE
    } else {
        res <- FALSE
    }
    return(res)
}

# POSITIONAL BRIDGE CHECK ----

# Bridges that forecast nrow(new_data) steps after the end of a single training
# series and attach them to the rows of new_data in order, whatever the dates
positional_bridge_classes <- c(
    "Arima_fit_impl", "auto_arima_fit_impl",
    "arima_xgboost_fit_impl", "auto_arima_xgboost_fit_impl",
    "Adam_fit_impl", "Auto_adam_fit_impl",
    "ets_fit_impl", "smooth_fit_impl", "croston_fit_impl", "theta_fit_impl",
    "nnetar_fit_impl",
    "tbats_fit_impl", "stlm_ets_fit_impl", "stlm_arima_fit_impl",
    "temporal_hier_fit_impl",
    "naive_fit_impl", "snaive_fit_impl", "window_function_fit_impl"
)

# How a bridge uses the dates of new_data. SNAIVE and window models assign
# their stored values to the rows of a series in date order, so rows out of
# date order get the right values. SNAIVE fits that store a time step give rows
# with the same date the same value, and those with a calendar step (not row
# order) also count the steps between dates, so gaps get the right values too.
# NAIVE, Croston and window models with a single stored value forecast the
# same value for every row, so neither row order nor gaps change a forecast.
bridge_date_use <- function(bridge) {
    step <- if (inherits(bridge, "snaive_fit_impl")) bridge$extras$step else NULL
    list(
        sorts_by_date    = inherits(bridge, c("snaive_fit_impl", "window_function_fit_impl")),
        ties_share_value = !is.null(step),
        uses_spacing     = !is.null(step) && !identical(step$unit, "rows"),
        constant         = inherits(bridge, c("naive_fit_impl", "croston_fit_impl")) ||
            (inherits(bridge, "window_function_fit_impl") &&
                 length(unique(bridge$models$model_1$value)) <= 1)
    )
}

# Warn when the dates of new_data do not continue the training data of such a
# bridge: rows on or before the last training date, rows out of date order, or
# skipped periods. Splits made with `lag` in rsample add training rows to the
# test data on purpose, so this warns instead of stopping. Checks that cannot
# misplace a bridge's forecasts (see bridge_date_use()) are left out.
warn_positional_bridge_dates <- function(model_fit, idx_new) {

    bridge <- model_fit$fit
    if (!inherits(bridge, positional_bridge_classes)) return(invisible(NULL))
    if (isTRUE(bridge$extras$is_grouped)) return(invisible(NULL))

    idx_train <- tryCatch(timetk::tk_index(bridge$data), error = function(e) NULL)

    checkable <- length(idx_train) >= 2 && length(idx_new) > 0 &&
        inherits(idx_train, c("Date", "POSIXct")) &&
        identical(class(idx_train), class(idx_new)) &&
        !anyNA(idx_train) && !anyNA(idx_new) &&
        !anyDuplicated(idx_train)
    if (!checkable) return(invisible(NULL))

    date_use  <- bridge_date_use(bridge)
    train_end <- max(idx_train)
    problems  <- character(0)

    n_inside <- sum(idx_new <= train_end)
    if (n_inside > 0) {
        problems <- c(problems, paste0(
            n_inside, " of ", length(idx_new), " rows are on or before the last training date. ",
            "(An rsample split made with `lag` adds training rows to the test data.)"
        ))
    }

    order_problem <- FALSE
    if (date_use$constant) {
        # Every row gets the same forecast, so row order, repeated dates and
        # gaps cannot misplace it
    } else if (!date_use$sorts_by_date) {
        if (is.unsorted(idx_new, strictly = TRUE)) {
            order_problem <- TRUE
            problems <- c(problems, "The rows are not in date order, or dates repeat.")
        }
    } else if (!date_use$ties_share_value && anyDuplicated(idx_new)) {
        order_problem <- TRUE
        problems <- c(problems, "Dates repeat.")
    }

    if (!order_problem && n_inside == 0 && !date_use$uses_spacing && !date_use$constant) {
        # Largest spacing in the training dates, so that weekends in business
        # day data do not count as gaps
        step_max <- max(diff(as.numeric(sort(idx_train))))
        gaps     <- diff(as.numeric(c(train_end, sort(idx_new))))
        if (any(gaps > 1.5 * step_max)) {
            problems <- c(problems, "The dates skip periods after the training data, or between rows.")
        }
    }

    if (length(problems) > 0) {
        model_desc <- tryCatch(get_model_description(model_fit), error = function(e) "A model")
        if (date_use$constant) {
            headline <- paste0(
                model_desc, " forecasts the same value for every row of `new_data`, from its last ",
                "training date (", format(train_end), ")."
            )
            hint <- paste0(
                "Rows on or before the last training date get this forecast, not a fitted value. ",
                "Use `new_data` that starts after the training data, or refit the model with fc_refit()."
            )
        } else if (date_use$uses_spacing) {
            headline <- paste0(
                model_desc, " places each row of `new_data` in its season by the time steps from ",
                "its last training date (", format(train_end), ")."
            )
            hint <- paste0(
                "Rows on or before the last training date get the latest training value at their ",
                "seasonal position, not a forecast. Use `new_data` that starts after the training ",
                "data, or refit the model with fc_refit()."
            )
        } else {
            headline <- paste0(
                model_desc, " forecasts the rows of `new_data` in ",
                if (date_use$sorts_by_date) "date order" else "order",
                ", as consecutive periods after its last training date (", format(train_end), "). ",
                if (date_use$sorts_by_date) "It does not use the spacing of their dates." else "It does not use their dates."
            )
            hint <- paste0(
                "These forecasts are attached to the wrong dates. Use `new_data` that starts right after ",
                "the training data, in date order and without gaps, or refit the model with fc_refit()."
            )
        }
        rlang::warn(c(
            headline,
            stats::setNames(problems, rep("x", length(problems))),
            i = hint
        ), class = "fc_forecast_dates")
    }

    invisible(NULL)
}

# WORKFLOW FORGE HELPERS ----

# Positions in `new_data` of the rows a recipe returned, or NULL when they
# cannot be told apart. Recipes can drop rows (step_naomit) or reorder them
# (step_arrange), so forecasts cannot be matched to `new_data` by position.
forged_row_map <- function(new_data, predictors, ts_col, blueprint) {

    n_new <- nrow(new_data)
    n_out <- nrow(predictors)

    ts_new <- NULL
    ts_out <- NULL
    if (!is.na(ts_col) && ts_col %in% names(new_data) &&
        identical(class(new_data[[ts_col]]), class(predictors[[ts_col]]))) {
        ts_new <- new_data[[ts_col]]
        ts_out <- predictors[[ts_col]]
    }
    dates_agree <- function(map) {
        is.null(ts_new) || isTRUE(all(ts_new[map] == ts_out | (is.na(ts_new[map]) & is.na(ts_out))))
    }

    # When the recipe sorts, samples or slices the rows, pass the row numbers
    # through it in the outcome column. This also matches panel rows whose
    # dates repeat. If that fails (for example step_sample() draws other rows)
    # and there is no date predictor to check the order against, continue
    # only when these steps left the order unchanged.
    has_order_step <- any(purrr::map_lgl(blueprint$recipe$steps, is_row_order_step))
    if (has_order_step) {
        tagged_map <- forge_row_numbers(new_data, predictors, blueprint)
        if (!is.null(tagged_map) && dates_agree(tagged_map)) return(tagged_map)
        if (is.null(ts_new) && !row_order_steps_keep_order(new_data, predictors, blueprint)) return(NULL)
    }

    # Same rows in the same order
    if (n_out == n_new && dates_agree(seq_len(n_new))) return(seq_len(n_new))

    # Rows dropped for missing values (step_naomit): try the predictor columns,
    # then the outcome as well, then every column
    if (n_out < n_new) {
        col_sets <- list(
            names(blueprint$ptypes$predictors),
            c(names(blueprint$ptypes$predictors), names(blueprint$ptypes$outcomes)),
            names(new_data)
        )
        for (cols in col_sets) {
            cols     <- intersect(cols, names(new_data))
            complete <- which(stats::complete.cases(new_data[cols]))
            if (length(complete) == n_out && dates_agree(complete)) return(complete)
        }
    }

    # No rows were added, but the dates or the dropped rows do not match
    # new_data: the recipe changed the dates (floor_date() in step_mutate()),
    # sorted the rows (step_ts_pad()) or dropped them for another reason.
    # Follow the rows through the recipe by their row numbers.
    if (n_out <= n_new && !has_order_step) {
        tagged_map <- forge_row_numbers(new_data, predictors, blueprint)
        if (!is.null(tagged_map)) return(tagged_map)
    }

    # Rows dropped or reordered otherwise: match on dates when each is unique.
    # Without a row order step no row can appear twice, so a date that matches
    # two forged rows means the recipe changed the dates.
    if (!is.null(ts_new) && !anyNA(ts_new) && !anyDuplicated(ts_new)) {
        map <- match(ts_out, ts_new)
        if (!anyNA(map) && (has_order_step || !anyDuplicated(map))) return(map)
    }

    NULL
}

# Non-skipped recipe steps that can change the order of the rows of new data
is_row_order_step <- function(step) {
    inherits(step, c("step_arrange", "step_sample", "step_slice")) && !isTRUE(step$skip)
}

# Positions in `new_data` of the forged rows, found by forging again with the
# row numbers as the outcome. NULL when the outcome changes the predictors or
# their order, or when the recipe changes the outcome values in a way that
# does not keep their order.
forge_row_numbers <- function(new_data, predictors, blueprint) {

    y_var <- names(blueprint$ptypes$outcomes)
    if (length(y_var) != 1 || !y_var %in% names(new_data)) return(NULL)

    tagged <- new_data
    tagged[[y_var]] <- seq_len(nrow(new_data))
    forged <- tryCatch(
        suppressWarnings(suppressMessages(hardhat::forge(tagged, blueprint, outcomes = TRUE))),
        error = function(e) NULL
    )
    if (is.null(forged) || !identical(forged$predictors, predictors)) return(NULL)

    valid <- function(rows) {
        is.numeric(rows) && length(rows) == nrow(predictors) && !anyNA(rows) &&
            !anyDuplicated(rows) && all(rows %in% seq_len(nrow(new_data)))
    }
    rows <- forged$outcomes[[1]]
    if (valid(rows)) return(as.integer(rows))

    # The recipe changed the row numbers (step_log() on the outcome). Forge
    # them again without the row order steps. When the values still rise or
    # fall with the row number, those rows are in the order of new_data, and
    # each forged value gives the position of its row.
    plain <- tryCatch(
        suppressWarnings(suppressMessages(
            hardhat::forge(tagged, without_row_order_steps(blueprint), outcomes = TRUE)
        )),
        error = function(e) NULL
    )
    if (is.null(plain) || nrow(plain$outcomes) != nrow(new_data)) return(NULL)
    plain_rows <- plain$outcomes[[1]]
    monotone <- is.numeric(plain_rows) && !anyNA(plain_rows) &&
        (!is.unsorted(plain_rows, strictly = TRUE) || !is.unsorted(rev(plain_rows), strictly = TRUE))
    if (!monotone) return(NULL)

    rows <- match(forged$outcomes[[1]], plain_rows)
    if (valid(rows)) as.integer(rows) else NULL
}

# The blueprint with the row order steps skipped
without_row_order_steps <- function(blueprint) {
    blueprint$recipe$steps <- purrr::map(blueprint$recipe$steps, function(step) {
        if (is_row_order_step(step)) step$skip <- TRUE
        step
    })
    blueprint
}

# TRUE when forging without the row order steps gives the same predictors,
# so those steps did not change the order of the rows
row_order_steps_keep_order <- function(new_data, predictors, blueprint) {

    plain <- tryCatch(
        suppressWarnings(suppressMessages(
            hardhat::forge(new_data, without_row_order_steps(blueprint), outcomes = TRUE)$predictors
        )),
        error = function(e) NULL
    )
    identical(plain, predictors)
}

# `new_data` without the outcome gets a placeholder outcome so the recipe can
# run. Predictors computed from the outcome (for example step_lag(value)) would
# then come from the placeholder, so forge again with another value and stop
# when any predictor changes.
abort_if_predictors_use_outcome <- function(new_data, blueprint, predictors, y_var) {

    new_data[, y_var] <- 2000
    alt <- tryCatch(
        suppressWarnings(suppressMessages(
            hardhat::forge(new_data, blueprint, outcomes = TRUE)$predictors
        )),
        error = function(e) NULL
    )
    if (is.null(alt) || identical(alt, predictors)) return(invisible(NULL))

    common  <- intersect(names(predictors), names(alt))
    changed <- common[!purrr::map2_lgl(predictors[common], alt[common], identical)]
    changed <- c(changed, setdiff(union(names(predictors), names(alt)), common))

    rlang::abort(c(
        paste0(
            "The recipe computes predictors from the outcome (", paste0("'", y_var, "'", collapse = ", "),
            "), but `new_data` has no outcome column, so these predictors would come from a placeholder value."
        ),
        i = paste0("Predictors that depend on the outcome: ", paste(changed, collapse = ", "), "."),
        i = "Add the outcome to `new_data`, or use `recursive()` for lagged outcome predictors."
    ))
}

# WORKFLOW MOLD HELPER ----

# Returns the mold stored in a trained workflow. Requires hardhat >= 1.1.0,
# which fixed stored blueprints that could not forge
# (https://github.com/tidymodels/hardhat/issues/200).
get_workflow_mold <- function(object) {
    # The fitted workflow stores the mold built from its training data, so
    # forging with its blueprint applies the preprocessing the model trained
    # with. Re-molding the recipe template could prep it on other data.
    workflows::extract_mold(object)
}
