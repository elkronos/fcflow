# FCFLOW FORECAST ----

#' Forecast future data
#'
#' Forecasts new data with each model of a Model Table and returns the predictions in one
#' tibble. A calibrated table also gives confidence intervals.
#'
#' @param object A Model Table. Each model needs its own `.model_id`.
#' @param new_data A tibble with the future rows to forecast. If `NULL` (and without `h`),
#'  `fc_forecast()` forecasts the calibration data.
#' @param h The forecast horizon, such as `12` or `"1 year"`. Extends the calibration data
#'  `h` periods into the future. Use it for a single series without external regressors.
#'  You cannot combine it with `new_data`.
#' @param actual_data Observed data to add to the output, with `.key = "actual"`.
#' @param conf_interval The confidence level: a single proportion between 0 and 1, such as
#'  0.95. Use `NULL` to leave out the intervals.
#' @param conf_by_id Whether to compute the intervals per time series.
#'
#'  - `FALSE`: one interval estimate per model.
#'
#'  - `TRUE`: one per model and series. Needs a table calibrated with
#'    `fc_calibrate(id = ...)`. Without calibration, it has no effect.
#'  An `id` that is named like a forecast column, such as `.index`, is called `data.index` in
#'  the forecast.
#' @param conf_method The interval method. One of:
#'
#'  - `conformal_default`: A normal approximation. Uses `qnorm()` with a standard deviation
#'    estimated from the calibration residuals. Despite the name, it is not a conformal
#'    method.
#'
#'  - `conformal_split`: Split conformal inference, as described by Lei _et al_ (2018).
#'
#'  - `normal_by_horizon`: A normal approximation with one standard deviation per step ahead,
#'    so intervals widen with the horizon. Needs a table calibrated on resamples (see
#'    [fc_calibrate()]). Not available for nested forecasting.
#'
#' @param keep_data Whether to add the columns of `new_data` and `actual_data` to the output.
#'  Default: `FALSE`. A column with the name of a forecast column (`.model_id`,
#'  `.model_desc`, `.key`, `.index`, `.value`, `.conf_lo` or `.conf_hi`) gets the prefix
#'  `data`, for example `data.value`, with a warning.
#' @param arrange_index Whether to sort the rows of each model by `.key` and `.index`, oldest
#'  first. `FALSE` (the default) keeps the order of the data.
#' @param ... Arguments passed to [timetk::future_frame()] when you use `h`:
#'  `.inspect_weekdays`, `.inspect_months`, `.skip_values` and
#'  `.insert_values`. `fc_forecast()` ignores any other argument, and any
#'  argument when you do not use `h`, with a warning. It stops with an error when
#'  `.skip_values` or `.insert_values` would change other dates, which can happen with
#'  date-times outside UTC. Use `Date` columns for daily or longer steps. For steps within
#'  the day, convert the dates of the series and the values to UTC. Values in another time
#'  zone than the series can be used by their clock time, with a warning. For monthly and
#'  longer steps, a value usually stands for its month or quarter, not for its day: a date
#'  inserted into a month or quarter that already has one is left out without a message,
#'  except when the step is two months. The values
#'  are dates of the data, before the recipe, also when the forecast shows another date that
#'  the recipe makes, such as `due = date + 30`. On a calibrated table, values that are only
#'  dates after the recipe can still be applied to those, with a warning. There is also a
#'  warning when a day is that of one date in the data and, after the recipe, of another.
#'  Then check which of the two the forecast leaves out.
#' @param date_var The name of the date column of the rows, as a string. The models keep it.
#'  `NULL` (the default) keeps the choice made earlier, if any. See [fc_calibrate()].
#'
#' @return
#' A tibble with one row per model and forecast date, plus the rows of `actual_data`:
#'
#' - `.model_id` and `.model_desc`: The model's ID and description in the Model Table. Actual
#'   rows have `NA` and "ACTUAL".
#' - `.key`: "actual" or "prediction".
#' - `.index`: The date or date-time.
#' - `.value`: The actual or predicted value.
#' - `.conf_lo` and `.conf_hi`: The limits of the confidence interval. A table without
#'   calibration does not give these columns.
#'
#' `fc_forecast()` leaves out models that fail to forecast, with a warning. If all models fail,
#' it stops with an error.
#'
#' @details
#'
#' __New Data__
#'
#' `new_data` needs the date column and any external regressors (xregs) that the models use.
#'
#'    - __Evaluation data__: Pass the test set, such as `rsample::testing(splits)`. Without
#'      `new_data` and `h`, `fc_forecast()` uses the calibration data, or `actual_data` when
#'      the table is not calibrated. A table calibrated on resamples needs `new_data` or `h`.
#'    - __Future data__: Create it with [timetk::future_frame()] and add the xregs.
#'    - __Outcome__: Workflows can forecast `new_data` without an outcome column, unless the
#'      recipe computes predictors from the outcome (for example `step_lag()`). The model then
#'      fails with an error. Add the outcome to `new_data` or use [recursive()].
#'    - __Postprocessors__: Workflows with a tailor postprocessor fail with an error.
#'    - __Single-series models__: ARIMA, ETS, TBATS, STLM, NNETAR, ADAM, Croston, Theta,
#'      THIEF, naive and window models (without an id) do not use the dates of `new_data`.
#'      They forecast its rows in order, as consecutive periods after their training data.
#'      `fc_forecast()` warns when rows are on or before the last training date (as with an
#'      rsample split made with `lag`), skip periods, or are out of date order.
#'      When several training rows have the same date, rows with the last training date are not
#'      counted, because they can be new, and repeated dates are not a problem. When a recipe or
#'      formula gives them the same date, such as the first day of their month, the dates before it
#'      are compared if they are known: not for a formula, nor for a recipe made with other data
#'      than the model was trained on, nor for calibration data, which has the changed dates.
#'      There is no warning when a step with `skip = TRUE` gives them the same date.
#'      Some models need fewer checks: window and SNAIVE models sort the rows by date, SNAIVE
#'      models that place seasons by calendar time count skipped periods, and models that
#'      repeat one value (NAIVE, Croston, some window models) give it to every row.
#'
#' __H (Horizon)__
#'
#' `h` extends the calibration data. If the table is not calibrated, it extends `actual_data`.
#'
#'    - __Start__: The forecast starts right after the last calibration date, also after
#'      [fc_refit()], which keeps the calibration data. When `actual_data` or the refit data
#'      end later, the forecast overlaps observed data and `fc_forecast()` shows a message.
#'      To forecast after the end of the data, pass
#'      `new_data = timetk::future_frame(<data>, .length_out = h)` instead.
#'    - __Refit first__: Single-series models count periods from the end of their training
#'      data. Refit them on data that includes the calibration period, or their forecasts get
#'      the wrong dates, with a warning.
#'    - __Limits__: `h` cannot supply xregs, and stops with an error for data with overlapping
#'      dates from several series. Use `new_data` for both.
#'
#' __Actual Data__
#'
#' For a workflow, the actual values are the outcome after the recipe is applied to
#' `actual_data`, on the same scale as the predictions (for example after `step_log()`).
#'
#' Recipe steps that clean the outcome, such as `step_ts_clean()`, imputation or smoothing,
#' also clean these values. `fc_forecast()` then warns, names the steps and counts the changed
#' values. If it cannot compare the values (for example because the recipe removes rows), it
#' warns that the steps can change them. Set `skip = TRUE` on these steps to clean only the
#' training data.
#'
#' __Confidence Interval Estimation__
#'
#' The intervals come from the out-of-sample residuals that [fc_calibrate()] stores. Each model
#' (or each series, with `conf_by_id = TRUE`) gets one interval width for all forecast rows.
#' Only `conf_method = "normal_by_horizon"` gives each step ahead its own width.
#'
#' The intervals rest on two assumptions:
#'
#' - The calibration residuals behave like the future forecast errors: they come from data
#'   the model was not trained on, and the size of the errors does not change over time.
#' - The forecast horizon is no longer than the calibration window. Errors usually grow with
#'   the horizon, so intervals for later steps are likely too narrow. `fc_forecast()` shows a
#'   message when a forecast covers more dates than its calibration data.
#'
#' One width for all steps is usually too wide for the first steps and too narrow for the last
#' ones. A single test set also shows only one draw of the errors. Calibrate on resamples (see
#' [fc_calibrate()]) when you rely on the intervals.
#'
#' All methods drop `NA` and infinite calibration residuals, with a warning.
#'
#' _Conformal Default Method:_
#'
#' The interval is symmetric around the prediction and has no distribution-free coverage
#' guarantee. Its standard deviation is close to the root mean squared error of the residuals.
#' If their mean is not zero, the interval gets wider and does not shift.
#'
#' _Conformal Split Method:_
#'
#' The half-width is the `ceiling(conf_interval * (n + 1))`-th smallest absolute calibration
#' residual, as in `probably::int_conformal_split()`. A 95% interval needs at least 19
#' residuals. With fewer, `fc_forecast()` uses the largest residual and warns.
#'
#' _Normal By Horizon Method:_
#'
#' The standard deviation is the root mean squared error of each step ahead over the resamples.
#' Where it would fall from one step to the next, `fc_forecast()` averages it with its
#' neighbours, so the intervals never get narrower with the horizon. Steps beyond the
#' assessment window of the resamples keep its last width.
#'
#' The first date of the forecast (of each series with `conf_by_id = TRUE`) counts as step 1,
#' so start the forecast right after the data you fitted the models on. The coverage is
#' approximate, and tends to be below `conf_interval` with few resamples.
#'
#' _Intervals After a Refit:_
#'
#' [fc_refit()] does not change the intervals: they still come from the calibration residuals
#' of the models before the refit. They can be too narrow for a trending series, or for a
#' horizon longer than the calibration window. To update them, calibrate the refit models on
#' data that the refit did not use.
#'
#' __Models on Different Scales__
#'
#' The forecasts are on the scale each model was trained on, and the actual rows on that of the
#' first model. If a calibrated table has models with different transformations of the outcome,
#' such as the value and `step_log()`, `fc_forecast()` warns. It does not back-transform.
#'
#' __Keep Data__
#'
#' Use `keep_data = TRUE` when you need columns of `new_data` next to the forecasts, such as
#' the series id in panel data.
#'
#' If a workflow's recipe adds, removes or reorders rows (for example `step_naomit()` or
#' `step_arrange()`), `fc_forecast()` matches the forecasts to the rows of `new_data` by missing
#' values, row number or date. If it cannot match them, the model fails with
#' `keep_data = TRUE`. It also fails without `keep_data` when the recipe removes the date
#' column, because the dates then come from the rows of `new_data`. `step_sample()` draws
#' different rows on each run, so it needs a date predictor with unique values.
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
#' # Split Data 90/10
#' splits <- initial_time_split(m750, prop = 0.9)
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
#' # Calibrate
#'
#' calibration_tbl <- models_tbl %>%
#'     fc_calibrate(new_data = testing(splits))
#'
#' # Accuracy
#'
#' calibration_tbl %>%
#'     fc_accuracy()
#'
#' # Future forecast
#'
#' calibration_tbl %>%
#'     fc_forecast(
#'         new_data    = testing(splits),
#'         actual_data = m750
#'     )
#'
#' # Alternative: forecast without confidence intervals
#' # Skips the calibration step
#'
#' models_tbl %>%
#'     fc_forecast(
#'         new_data    = testing(splits),
#'         actual_data = m750
#'     )
#'
#' # Keep new data with forecast
#' # Adds the columns of the new data, such as an ID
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
                               keep_data = FALSE, arrange_index = FALSE, ..., date_var = NULL) {

    check_date_var_arg(date_var)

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

        has_models <- is.list(object) && ".model" %in% names(object)

        # The methods get the models as they are, so this copy is for the checks only
        if (!is.null(date_var) && has_models) object$.model <- set_named_dates(object$.model, date_var)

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
        if (has_models) {
            check_named_dates(object$.model, actual_data, "actual_data", model_ids = object$.model_id)
        }
        if (using_actual) {
            if (has_models && is.data.frame(actual_data) && has_named_dates(object$.model[1])) {
                first <- object$.model[[1]]
                if (!named_index_name(first, actual_data) %in% date_columns(actual_data)) {
                    abort_no_dates_to_extend(named_date(first))
                }
            }
            # The only date column needs no model to choose it. fc_forecast() can still get an
            # object without models here, which the default method stops.
            validate_no_overlapping_dates(
                data          = actual_data,
                abort_message = abort_msg,
                date_var      = if (length(date_columns(actual_data)) > 1) model_index_name(object$.model[[1]], actual_data)
            )
        } else {
            calib_data <- if (has_named_dates(object$.model)) {
                purrr::detect(named_calibrations(object, h = h), is.data.frame)
            } else if (is_calibrated_on_resamples(object)) {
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
                                       keep_data = FALSE, arrange_index = FALSE, ..., date_var = NULL) {
    cli::cli_abort(c("Received an object of class: {.obj_type_friendly {object}}.",
                     "Expected an object of class:",
                     "1. 'fc_tbl' - A Model Table made with 'fc_table()' and calibrated with 'fc_calibrate()'."))
}

#' @export
fc_forecast.fc_tbl <- function(object, new_data = NULL, h = NULL, actual_data = NULL,
                                            conf_interval = 0.95, conf_by_id = FALSE, conf_method = "conformal_default",
                                            keep_data = FALSE, arrange_index = FALSE, ..., date_var = NULL) {

    if (!is.null(date_var)) object$.model <- set_named_dates(object$.model, date_var)
    check_named_dates(object$.model, new_data, "new_data", model_ids = object$.model_id)
    check_named_dates(object$.model, actual_data, "actual_data", model_ids = object$.model_id)

    data <- object

    # Arguments in ... for timetk::future_frame() with `h`; a warning names
    # the others. The names are read without evaluating the arguments, so
    # only the arguments in use are evaluated.
    future_frame_args <- lapply(future_frame_dots(rlang::enquos(...), h = h), rlang::eval_tidy)

    new_data    <- table_index_first(data$.model, posixlt_to_posixct(new_data))
    actual_data <- table_index_first(data$.model, posixlt_to_posixct(actual_data))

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

        # Without new data, the models get the calibration data. The dates in it that
        # `date_var` names are changed back to those before the recipe.
        named_cals <- if (is.null(new_data) && has_named_dates(data$.model)) named_calibrations(data, h = h)

        # `h` extends the latest resample
        if (is_calibrated_on_resamples(data)) {
            data$.calibration_data <- rep(list(latest_resample_window(data)), nrow(data))
        }
        if (!is.null(named_cals)) data$.calibration_data <- named_cals
        if (!is.null(h)) {
            data$.calibration_data <- purrr::map(data$.calibration_data, match_data_dates)
            data$.calibration_data <- fill_short_indexes(data$.model, data$.calibration_data, actual_data)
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
    error_class     <- attr(ret_1, "error_class")
    attr(ret_1, "error_class") <- NULL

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
            rlang::abort(c("All models failed to forecast.", error_lines), class = error_class)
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

    # Not with an empty table: bind_rows() then fills the columns with missing
    # values, which fails for a yearmon or yearqtr index
    ret <- if (nrow(data) > 1) dplyr::bind_rows(ret_1, ret_2) else ret_1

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

    if (all(c(".type", ".calibration_data") %in% names(object))) {
        replaced <- is_replaced_model(object)
        warn_outcome_scales(
            object$.model[!replaced], object$.model_id[!replaced], object$.calibration_data[!replaced],
            result = paste0(
                "The forecasts of these models are on different scales",
                if (!is.null(actual_data)) paste0(", and the actual rows are on the scale of model ", data$.model_id[actual_model_row]),
                "."
            )
        )
    }

    # ADD CONF INTERVALS ----
    ci_id_col <- NULL
    if (!is.null(conf_interval)) {

        if (conf_by_id) {

            # Find the id column by name in the first calibrated model
            id_col <- find_calibration_id(data_calibration$.calibration_data)

            # An id named like a forecast column has another name in the forecast
            # rows: use that one for the calibration data as well
            if (!is.null(id_col)) {
                source_data <- new_data %||% purrr::detect(data$.calibration_data, is.data.frame)
                kept_id     <- kept_column_name(id_col, kept_data_taken(source_data, actual_data))
                if (kept_id != id_col) {
                    data_calibration$.calibration_data <- purrr::map(data_calibration$.calibration_data, function(cal) {
                        if (is.data.frame(cal)) names(cal)[names(cal) == id_col] <- kept_id
                        cal
                    })
                    id_col <- kept_id
                }
            }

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
            n_pred <- table(refit_key_string(pred_i[[id_col]]))
            n_cal  <- table(refit_key_string(cal[[id_col]]))[names(n_pred)]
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

    # Data can have several date columns: the calibration data starts with the
    # one that the model uses
    idx_name  <- names(calibration_data)[1]
    last_date <- function(x) {
        idx <- if (idx_name %in% names(x)) x[[idx_name]] else {
            tryCatch(timetk::tk_index(x), error = function(e) NULL)
        }
        if (length(idx) == 0 || all(is.na(idx))) NULL else max(idx, na.rm = TRUE)
    }

    calib_end <- if (is.data.frame(calibration_data)) last_date(calibration_data) else NULL
    if (is.null(calib_end)) return(invisible(NULL))

    ends <- list(
        "`actual_data`"  = if (is.data.frame(actual_data)) last_date(actual_data) else NULL,
        "The refit data" = if (length(refit_range) == 2) refit_range[2] else NULL
    )
    later <- purrr::map_lgl(ends, function(x) {
        if (is.null(x)) return(FALSE)
        dates <- comparable_dates(x, calib_end)
        same_date_type(dates[[1]], dates[[2]]) && isTRUE(dates[[1]] > dates[[2]])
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
        # ifelse() would take the codes of a factor
        if (is.factor(x$.model_desc)) x$.model_desc <- as.character(x$.model_desc)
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

    # Keep the errors so fc_forecast() can report them
    failed      <- purrr::map_lgl(results, function(r) !is.null(r$error))
    error_class <- intersect("fc_skip_values_misapplied", unlist(purrr::map(results[failed], function(r) class(r$error))))
    errors <- tibble::tibble(
        .model_id   = data$.model_id[failed],
        .model_desc = data$.model_desc[failed],
        .error_desc = purrr::map_chr(results[failed], function(r) {
            msg <- cli::ansi_strip(conditionMessage(r$error))
            gsub("\\s*\n\\s*", " ", msg)
        })
    )

    # A failed model gets no row next to the forecasts of others: it has no
    # index, and vctrs cannot make a missing yearmon or yearqtr
    if (any(failed) && !all(failed)) {
        data    <- data[!failed, ]
        results <- results[!failed]
    }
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

    attr(ret, "forecast_errors") <- errors
    if (length(error_class) > 0) attr(ret, "error_class") <- error_class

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
    warn_no_interval_data(used_calibration, conf_method)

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
        calibration_tbl[[id_col]] <- refit_key_string(calibration_tbl[[id_col]])
        data[[id_col]]            <- refit_key_string(data[[id_col]])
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

    warn_no_interval_data(
        data_calibration[data_calibration$.model_id %in% pred_groups$.model_id, ], conf_method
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
        ids   <- unique(refit_key_string(keys[[id_col]][no_set]))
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

# Warn about calibrated models that cannot get intervals: those without calibration
# rows, and with intervals by horizon those calibrated on one test set, in a table
# where other models were calibrated on resamples. A failed calibration has its
# own warning.
warn_no_interval_data <- function(data_calibration, conf_method) {

    cals      <- data_calibration$.calibration_data
    n_rows    <- purrr::map_int(cals, function(cal) if (is.data.frame(cal)) nrow(cal) else NA_integer_)
    empty     <- !is.na(n_rows) & n_rows == 0
    one_set   <- conf_method == "normal_by_horizon" & !is.na(n_rows) & n_rows > 0 &
        !purrr::map_lgl(cals, is_resampled_calibration)
    model_ids <- function(which) paste("model", data_calibration$.model_id[which], collapse = ", ")

    if (any(empty)) {
        rlang::warn(c(
            paste0("The calibration data has no rows, so intervals are NA for: ", model_ids(empty), "."),
            i = "Give `fc_calibrate()` a test set with rows."
        ), class = "fc_no_interval_data")
    }
    if (any(one_set)) {
        rlang::warn(c(
            paste0("`conf_method = \"normal_by_horizon\"` needs resamples, so intervals are NA for models calibrated on one test set: ", model_ids(one_set), "."),
            i = "Calibrate all models on resamples, or use another `conf_method`."
        ), class = "fc_no_interval_data")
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

# The date column of `data` that a model uses. Data can have several, such as
# the date a row was loaded. The first date column when the model does not tell. For a
# model with a named date, see named_index_name().
model_index_name <- function(object, data) {
    if (!is.null(named_date(object))) return(named_index_name(object, data))
    idx_cols <- timetk::tk_get_timeseries_variables(data)
    if (length(idx_cols) <= 1) return(idx_cols[1])
    c(model_date_columns(object, idx_cols), idx_cols)[1]
}

# Same, for the models of a table: the first one with a named date, or else the first one
# that tells
table_index_name <- function(models, data) {
    named <- purrr::detect(models, function(object) !is.null(named_date(object)))
    if (!is.null(named)) return(named_index_name(named, data))
    idx_cols <- timetk::tk_get_timeseries_variables(data)
    if (length(idx_cols) <= 1) return(idx_cols[1])
    for (object in models) {
        used <- model_date_columns(object, idx_cols)
        if (length(used) > 0) return(used[1])
    }
    idx_cols[1]
}

table_index <- function(models, data) {
    data <- posixlt_to_posixct(data)
    name <- table_index_name(models, data)
    if (is.na(name)) return(timetk::tk_index(data))
    if (name %in% date_columns(data)) return(data[[name]])
    # A date that a recipe builds from other columns, such as text
    model_seen_dates(purrr::detect(models, function(object) !is.null(named_date(object))), data, name)$shown
}

# Those of the date columns `idx_cols` that a model uses: an fcflow model stores
# the name of its own, and others name them in their predictors
model_date_columns <- function(object, idx_cols) {

    used <- character()
    if (is.null(object)) return(used)

    # Recursive models store the one that orders their rows
    if (inherits(object, c("recursive", "recursive_panel"))) {
        spec <- if (inherits(object, "workflow")) object$fit$fit$spec else object$spec
        used <- c(used, spec$index_col)
    }
    if (is_fc_model(object)) {
        fit_obj <- if (inherits(object, "workflow")) object$fit$fit else object
        used <- c(used, names(fit_obj$fit$data)[1])
    }
    if (inherits(object, "workflow")) {
        mld   <- get_workflow_mold(object)
        dates <- timetk::tk_get_timeseries_variables(mld$predictors)
        # A recipe can give the date another name
        used  <- c(
            used,
            stats::na.omit(date_origins(dates, mld$blueprint))[1],
            dates,
            names(mld$blueprint$ptypes$predictors)
        )
    } else if (is.list(object$preproc)) {
        # The formula interface keeps the formula in the fit only
        form <- find_formula(object$preproc) %||% find_formula(object$fit)
        if (rlang::is_formula(form)) used <- c(used, formula_predictors(form))
    }
    intersect(used, idx_cols)
}

# Variables in the predictors of a formula, without those it subtracts. A `.` that
# is still in the formula cannot be expanded here.
formula_predictors <- function(form) {
    labels <- tryCatch(attr(stats::terms(form), "term.labels"), error = function(e) NULL)
    if (length(labels) == 0) return(all.vars(rlang::f_rhs(form)))
    # The variables of the formula hold those of offsets as well
    vars    <- attr(stats::terms(form), "variables")
    offsets <- as.list(vars)[-1][attr(stats::terms(form), "offset")]
    unique(c(unlist(lapply(labels, function(x) all.vars(str2lang(x)))), unlist(lapply(offsets, all.vars))))
}

# `data` with the date column of the table before the others, for the models that do
# not tell which one is theirs: they take the first one
table_index_first <- function(models, data) {
    if (!is.data.frame(data)) return(data)
    idx_cols <- timetk::tk_get_timeseries_variables(data)
    if (length(idx_cols) <= 1) return(data)
    name <- table_index_name(models, data)
    if (name == idx_cols[1] || !name %in% idx_cols) return(data)
    others <- setdiff(names(data), name)
    data[append(others, name, match(idx_cols[1], others) - 1)]
}

model_index <- function(object, data) {
    name <- model_index_name(object, data)
    if (is.na(name)) timetk::tk_index(data) else data[[name]]
}

# The dates of `data` that the model itself uses, whatever `date_var` names. They tell
# which rows are training rows, and the order of the rows.
model_own_index <- function(object, data) model_index(without_named_date(object), data)

# COMPARING DATES ----

# TRUE when two indexes can be compared: both dates, both date-times, or both of
# the same other class
same_date_type <- function(x, y) {
    (inherits(x, "Date") && inherits(y, "Date")) ||
        (inherits(x, "POSIXct") && inherits(y, "POSIXct")) ||
        identical(class(x), class(y))
}

# Two indexes in a form in which they can be compared. The same data can have
# dates in one table and date-times in another, such as after reading a file.
# R compares them as days with seconds or, with `%in%`, never finds a match. The
# date-times of such a pair become dates. Other pairs are returned as they are.
# A recipe or a model made with POSIXlt dates gives these back.
comparable_dates <- function(x, y) {
    x <- posixlt_to_posixct(x)
    y <- posixlt_to_posixct(y)
    if (inherits(x, "Date") && inherits(y, "POSIXct")) y <- times_as_dates(y)
    if (inherits(y, "Date") && inherits(x, "POSIXct")) x <- times_as_dates(x)
    list(x, y)
}

# match() for indexes. R matches dates as text, which leaves out the fraction.
match_dates <- function(x, table) {
    dates <- comparable_dates(x, table)
    if (inherits(dates[[1]], "Date") && inherits(dates[[2]], "Date")) dates <- lapply(dates, as.numeric)
    match(dates[[1]], dates[[2]])
}

# The time zone in which the date-times `x` are days. as.POSIXct(<Date>) gives the
# start of the day in UTC, which can show as another time: date-times that all start
# a day in UTC, and not all in their own time zone, are days in UTC.
day_time_zone <- function(x) {
    own <- attr(x, "tzone")[1] %||% ""
    if (all(is_day_start(x, own), na.rm = TRUE)) return(own)
    if (all(as.numeric(x) %% 86400 == 0, na.rm = TRUE)) "UTC" else own
}

# On some days the clocks skip midnight, so that the day starts at 01:00
is_day_start <- function(x, tz) {
    as.Date(as.POSIXlt(x - 1, tz = tz)) < as.Date(as.POSIXlt(x, tz = tz))
}

# Date-times as dates: the start of a day becomes that date, and a later time a
# date with a fraction, which equals no whole date
times_as_dates <- function(x) {
    tz      <- day_time_zone(x)
    time    <- as.POSIXlt(x, tz = tz)
    seconds <- time$hour * 3600 + time$min * 60 + time$sec
    as.Date(time) + ifelse(is_day_start(x, tz), 0, seconds / 86400)
}

# `x` with the type of `like`, for dates to add to those of `like`. NULL when
# one of them has times that dates cannot hold, or the types cannot be compared.
dates_like <- function(x, like) {
    if (same_date_type(x, like)) return(x)
    is_whole <- function(x) all(as.numeric(times_as_dates(x)) %% 1 == 0, na.rm = TRUE)
    if (inherits(x, "POSIXct") && inherits(like, "Date")) {
        return(if (is_whole(x)) times_as_dates(x))
    }
    if (!inherits(x, "Date") || !inherits(like, "POSIXct") || !is_whole(like)) return(NULL)
    noon <- as.POSIXct(paste(x, "12:00:00"), tz = day_time_zone(like), format = "%Y-%m-%d %H:%M:%S")
    out  <- lubridate::floor_date(noon, "day")
    attr(out, "tzone") <- attr(like, "tzone")
    out
}

# New data for `h`: the calibration data of a model, or else `actual_data`,
# extended `h` periods.
extend_by_h <- function(object, calibration_data, actual_data, h, ...) {

    if (is.data.frame(calibration_data)) {
        name <- "'.calibration_data'"
        data <- fill_short_index(object, calibration_data, actual_data)
    } else if (is.data.frame(actual_data)) {
        name <- "'actual_data'"
        data <- actual_data
        # future_frame() extends the first date column
        idx_cols <- timetk::tk_get_timeseries_variables(data)
        is_named <- !is.null(named_date(object))
        if (is_named || (length(idx_cols) > 1 && !dplyr::is_grouped_df(data))) {
            index_name <- model_index_name(object, data)
            if (is_named && !index_name %in% idx_cols) abort_no_dates_to_extend(index_name)
            data <- data[setdiff(names(data), setdiff(idx_cols, index_name))]
        }
    } else {
        rlang::abort("Forecast requires 'new_data', '.calibration_data', or 'actual_data'.")
    }

    if (nrow(data) == 1) {
        rlang::abort(c(
            paste0("Attempt to extend ", name, " into the future using 'h' has failed."),
            x = "It has one date, which does not show the frequency of the series.",
            i = "Supply `actual_data` with earlier rows, or use `new_data` instead of `h`."
        ))
    }

    extend_named(data, name, h, ...)
}

# future_frame_h() with an error that names the `data`
extend_named <- function(data, name, h, ...) {
    tryCatch(
        future_frame_h(data, h, ...),
        error = function(e) {
            rlang::abort(
                paste0("Attempt to extend ", name, " into the future using 'h' has failed."),
                class = intersect(class(e), "fc_skip_values_misapplied"), parent = e
            )
        }
    )
}

# Calibration data holds the dates after the recipe. When the recipe changed them, such as
# from UTC to local time, this keeps those of the data too, for `h` to extend: see
# extend_data_dates(). `dates` are in the order of the sorted dates `seen` of the rows.
keep_data_dates <- function(object, cal, data) {

    if (!is.null(named_date(object))) return(keep_named_dates(object, cal, data))
    if (!inherits(stored_blueprint(object), "recipe_blueprint") || nrow(cal) != nrow(data)) return(cal)
    name <- model_index_name(object, data)
    if (is.na(name)) return(cal)
    dates <- sort(data[[name]])
    seen  <- sort(cal[[1]])
    if (length(dates) != nrow(cal) || length(seen) != nrow(cal) || anyDuplicated(dates)) return(cal)
    if (same_date_type(dates, seen) && all(dates == seen)) return(cal)

    attr(cal, "fc_data_dates") <- list(
        name = name, dates = dates, seen = seen, earlier = earlier_data_dates(object, name, dates, seen)
    )
    cal
}

# A few dates do not show the frequency, so earlier ones of the training data are added.
# The data of the recipe has them. It can be empty, and then the dates that the model was
# fitted on, which are those after the recipe, show the steps.
earlier_data_dates <- function(object, name, dates, seen) {

    train <- posixlt_to_posixct(recipe_template(object)[[name]])
    if (length(train) == 0 || !same_date_type(train, dates)) {
        predictors <- get_workflow_mold(object)$predictors
        shown      <- row_date_name(predictors)
        if (is.na(shown)) return(NULL)
        shown <- comparable_dates(predictors[[shown]], seen)
        if (!same_date_type(shown[[1]], shown[[2]])) return(NULL)
        steps <- as.numeric(shown[[1]]) - as.numeric(shown[[2]])[1]
        if (inherits(shown[[1]], "Date") && inherits(dates, "POSIXct")) steps <- steps * 86400
        if (inherits(shown[[1]], "POSIXct") && inherits(dates, "Date")) steps <- round(steps / 86400)
        train <- dates[1] + steps
    }
    utils::tail(sort(unique(train[train < dates[1]])), 10)
}

# `cal` with the dates of the data for the rows that it still has. None when it has others.
match_data_dates <- function(cal) {
    if (!is.data.frame(cal)) return(cal)
    stored <- attr(cal, "fc_data_dates", exact = TRUE)
    if (is.null(stored)) return(cal)
    rows <- sort(cal[[1]])
    if (identical(rows, stored$seen)) return(cal)
    kept <- if (same_date_type(rows, stored$seen) && all(rows %in% stored$seen)) stored$seen %in% rows
    stored$seen  <- stored$seen[kept]
    stored$dates <- stored$dates[kept]
    attr(cal, "fc_data_dates") <- if (any(kept)) stored
    cal
}

# `future` continues the dates of the calibration data, which went through the recipe. The
# recipe gets them as well, and would then change them twice, or stop. This gives the dates
# that continue those of the data instead (`stored`, from keep_data_dates()). NULL when the
# recipe keeps the dates of `future`, such as the first of a month, or when the dates of
# the data do not lead to later ones.
extend_data_dates <- function(future, stored, blueprint, h, ...) {
    if (same_dates(dates_after_recipe(future, blueprint), future[[1]])) return(NULL)
    given <- tryCatch(future_frame_h(known_data_dates(stored), h, ...), error = function(e) NULL)
    if (continues_dates(dates_after_recipe(given, blueprint), stored)) given
}

known_data_dates <- function(stored) {
    # c() keeps the time zone of the first dates only
    index <- c(utils::tail(stored$earlier, max(0, 10 - length(stored$dates))), stored$dates)
    attr(index, "tzone") <- attr(stored$dates, "tzone")
    tibble::tibble(!!stored$name := index)
}

# The sorted dates that the recipe makes of those of `data`, or NULL
dates_after_recipe <- function(data, blueprint) {
    if (is.null(data)) return(NULL)
    data[setdiff(names(blueprint$ptypes$outcomes), names(data))] <- 1000
    predictors <- forge_again(data, blueprint)$predictors
    name       <- if (is.data.frame(predictors)) row_date_name(predictors) else NA
    dates      <- if (!is.na(name)) posixlt_to_posixct(predictors[[name]])
    if (length(dates) > 0 && !anyNA(dates)) sort(dates)
}

same_dates <- function(x, y) {
    pair <- comparable_dates(x, y)
    length(x) == length(y) && all(pair[[1]] == pair[[2]])
}

continues_dates <- function(dates, stored) {
    pair <- comparable_dates(dates, max(stored$seen))
    length(dates) > 0 && pair[[1]][1] > pair[[2]]
}

# The new data for `h` when `dots` has `.skip_values` or `.insert_values`, which are dates of
# the data, and the recipe changes these. `extend` extends the calibration data, which has the
# dates after the recipe. When the recipe keeps such dates, they are extended as without the
# two arguments, but the values go through the recipe first. Otherwise the dates of the data
# are extended. `continues` tells which of the two `data` has. The dates of the data also
# show whether the values were understood. When they were not, it warns or stops.
extend_edited_dates <- function(extend, stored, blueprint, h, dots) {

    from_cal  <- function(dots, n = h) rlang::inject(extend(n, !!!dots))
    from_data <- function(dots, n = h) {
        rlang::inject(extend_named(known_data_dates(stored), "'.calibration_data'", n, !!!dots))
    }
    shown     <- function(data) dates_after_recipe(data, blueprint)
    # NULL when the values were not applied, or not at their moments. The chosen dates are
    # made again, to give their warnings.
    attempt   <- function(expr) {
        suppressWarnings(tryCatch(expr, error = function(e) NULL, fc_skip_values_unclear = function(w) NULL))
    }
    unedited <- without_skips_or_inserts(dots)
    plain    <- attempt(from_cal(unedited))
    regular  <- shown(plain)

    if (!is.null(regular) && same_dates(regular, plain[[1]])) {

        given <- shown(attempt(from_data(dots)))
        if (!continues_dates(given, stored)) given <- NULL

        # The regular dates of the data and of the calibration, also those after skipped ones
        longer <- if (is.numeric(h)) h + length(dots$.skip_values) else h
        later  <- attempt(from_data(unedited, longer))
        known  <- c(stored$dates, later[[1]])
        attr(known, "tzone") <- attr(stored$dates, "tzone")
        others <- c(stored$seen, attempt(from_cal(unedited, longer))[[1]])
        made   <- shown(tibble::tibble(!!stored$name := known))
        values <- dots
        edits  <- c(".skip_values", ".insert_values")
        for (name in intersect(edits, names(dots))) {
            values[[name]] <- values_after_recipe(dots[[name]], known, others, made, stored$name, blueprint)
        }
        applied <- shown(attempt(from_cal(values)))

        # A text horizon can end earlier for the dates of the data than for those after the
        # recipe, or later. Only the dates that both can have are compared.
        in_both <- identity
        if (is.character(h)) {
            last    <- list(max(regular), max(shown(later) %||% regular))
            in_both <- function(x) {
                for (end in last) x <- x[do.call("<=", comparable_dates(x, end))]
                x
            }
        }
        agree <- function(x, y) same_dates(in_both(x), in_both(y))

        if (!is.null(applied)) {
            # The values can also be dates after the recipe, such as those of an earlier forecast
            unclear <- if (!is.null(given)) {
                !agree(given, applied)
            } else {
                !same_dates(applied, regular) &&
                    any(vapply(dots[names(dots) %in% edits], fit_after_recipe, NA, known, others, made))
            }
            data <- from_cal(values)
            if (unclear) warn_edits_after_recipe()
            return(list(data = data, continues = TRUE))
        }
        # Nothing to skip or to insert: the values change no dates of the data, or are outside
        # the horizon, and are no dates after the recipe either. timetk could still read
        # them as other dates, or warn about their class.
        ahead <- if (is.numeric(h)) utils::head(later[[1]], h) else later[[1]]
        idle  <- function(x) {
            all(is.na(x)) || (!fit_after_recipe(x, known, others, made, unread = TRUE) &&
                (same_dates(given, regular) || outside_dates(x, stored$dates, ahead)))
        }
        if (same_dates(utils::head(shown(later), length(ahead)), regular) &&
            all(vapply(dots[names(dots) %in% edits], idle, NA))) {
            return(list(data = from_cal(unedited), continues = TRUE))
        }
        if (!is.null(given) && agree(given, regular)) {
            # The values are no future dates of the data. They can still be read as others of the
            # calibration, which warns or stops. Other errors do not matter, such as for values
            # of another class than the dates after the recipe: the data show the dates.
            data <- tryCatch(from_cal(values), error = function(e) {
                if (inherits(e, "fc_skip_values_misapplied")) rlang::cnd_signal(e)
            })
            if (!is.null(data)) return(list(data = data, continues = TRUE))
        }
    }

    data <- from_data(dots)
    if (nrow(data) > 0 && !continues_dates(shown(data), stored)) {
        rlang::abort(c(
            "`.skip_values` and `.insert_values` cannot be applied, because the recipe changes the dates in a way that `h` cannot continue.",
            i = "Use `new_data` with the dates that you want, instead of `h`."
        ), class = "fc_skip_values_misapplied")
    }
    list(data = data, continues = FALSE)
}

# The skipped or inserted dates `x` as the recipe gives them. `known` are the regular dates of
# the data, in the column `name`, `made` what the recipe makes of each, and `others` all
# dates after the recipe. A day stands for the date of the data on that day. A value that is not a regular date stays as it is when the
# recipe would make it one: a holiday is not the first day of its week. So do values that
# the recipe cannot read, such as months.
values_after_recipe <- function(x, known, others, made, name, blueprint) {
    dates <- edited_values(x)
    if (is.null(dates)) return(x)

    after <- function(dates) dates_after_recipe(tibble::tibble(!!name := dates), blueprint)
    at    <- match_data_days(dates, known, others, made)
    given <- dates[is.na(at)]
    out   <- list(if (!all(is.na(at))) after(known[at[!is.na(at)]]), if (length(given) > 0) after(given))
    if (length(out[[1]]) + length(out[[2]]) != length(dates)) return(x)

    stays <- !is.na(match_dates(out[[2]], others))
    if (any(stays)) {
        if (!same_date_type(given, out[[2]])) return(x)
        out[[2]][stays] <- given[stays]
    }
    if (is.null(out[[1]])) out[[2]] else if (is.null(out[[2]])) out[[1]] else c(out[[1]], out[[2]])
}

# The sorted dates among the skipped or inserted values `x`. NULL when they are not dates.
edited_values <- function(x) {
    dates <- posixlt_to_posixct(x)
    dates <- sort(unique(dates[!is.na(dates)]))
    if (is.character(dates) && all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", dates))) {
        dates <- as.Date(dates, format = "%Y-%m-%d")
    }
    if (length(dates) > 0 && !anyNA(dates) && inherits(dates, c("Date", "POSIXct"))) dates
}

# match() for these values, where a day also stands for the only date-time on that day
match_edited <- function(dates, known) {
    days <- inherits(dates, "Date") && inherits(known, "POSIXct") && !anyDuplicated(clock_day(known))
    if (days) match(dates, clock_day(known)) else match_dates(dates, known)
}

# match_edited() with the dates of the data. A day can also be the day after the recipe of
# another date: 15:00 UTC on the 20th is the 21st in Tokyo, and the 20th there is the date
# before it. Such a day is no match, so that it stays the day that the forecast shows.
match_data_days <- function(dates, known, others, made) {
    at <- match_edited(dates, known)
    if (!inherits(dates, "Date") || !inherits(known, "POSIXct") || length(made) != length(known)) return(at)
    at[!is.na(match_edited(dates, others)) & clock_day(made)[at] != dates] <- NA
    at
}

# TRUE when one of the values `x` is a date after the recipe, but not one of the data, and
# `unread` when they are not dates
fit_after_recipe <- function(x, known, others, made, unread = FALSE) {
    dates <- edited_values(x)
    if (is.null(dates)) return(unread)
    any(is.na(match_data_days(dates, known, others, made)) & !is.na(match_edited(dates, others)))
}

# TRUE when all values `x` are before or after the future dates `ahead` of the data with the
# dates `known`, both as moments and by their clock time
outside_dates <- function(x, known, ahead) {
    dates <- edited_values(x)
    if (is.null(dates) || length(ahead) == 0) return(FALSE)
    last <- max(known)
    end  <- max(ahead)
    if (inherits(dates, "Date") && inherits(last, "POSIXct")) {
        # The last day can have more times
        last <- clock_day(last) - (clock_day(ahead[1]) == clock_day(last))
        end  <- clock_day(end)
    }
    if (!same_date_type(dates, last)) return(FALSE)
    clock <- if (inherits(dates, "POSIXct")) lubridate::force_tz(dates, attr(last, "tzone")[1] %||% "") else dates
    all((dates <= last | dates > end) & (clock <= last | clock > end), !is.na(clock))
}

warn_edits_after_recipe <- function() {
    rlang::warn(c(
        "`.skip_values` or `.insert_values` were compared with the dates after the recipe, and stand for other dates in the data, or for none.",
        i = "Check the dates of the forecast. To avoid this, give dates that the data has or would have, in the same class and time zone, or use `new_data`."
    ), class = "fc_skip_values_unclear")
}

# A recipe can give the dates of the data another day by their time zone: 15:00 UTC is the
# next day in Tokyo. A day in `dots`, a value without a time, was then used as one of the
# data. This warns when a skipped day is that of one date in the data and, after the recipe,
# of another, and when an inserted day is not in the forecast. `new_data` has the future
# dates, `known` those before them, and `extend` makes the dates for a horizon.
warn_days_moved <- function(new_data, known, extend, blueprint, h, dots) {
    days_of <- function(name) {
        dates <- edited_values(dots[[name]])
        if (inherits(dates, "Date")) dates
    }
    skipped <- days_of(".skip_values")
    added   <- days_of(".insert_values")
    name    <- timetk::tk_get_timeseries_variables(new_data)[1]
    if (length(skipped) + length(added) == 0 || is.na(name) || !inherits(new_data[[name]], "POSIXct")) return(invisible())

    data  <- clock_day(sort(new_data[[name]]))
    shown <- dates_after_recipe(new_data, blueprint)
    if (length(data) == 0 || anyDuplicated(data) || length(shown) != length(data)) return(invisible())
    shown <- clock_day(shown)
    if (all(shown == data) || any(abs(shown - data) > 1)) return(invisible())

    unclear <- any(added > shown[1] & added < max(shown) & !added %in% shown)
    if (length(skipped) > 0 && !unclear) {
        # The last known date and the future ones without these values
        longer <- if (is.numeric(h)) h + length(dots$.skip_values) else h
        plain  <- suppressWarnings(tryCatch(
            rlang::inject(extend(longer, !!!without_skips_or_inserts(dots)))[[name]],
            error = function(e) NULL
        ))
        last <- if (inherits(known, "POSIXct")) max(known, na.rm = TRUE)
        all_dates <- c(last, sort(plain))
        attr(all_dates, "tzone") <- attr(new_data[[name]], "tzone")
        after <- dates_after_recipe(tibble::tibble(!!name := all_dates), blueprint)
        if (length(plain) > 0 && length(after) == length(all_dates)) {
            unclear <- skips_moved_day(skipped, clock_day(all_dates), clock_day(after), length(last), max(data))
        }
    }
    if (unclear) {
        rlang::warn(c(
            "A day in `.skip_values` or `.insert_values` was used as a day of the data, before the recipe. The recipe gives that date another day.",
            i = "Check the dates of the forecast. To avoid this, use a `Date` column for days."
        ), class = "fc_skip_values_unclear")
    }
}

# TRUE when one of the days `skipped` is that of one row in `before` and of another in `after`,
# the days of the same rows before and after the recipe, and one of the two is a future date
# up to the day `end`. The first `past` rows are known dates. With steps of a month or
# longer, a day stands for its month, unless it is a day of `before`.
skips_moved_day <- function(skipped, before, after, past, end) {
    month  <- function(days) format(days, "%Y-%m")
    used   <- match(skipped, before)
    asked  <- match(skipped, after)
    if (length(before) > 1 && all(diff(before) >= 28)) {
        by_month <- is.na(used) & is.na(asked)
        used     <- match(month(skipped), month(before))
        asked[by_month] <- match(month(skipped), month(after))[by_month]
        # The month is right when the date stays in it
        same     <- by_month & !is.na(used) & month(after)[used] == month(skipped)
        asked[same] <- used[same]
    }
    future <- function(row) !is.na(row) & row > past & before[row] <= end
    any(!is.na(asked) & (is.na(used) | used != asked) & (future(used) | future(asked)))
}

# A test set of a few dates does not show the frequency of the series: a Friday
# and a Monday look like steps of three days. Earlier dates of the training or
# actual data fill it up to 10 dates, as origin_dates() does for resamples.
fill_short_index <- function(object, calibration_data, actual_data) {

    if (dplyr::is_grouped_df(calibration_data) || nrow(calibration_data) >= 10) return(calibration_data)

    idx <- posixlt_to_posixct(calibration_data[[1]])
    if (length(idx) == 0 || anyNA(idx)) return(calibration_data)

    fit_obj <- if (inherits(object, "workflow")) object$fit$fit else object
    named   <- if (!is.null(named_date(object))) names(calibration_data)[1]
    sources <- if (!is.null(named)) {
        named_date_sources(object, calibration_data, named, actual_data)
    } else list(
        if (is_fc_model(object)) fit_obj$fit$data,
        if (inherits(object, "workflow")) get_workflow_mold(object)$predictors,
        actual_data
    )
    for (data in sources) {
        if (!is.data.frame(data)) next
        data <- posixlt_to_posixct(data)
        name <- if (is.null(named)) model_index_name(object, data) else intersect(named, date_columns(data))[1]
        known <- if (!is.na(name)) dates_like(data[[name]], idx)
        if (is.null(known)) next
        earlier <- sort(unique(known[known < min(idx)]))
        if (length(earlier) == 0) next
        dates <- c(utils::tail(earlier, 10 - length(idx)), idx)
        # c() keeps the time zone of the first dates only
        attr(dates, "tzone") <- attr(idx, "tzone")
        return(tibble::tibble(!!names(calibration_data)[1] := dates))
    }
    calibration_data
}

# fill_short_index() for the models of a table. A model that stores no dates,
# such as a linear regression, gets those of a model with the same test dates, so
# that `h` gives all models the same future dates.
fill_short_indexes <- function(models, calibration_data, actual_data) {

    filled <- purrr::map2(models, calibration_data, function(object, cal) {
        if (is.data.frame(cal) && !is.null(object)) fill_short_index(object, cal, actual_data) else cal
    })
    sizes  <- function(x) purrr::map_int(x, function(cal) if (is.data.frame(cal)) nrow(cal) else 0L)
    longer <- sizes(filled) > sizes(calibration_data)

    for (i in which(!longer & sizes(calibration_data) > 0)) {
        for (j in which(longer)) {
            if (!identical(calibration_data[[i]][[1]], calibration_data[[j]][[1]])) next
            filled[[i]] <- stats::setNames(filled[[j]], names(calibration_data[[i]])[1])
            break
        }
    }
    for (i in which(sizes(calibration_data) > 0)) {
        attr(filled[[i]], "fc_data_dates") <- attr(calibration_data[[i]], "fc_data_dates", exact = TRUE)
    }
    filled
}

# timetk::future_frame() guesses the step of the dates. For some series it gives
# wrong dates without a warning: it continues dates every two months with every
# three, repeats one date for steps of two weeks, and moves the ends of quarters by
# a month. Dates with an exact step, also when some of them are missing, are counted
# here instead.
#
# It also counts in local clock time. When clocks go forward it
# gives NA for the hour that does not exist, and when they go back it leaves out
# the hour that occurs twice. A series with a fixed step within the day
# is counted in elapsed time instead.
#
# With `h`, the horizon, it stops or warns when `.skip_values` and `.insert_values` were
# not applied.
repair_future_dates <- function(data, value, ..., h = NULL) {

    name <- timetk::tk_get_timeseries_variables(data)[1]
    if (is.na(name) || !inherits(data[[name]], c("Date", "POSIXct")) || !name %in% names(value)) return(value)

    groups <- dplyr::group_vars(data)
    known  <- dplyr::ungroup(data)
    series <- unique(known[groups])
    rows   <- vctrs::vec_match(dplyr::ungroup(value)[groups], series)
    known  <- split(known[[name]], vctrs::vec_match(known[groups], series))
    dates  <- value[[name]]
    status <- character()
    for (key in names(known)) {
        at          <- which(rows == as.integer(key))
        fixed       <- series_future_dates(known[[key]], dates[at], list(...), h)
        dates[at]   <- fixed$dates
        status[key] <- fixed$status
    }
    report_future_dates(status)
    value[[name]] <- dates

    if (inherits(dates, "POSIXct") && anyNA(dates)) warn_missing_future_dates()
    value
}

# The dates `future` that timetk gives for a series with the dates `idx`, corrected.
# `dots` is a list of the other arguments that timetk got. The status is "median"
# when the dates have no exact step and timetk's are not valid, so that they are
# counted with the median step, and "invalid" when they cannot be corrected. With the
# horizon `h`, it is "misapplied" when the dates are not the ones that were asked for,
# and "unclear" when that depends on how the values are read: see edits_status().
series_future_dates <- function(idx, future, dots = list(), h = NULL) {

    known <- idx
    idx   <- sort(unique(idx))
    out <- function(dates, status = "ok") list(dates = dates, status = status)
    edited <- skips_or_inserts(dots)
    if (length(idx) < 2 || (length(future) == 0 && !edited)) return(out(future))

    # timetk uses the .inspect_* arguments for daily data only
    typical <- stats::median(diff(as.numeric(idx))) / if (inherits(idx, "Date")) 1 else 86400
    dots    <- dots[!vapply(dots, is.null, logical(1))]
    counted <- length(dots) == 0 ||
        (typical != 1 && all(names(dots) %in% c(".inspect_weekdays", ".inspect_months")))

    # No date can be left when timetk repeats one that is skipped
    missed  <- if (edited) dates_timetk_misses(idx, if (length(future) == 0) 10 else length(future), dots)
    if (is.null(missed)) {
        future   <- exact_future_dates(idx, future, counted)
    } else if (is.null(missed$dates)) {
        return(out(future, "invalid"))
    } else {
        future[] <- edit_dates(missed$dates, idx, dots)[seq_along(future)]
    }

    # Future dates never repeat, and are later than those of the series
    given <- future[!is.na(future)]
    if (!anyDuplicated(given) && all(given > idx[length(idx)])) {
        return(out(future, if (edited && !is.null(h)) edits_status(known, future, missed$dates, dots, h) else "ok"))
    }
    if (!counted) return(out(future, "invalid"))

    last <- idx[length(idx)]
    if (inherits(idx, "Date")) return(out(last + max(1, round(typical)) * seq_along(future), "median"))
    if (is_daily_or_longer(idx)) {
        days <- clock_day(last) + max(1, round(typical)) * seq_along(future)
        return(out(at_clock_time(days, idx, future), "median"))
    }
    future[] <- last + typical * 86400 * seq_along(future)
    out(future, "median")
}

skips_or_inserts <- function(dots) !is.null(dots$.skip_values) || !is.null(dots$.insert_values)

# NULL when timetk continues the dates `idx` well for `n` rows, so that its dates are
# also right with `.skip_values` and `.insert_values`. Otherwise a list with the exact
# `dates`, before any are skipped, or an empty list when timetk repeats dates.
dates_timetk_misses <- function(idx, n, dots) {
    idx <- sort(unique(idx))
    if (length(idx) < 2) return(NULL)
    n      <- n + length(dots$.skip_values)
    timetk <- suppressWarnings(suppressMessages(timetk::tk_make_future_timeseries(idx, length_out = n)))
    fixed  <- series_future_dates(idx, timetk)
    if (fixed$status != "ok" || anyDuplicated(timetk[!is.na(timetk)])) return(list())
    if (!identical(as.numeric(fixed$dates), as.numeric(exact_future_dates(idx, timetk, counted = FALSE)))) fixed["dates"]
}

# How timetk is asked for the future dates of the series `idx`: the horizon `h`, and
# `plain`, which is TRUE when it gets no `.skip_values` and `.insert_values`. It then
# gives the right number of rows, and series_future_dates() uses these arguments.
timetk_request <- function(idx, h, dots) {
    h     <- exact_horizon(idx, h, dots)
    plain <- skips_or_inserts(dots) && inherits(idx, c("Date", "POSIXct")) && is.numeric(h) && isTRUE(h >= 1) &&
        !is.null(dates_timetk_misses(idx, h, dots)$dates)
    list(h = h, plain = plain)
}

without_skips_or_inserts <- function(dots) dots[!names(dots) %in% c(".skip_values", ".insert_values")]

# The future dates `dates` of the series `idx` without `.skip_values` and with
# `.insert_values`. As in timetk, a skipped date stands for its month when the series
# has one date a month or less.
edit_dates <- function(dates, idx, dots) {
    by_day  <- !inherits(idx, "POSIXct") || is_daily_or_longer(idx)
    monthly <- by_day && has_monthly_step(idx)
    key     <- function(x) {
        if (is.character(x)) x <- as.Date(x)
        if (!by_day) return(as.numeric(x))
        if (inherits(x, "POSIXct") && inherits(idx, "POSIXct")) attr(x, "tzone") <- attr(idx, "tzone")
        format(x, if (monthly) "%Y-%m" else "%Y-%m-%d")
    }

    if (!is.null(dots$.skip_values)) dates <- dates[!key(dates) %in% key(dots$.skip_values)]
    insert <- dots$.insert_values
    if (!is.null(insert)) {
        if (is.character(insert)) insert <- as.Date(insert)
        tzone <- attr(dates, "tzone")
        dates <- sort(unique(c(dates, insert)))
        attr(dates, "tzone") <- tzone
    }
    dates
}

has_monthly_step <- function(idx) {
    step <- regular_step(if (inherits(idx, "POSIXct")) clock_day(idx) else idx)
    !is.null(step) && step$unit == "month" && length(step$days) == 1
}

# "misapplied" when the future dates `future` of the series `known` are not what
# `.skip_values` and `.insert_values` in `dots` ask for. timetk reads the clock of the
# series, but skips and inserts date-times by their time in UTC. In other time zones this
# can be another month or hour. `counted` are the dates without the arguments when timetk
# misses them. "unclear" when the dates are right only for the clock times of values in
# another time zone, and not for their moments. "ok" also when the values cannot be read.
edits_status <- function(known, future, counted, dots, h) {

    idx    <- sort(unique(known))
    by_day <- !inherits(idx, "POSIXct") || is_daily_or_longer(idx)

    # The dates without the arguments. A numeric horizon goes on after skipped dates.
    plain <- counted
    scale <- "none"
    if (is.null(counted)) {
        # timetk compares days and weeks as they are, and stops for other classes
        scale <- timetk::tk_get_timeseries_summary(idx)$scale
        if (scale %in% c("day", "week")) return("ok")
        n     <- if (is.character(h)) h else max(1, length(future)) + length(dots$.skip_values)
        plain <- suppressWarnings(suppressMessages(timetk::tk_make_future_timeseries(known, length_out = n)))
        plain <- exact_future_dates(idx, plain, counted = FALSE)
    }
    dates  <- c(as.numeric(idx), as.numeric(plain))
    skip   <- asked_dates(dots$.skip_values, idx, by_day, dates, skip = TRUE)
    insert <- asked_dates(dots$.insert_values, idx, by_day, dates)
    if (is.null(skip) || is.null(insert)) return("ok")
    if (anyNA(c(skip$series, insert$series))) return("misapplied")
    # Counted dates get the day of a text only, without its time
    texts  <- dots$.insert_values
    if (by_day && !is.null(counted) && inherits(idx, "POSIXct") && is.character(texts) && any(grepl(":", texts))) {
        times <- asked_dates(texts, idx, by_day = FALSE, dates)$series
        if (any(is.na(times) | (!times %in% as.numeric(future) & times <= max(-Inf, future, na.rm = TRUE)))) return("misapplied")
    }

    number <- function(x) as.numeric(if (by_day) clock_day(x) else x)
    plain  <- number(plain)
    future <- number(future)

    # The last date to compare. A text gives the end itself. A number of rows ends at the
    # last row: inserted dates can take all of them, and the next regular date is then
    # not one that is missing. With too few rows, at least that date is.
    limit <- if (is.character(h)) {
        last <- idx[length(idx)]
        last <- if (by_day) clock_day(last) else lubridate::with_tz(last, "UTC")
        # timetk warns about a day that a month does not have
        end  <- suppressWarnings(horizon_end(last, h))
        c(if (is.null(counted)) plain, as.numeric(end))
    } else if (length(future) < max(1, floor(h))) {
        plain[1]
    }
    end    <- max(-Inf, future, limit, na.rm = TRUE)
    plain  <- plain[!is.na(plain)]
    future <- future[!is.na(future)]
    # When the clocks change, counted dates can end an hour before the text does
    rows   <- if (is.null(counted) || length(future) == 0) end else max(future)

    # A skipped date stands for its month, and in timetk also for its quarter
    month  <- function(x) {
        date <- as.POSIXlt(as.Date(x, origin = "1970-01-01"))
        date$year * 12 + date$mon
    }
    monthly <- by_day && (is.null(counted) || has_monthly_step(idx))
    exact   <- if (monthly) month else identity
    period  <- if (scale == "quarter") function(x) month(x) %/% 3 else exact
    # Counted dates get the inserted ones as they are
    added   <- if (is.null(counted)) period else identity

    wrong <- function(skip, insert) {
        # A skipped date that is still there. The other reading of it can be the one used.
        kept  <- function(x) exact(x) %in% exact(future)
        used  <- function(x) !period(x) %in% period(future) & (period(x) %in% period(plain) | x > end)
        again <- period(skip$series) %in% period(unlist(insert)) | period(skip$own) %in% period(unlist(insert))
        if (any((kept(skip$series) | kept(skip$own)) & !used(skip$series) & !used(skip$own) & !again)) return(TRUE)

        # An inserted date that is not there
        there <- function(x) added(x) %in% added(future)
        if (any(!there(insert$series) & !there(insert$own) & pmax(insert$series, insert$own) <= end)) return(TRUE)

        # Dates that nobody asked to leave out or to add
        left_out <- setdiff(period(plain[plain <= rows]), period(c(future, unlist(skip))))
        extra    <- setdiff(added(future[future <= max(-Inf, plain)]), added(c(plain, unlist(insert))))
        length(left_out) > 0 || length(extra) > 0
    }
    if (wrong(skip, insert)) return("misapplied")

    # Within the day, 06:00 in UTC can be meant as 06:00 of the series or as that moment
    moments <- function(x) list(series = x$series, own = x$series)
    if (!by_day && wrong(moments(skip), moments(insert))) "unclear" else "ok"
}

# The skipped or inserted dates `x` as numbers, of days if `by_day` and of seconds
# otherwise: in the time zone of the series `idx`, and as the clock shows them in their
# `own`, because as.POSIXct(<Date>) gives a day in UTC. A value that is exactly one of the
# `dates` of the series, given as numbers, is that date. NULL when they are not clear, and
# NA for a value that is no time within the day.
asked_dates <- function(x, idx, by_day, dates, skip = FALSE) {
    if (is.null(x)) return(list(series = numeric(), own = numeric()))
    x <- posixlt_to_posixct(x)
    x <- x[!is.na(x)]
    if (!by_day && !inherits(x, "POSIXct")) {
        if (is.numeric(x) && !is.object(x)) return(NULL)
        # Dates and texts. timetk stops for these, but not when the dates are counted here,
        # and edit_dates() then uses the start of a day in UTC. To skip a day is to skip all
        # its times.
        zone  <- attr(idx, "tzone")[1] %||% ""
        text  <- as.character(x)
        day   <- skip & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", text)
        times <- as.numeric(lubridate::ymd_hms(text[!day], truncated = 3, tz = zone, quiet = TRUE))
        times <- c(times, dates[format(.POSIXct(dates, zone), "%Y-%m-%d") %in% text[day]])
        return(list(series = times, own = times))
    }
    if (is.character(x)) {
        if (!all(grepl("^[0-9]{4}-[0-9]{2}(-[0-9]{2}|$)", x))) return(NULL)
        x <- as.Date(paste0(substr(x, 1, 7), ifelse(nchar(x) > 7, substr(x, 8, 10), "-01")), format = "%Y-%m-%d")
        if (anyNA(x)) return(NULL)
    }
    # Years with a fraction for the month
    if (inherits(x, c("yearmon", "yearqtr"))) x <- month_start(floor(12 * as.numeric(x) + 0.001) - 12 * 1900)
    if (inherits(x, "Date") && by_day) return(list(series = floor(as.numeric(x)), own = floor(as.numeric(x))))
    if (!inherits(x, "POSIXct")) return(NULL)

    own    <- attr(x, "tzone")[1] %||% ""
    zone   <- if (inherits(idx, "POSIXct")) attr(idx, "tzone")[1] %||% "" else own
    if (by_day) {
        series <- as.numeric(clock_day(lubridate::with_tz(x, zone)))
        # Another time than the start of a day is a moment, not a day
        day    <- is_day_start(x, own) & !(inherits(idx, "POSIXct") & as.numeric(x) %in% dates)
        return(list(series = series, own = ifelse(day, as.numeric(clock_day(x)), series)))
    }
    clock <- as.numeric(lubridate::force_tz(x, zone))
    list(series = as.numeric(x), own = ifelse(is.na(clock), as.numeric(x), clock))
}

# `ids` are the names of the series, in the order of `status`
report_future_dates <- function(status, ids = NULL) {
    shown <- function(which) {
        if (is.null(ids)) return(NULL)
        ids <- ids[status == which]
        c(i = paste0("Series: ", paste(utils::head(ids, 10), collapse = ", "), if (length(ids) > 10) ", ...", "."))
    }
    if (any(status == "misapplied")) {
        rlang::abort(c(
            "The future dates are not the ones that `.skip_values` or `.insert_values` ask for.",
            shown("misapplied"),
            i = "timetk reads date-times in UTC, so in another time zone it can skip or insert another month or hour. It also ignores some text, such as dates for quarters.",
            i = "For daily or longer steps, use `Date` columns, such as `as.Date(date, tz = \"Europe/Paris\")`, and `Date` values. For steps within the day, use date-time values, and convert both the dates of the series and the values to UTC, with `lubridate::with_tz()`."
        ), class = "fc_skip_values_misapplied")
    }
    if (any(status == "unclear")) {
        rlang::warn(c(
            "`.skip_values` or `.insert_values` were not applied at their exact moments, because their time zone is not that of the series.",
            shown("unclear"),
            i = "timetk uses the clock time: 06:00 in UTC stands for 06:00 in the time zone of the series. The dates are right if you meant that.",
            i = "Otherwise, convert both the dates of the series and the values to UTC, with `lubridate::with_tz()`."
        ), class = "fc_skip_values_unclear")
    }
    if (any(status == "invalid")) {
        rlang::abort(c(
            "The future dates repeat, or are not after the last date of the series.",
            shown("invalid"),
            i = "`timetk::future_frame()` cannot continue these dates with `.skip_values` or `.insert_values`. Create the future dates yourself."
        ), class = "fc_future_dates_invalid")
    }
    if (any(status == "median")) {
        rlang::warn(c(
            "The dates of the series have no regular step, so the future dates are only approximate.",
            shown("median"),
            i = "They continue with the median step. Create the future dates yourself if they should be others."
        ), class = "fc_future_dates_irregular")
    }
}

# `future`, counted after the dates `idx` when these have one step. With
# `counted = FALSE`, only the time of the day is corrected.
exact_future_dates <- function(idx, future, counted = TRUE) {
    if (!inherits(idx, "POSIXct")) return(if (counted) regular_future_dates(idx, future) else future)

    if (counted) {
        future <- elapsed_future_dates(idx, future)
        step   <- if (!has_one_clock_time(idx)) long_time_step(idx)
        if (!is.null(step)) {
            future[] <- count_times(step, length(future))
            return(future)
        }
    }
    if (!is_daily_or_longer(idx)) return(future)

    # timetk continues these date-times with midnights, and gives NA for one that does
    # not exist
    given <- clock_day(future)
    for (i in which(is.na(given))) {
        before   <- if (i > 1) given[i - 1] else clock_day(idx[length(idx)])
        given[i] <- before + max(1, round(stats::median(diff(as.numeric(idx))) / 86400))
    }
    days  <- if (counted) regular_future_dates(clock_day(idx), given) else given
    out   <- at_clock_time(days, idx, future)
    if (identical(as.numeric(out), as.numeric(future))) future else out
}

has_one_clock_time <- function(idx) {
    clock <- unique(format(idx, "%H:%M:%OS6"))
    length(clock) == 1 && !is.na(clock)
}

# TRUE for date-times that are counted as days: their median step is a day or longer,
# or they are all at one time of the day
is_daily_or_longer <- function(idx) {
    stats::median(diff(as.numeric(idx))) >= 86400 || has_one_clock_time(idx)
}

clock_day <- function(idx) as.Date(format(idx, "%Y-%m-%d"))

# `days` at the time of the day of `idx`, with the time zone attribute of `future`.
# This is the time of the last date, which can have changed with the clocks, or the
# most common one when only the last date has it.
at_clock_time <- function(days, idx, future) {
    clock <- format(idx, "%H:%M:%OS6")
    time  <- clock[length(clock)]
    count <- table(clock)
    if (count[[time]] == 1 && max(count) > 1) time <- names(count)[which.max(count)]

    text <- ifelse(is.na(days), NA_character_, paste(days, time))
    out  <- as.POSIXct(text, tz = attr(idx, "tzone")[1] %||% "", format = "%Y-%m-%d %H:%M:%OS")
    attr(out, "tzone") <- attr(future, "tzone")
    out
}

# The step of sorted dates from their differences, or NULL: all are the same, or
# multiples of the smallest one because dates are missing. A single step is then the
# most common difference, whatever share of the dates is missing.
common_step <- function(differences) {
    step  <- min(differences)
    times <- differences / step
    if (all(times == 1)) return(step)
    if (length(times) < 3 || any(times != round(times))) return(NULL)
    single <- sum(times == 1)
    if (single >= 2 && single >= max(tabulate(times))) step
}

# The exact step of the dates `idx`, or NULL: a number of months between the same days
# of the month (or its last ones), the same number of days between four or more
# dates, or the same two or three days of every month. Dates can be missing. `typical`
# is TRUE when it is also the median step, by which timetk goes.
regular_step <- function(idx) {

    idx <- sort(unique(idx))
    n   <- length(idx)
    if (n < 2) return(NULL)

    # Days of the month, with 31 for the last one unless a day such as the 30th
    # explains it
    lt     <- as.POSIXlt(idx)
    month  <- lt$year * 12 + lt$mon
    last   <- days_in_month(month)
    is_end <- lt$mday == last
    days   <- sort(unique(lt$mday[!is_end]))
    if (length(days) == 0 || any(lt$mday[is_end] != pmin(max(days), last[is_end]))) days <- c(days, 31)
    k      <- length(days)

    # Dates counted by month and day of the month
    day_number <- ifelse(is_end, k, match(lt$mday, days))
    number     <- month * k + day_number - 1
    monthly    <- function(step) {
        list(unit = "month", step = step, days = days, last = number[n], typical = stats::median(diff(number)) == step)
    }
    if (k == 1) {
        step <- common_step(diff(number))
        if (!is.null(step)) return(monthly(step))
    }

    # Days with gaps are often business days, which timetk continues
    gaps <- as.numeric(diff(idx))
    step <- if (n >= 4 || all(gaps == 1)) common_step(gaps)
    if (!is.null(step) && (step > 1 || all(gaps == 1))) {
        return(list(unit = "day", step = step, last = idx[n], typical = stats::median(gaps) == step))
    }

    # The day of a monthly series can move with the weekends, but then no month has two
    # dates. A day that is missing in half of the months or more is an extra row.
    count <- tabulate(day_number, k)
    often <- count >= 2 & count > tabulate(number[1]:number[n] %% k + 1, k) / 2
    if (k %in% 2:3 && anyDuplicated(month) && all(often) && identical(common_step(diff(number)), 1)) return(monthly(1))
    NULL
}

# `month` counts from January 1900
month_start   <- function(month) as.Date(sprintf("%04d-%02d-01", 1900 + month %/% 12, month %% 12 + 1))
days_in_month <- function(month) as.integer(month_start(month + 1) - month_start(month))

# `n` dates after the last one, for a step of regular_step()
count_dates <- function(step, n) {
    number <- step$last + step$step * seq_len(n)
    if (step$unit == "day") return(number)
    k     <- length(step$days)
    month <- number %/% k
    month_start(month) + pmin(step$days[number %% k + 1], days_in_month(month)) - 1
}

# `future`, counted after the dates `idx` when these have an exact step
regular_future_dates <- function(idx, future) {
    step <- regular_step(idx)
    if (is.null(step) || length(future) == 0) return(future)
    count_dates(step, length(future))
}

# The exact step in seconds of date-times at several times of the day, or NULL. timetk
# continues them by days when their median step is a day or longer, such as 36 hours.
# The step is in clock time, or else in elapsed time.
long_time_step <- function(idx) {
    idx <- sort(unique(idx))
    if (length(idx) < 2 || stats::median(diff(as.numeric(idx))) < 86400) return(NULL)
    for (clock in c(TRUE, FALSE)) {
        times <- as.numeric(if (clock) lubridate::force_tz(idx, "UTC") else idx)
        if (anyNA(times)) next
        gaps  <- round(diff(times), 3)
        if (min(gaps) <= 0) next
        step  <- common_step(gaps)
        # As in regular_step(), days with gaps are left to timetk. Steps shorter than
        # half a day would mean that most dates are missing.
        if (is.null(step) || step < 43200 || (step == 86400 && any(gaps != step))) next
        return(list(step = step, clock = clock, last = idx[length(idx)]))
    }
    NULL
}

# `n` date-times after the last one, for a step of long_time_step()
count_times <- function(step, n) {
    elapsed <- step$last + step$step * seq_len(n)
    if (!step$clock) return(elapsed)
    tz  <- attr(step$last, "tzone")[1] %||% ""
    out <- lubridate::force_tz(lubridate::force_tz(step$last, "UTC") + step$step * seq_len(n), tz)
    # A clock time that does not exist
    out[is.na(out)] <- elapsed[is.na(out)]
    out
}

# The arguments of timetk::future_frame() that change the future dates
future_date_args <- c(".inspect_weekdays", ".inspect_months", ".skip_values", ".insert_values")

# The number of rows of a horizon given as text, such as "1 year". timetk counts them
# with the step that it guesses, which is right for the common ones only.
# `dots` as in series_future_dates().
exact_horizon <- function(idx, h, dots = list()) {
    if (!rlang::is_string(h) || !inherits(idx, c("Date", "POSIXct"))) return(h)
    idx    <- idx[!is.na(idx)]
    edited <- skips_or_inserts(dots)

    idx <- sort(unique(idx))
    if (length(idx) < 2) return(h)
    step <- if (inherits(idx, "POSIXct") && !has_one_clock_time(idx)) long_time_step(idx)
    if (!is.null(step)) {
        end <- horizon_end(step$last, h, edited)
        if (is.null(end)) return(h)
        n <- ceiling(as.numeric(end - step$last, units = "secs") / step$step) + 1
        times <- count_times(step, max(1, n))
        return(max(1L, sum(edit_dates(times[times <= end], idx, dots) <= end)))
    }

    series <- idx
    if (inherits(idx, "POSIXct")) {
        if (!is_daily_or_longer(idx)) return(h)
        idx <- clock_day(idx)
    }
    step <- regular_step(idx)
    if (is.null(step)) return(h)
    common <- if (step$unit == "day") c(1, 7) else if (length(step$days) == 1) c(1, 3, 12)
    if (!edited && step$typical && step$step %in% common) return(h)
    last <- max(idx)
    end  <- horizon_end(last, h, edited)
    if (is.null(end)) return(h)
    days  <- if (step$unit == "day") step$step else 28 * step$step / length(step$days)
    dates <- count_dates(step, max(1, ceiling(as.numeric(end - last) / days) + 1))
    if (edited && is.null(dates_timetk_misses(series, length(dates), dots))) return(h)
    # The end of a month can be some days after the same day of an earlier one
    end   <- end + if (step$unit == "month") 3 else 0
    max(1L, sum(edit_dates(dates[dates <= end], series, dots) <= end))
}

# The date that is the text `h` after `last`, or NULL when it is not clear. `long` also
# reads texts such as "1 year 6 months".
horizon_end <- function(last, h, long = TRUE) {
    end <- tryCatch(seq(last, by = h, length.out = 2)[2], error = function(e) NULL)
    if (is.null(end) && long) end <- tryCatch(timetk::`%+time%`(last, h), error = function(e) NULL)
    # Dates plus hours are date-times. timetk has an error for this horizon.
    if (!is.null(end) && !is.na(end) && inherits(end, "Date") == inherits(last, "Date")) end
}

# `future`, counted in elapsed time after the dates `idx` when these have one
# fixed step of an hour or less. Longer steps within the day keep the time on the
# clock, and only an hour that does not exist is counted.
elapsed_future_dates <- function(idx, future) {
    steps <- diff(as.numeric(idx))
    fixed <- length(steps) > 0 && !anyNA(steps) && steps[1] > 0 && all(abs(steps - steps[1]) < 1e-3)
    if (!fixed || steps[1] >= 86400) return(future)
    elapsed <- idx[length(idx)] + steps[1] * seq_along(future)
    if (steps[1] <= 3600) return(elapsed)
    missing         <- is.na(future)
    future[missing] <- elapsed[missing]
    future
}

warn_missing_future_dates <- function() {
    rlang::warn(c(
        "Some future dates are NA, because their clock time does not exist when daylight saving time starts.",
        i = "Create the future dates yourself, or use dates in UTC."
    ), class = "fc_future_dates_missing")
}

# New data for `h`: `data` extended `h` periods after its date column, with
# timetk::future_frame() and its date column message suppressed. For an
# ungrouped data frame, future_frame() reads only the date column, so within
# fc_forecast() the result is reused for data with the same date
# column name and values. Other future_frame() arguments skip the reuse.
# It stops or warns when `.skip_values` or `.insert_values` were not applied.
future_frame_h <- function(data, h, ...) {

    # The calibration data of a table from an older version can have POSIXlt dates
    data <- posixlt_to_posixct(data)
    dots   <- list(...)
    edited <- skips_or_inserts(dots)
    if (edited && dplyr::is_grouped_df(data)) {
        # Each series on its own, as in timetk
        groups <- dplyr::group_vars(data)
        out    <- tidyr::nest(dplyr::ungroup(data), .future = -dplyr::all_of(groups))
        out$.future <- lapply(out$.future, future_frame_h, h = h, ...)
        return(dplyr::group_by(tidyr::unnest(out, ".future"), dplyr::across(dplyr::all_of(groups))))
    }
    if ((is.character(h) || edited) && !dplyr::is_grouped_df(data) && all(names(dots) %in% future_date_args)) {
        name <- timetk::tk_get_timeseries_variables(data)[1]
        if (!is.na(name)) {
            request <- timetk_request(data[[name]], h, dots)
            h       <- request$h
            if (request$plain) dots <- without_skips_or_inserts(dots)
        }
    }

    cache    <- future_frame_cache$entries
    reusable <- !is.null(cache) && ...length() == 0 && !inherits(data, "grouped_df")
    date_col <- if (reusable) timetk::tk_get_timeseries_variables(data)[1] else NA_character_

    if (is.na(date_col)) {
        value <- suppressMessages(rlang::inject(timetk::future_frame(data, .length_out = h, !!!dots)))
        return(repair_future_dates(data, value, ..., h = h))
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
        repair_future_dates(data, suppressMessages(timetk::future_frame(data, .length_out = h))),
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

#' fcflow forecast helpers
#'
#' Forecast a single parsnip model or workflow. [fc_forecast()] calls these low-level
#' functions for each model. They are not intended for direct use.
#'
#' @inheritParams fc_forecast
#' @param calibration_data The calibration data of the model, from `.calibration_data`.
#' @param bind_actual Logical. Whether to add the rows of `actual_data` to the result.
#'
#' @return A tibble with the columns `.key`, `.index` and `.value`.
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
        new_data   <- extend_by_h(object, calibration_data, actual_data, h, ...)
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
    nms_time_stamp_predictors <- model_index_name(object, new_data)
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

    # Single-series bridges ignore the dates of new_data. They stored the date
    # that the formula gave them, such as floor_date(date, "month").
    model_dates <- formula_dates(object, new_data)
    own_dates   <- if (is.null(named_date(object))) time_stamp_predictors_tbl$.index else model_own_index(object, new_data)
    if (is.null(model_dates)) {
        warn_positional_bridge_dates(object, own_dates)
    } else {
        warn_positional_bridge_dates(object, model_dates, raw = list(new = own_dates))
    }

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
            idx        <- model_index(object, actual_data)
            target_sym <- rlang::sym(nm_target)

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

            # Set ID & Index. The outcome can have the name of one of them.
            if (nm_target %in% c(".key", ".index")) {
                actual_data[[outcome_alias]] <- actual_data[[nm_target]]
                nm_target  <- outcome_alias
                target_sym <- rlang::sym(nm_target)
            }
            actual_data <- add_actual_key_index(actual_data, idx)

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
        stored <- attr(calibration_data, "fc_data_dates", exact = TRUE)
        extend <- function(...) extend_by_h(object, calibration_data, actual_data, ...)
        edited <- !is.null(stored) && skips_or_inserts(list(...))
        if (edited) {
            edited_dates <- extend_edited_dates(extend, stored, mld$blueprint, h, list(...))
            new_data     <- edited_dates$data
        } else {
            new_data <- extend(h, ...)
        }
        h_provided <- TRUE
        # These dates continue the ones in the calibration data
        calib_provided <- is.data.frame(calibration_data) && is.null(named_date(object))
        given <- if (!is.null(stored) && !edited) extend_data_dates(new_data, stored, mld$blueprint, h, ...)
        if (!is.null(given)) new_data <- given
        if (!is.null(given) || (edited && !edited_dates$continues)) calib_provided <- FALSE
        # extend_edited_dates() warns itself for the dates after the recipe
        if (skips_or_inserts(list(...)) && !(edited && edited_dates$continues)) {
            known <- stored$dates %||% if (is.data.frame(calibration_data)) {
                calibration_data[[1]]
            } else {
                actual_data[[timetk::tk_get_timeseries_variables(new_data)[1]]]
            }
            warn_days_moved(new_data, known, extend, mld$blueprint, h, list(...))
        }
    }

    # For combining new data
    actual_data_unprocessed <- actual_data
    new_data_unprocessed    <- new_data

    # Calibration passes the same data as new_data and actual_data. Then the
    # forge of new_data (with its own outcome, no placeholder) also serves
    # the actual rows.
    y_var <- names(mld$blueprint$ptypes$outcomes)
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

    if (keep_data && is.null(row_map)) {
        rlang::abort(c(
            "`keep_data = TRUE` could not match the forecast rows to the rows of `new_data`.",
            i = "The recipe removed, added or reordered rows of `new_data`, and they could not be matched by their missing values, by date or by row number.",
            i = "Use `keep_data = FALSE`, or remove rows with missing values from `new_data`."
        ), class = "fc_keep_data_unmatched")
    }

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
        actual_data_forged$outcomes <- rename_reserved_outcome(actual_data_forged$outcomes)

        # The usual shapes are bound with vctrs (see bind_actual_values()).
        # The dates are then needed first; binding these shapes with the
        # verbs could not fail.
        idx_actual <- NULL
        vctrs_bind <- is_simple_actual_forge(actual_data_forged, new_data_forged, data_formatted)
        if (vctrs_bind) {
            idx_actual <- actual_dates(object, actual_data, actual_data_forged)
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
        if (is.null(idx_actual)) idx_actual <- actual_dates(object, actual_data, actual_data_forged)
        has_named  <- !is.null(named_date(object))

        if (nrow_after == nrow_before) {

            # Rows can come back reordered (step_arrange). For the same data,
            # the map is the one found for new_data.
            actual_map <- if (actual_is_new_data) {
                row_map
            } else {
                forged_row_map(
                    actual_data, actual_data_forged$predictors,
                    row_date_name(actual_data_forged$predictors),
                    mld$blueprint
                )
            }

            # A recipe can change the dates of rows that it leaves in place
            if (is.null(actual_map) && rows_stay_in_place(actual_data, actual_data_forged$predictors, mld$blueprint)) {
                actual_map <- seq_len(nrow_before)
            }

            # Rows that cannot be matched take the date they still have as a
            # predictor, as the prediction rows do. Without one, or when their
            # columns are kept, they are left out as below: a position says
            # nothing about their date.
            # With a named date, no other date takes its place.
            actual_index <- NULL
            if (has_named && is.null(actual_map)) {
                actual_map <- follow_rows(actual_data, actual_data_forged$predictors, mld$blueprint)
            }
            if (has_named && (!is.null(actual_map) || !keep_data)) {
                actual_index <- named_row_dates(object, actual_data, actual_data_forged, actual_map)
                if (!is.null(actual_map)) actual_data_unprocessed <- actual_data_unprocessed[actual_map, , drop = FALSE]
            } else if (!is.null(actual_map)) {
                actual_index <- idx_actual[actual_map]
                actual_data_unprocessed <- actual_data_unprocessed[actual_map, , drop = FALSE]
            } else if (!keep_data && !has_named) {
                actual_date  <- row_date_name(actual_data_forged$predictors)
                actual_index <- if (!is.na(actual_date)) posixlt_to_posixct(actual_data_forged$predictors[[actual_date]])
            }

            if (is.null(actual_index)) {
                warn_actual_not_reconciled()
                actual_data_prepped <- NULL
            } else if (vctrs_bind) {
                data_formatted <- bind_actual_values(
                    data_formatted,
                    actual_value = actual_data_forged$outcomes[[1]],
                    actual_index = actual_index
                )
                actual_data_prepped <- NULL
            } else {
                actual_data_prepped <- actual_data_prepped %>%
                    dplyr::mutate(.index = .env$actual_index)
            }

        } else if (nrow_after < nrow_before) {
            # message(stringr::str_glue("Transformations are resulting in a reduced number of rows in actual data.
            #                           Attempting to reconcile:
            #                           - Filling missing predictors in actual data to prevent NA values from causing rows to be dropped."))

            # Try to reconcile by filling in missing data
            # - Most likely cause is NA's being dropped by step_naomit()

            actual_data_fill_missing <- actual_data %>%
                tidyr::fill(dplyr::everything(), -dplyr::any_of(names(mld$blueprint$ptypes$outcomes)), .direction = c("downup"))

            actual_data_reconcile_forged <- hardhat::forge(
                new_data = actual_data_fill_missing,
                blueprint = mld$blueprint,
                outcomes = TRUE
            )

            actual_data_reconcile_forged <- check_forged_outcome(
                actual_data_reconcile_forged, actual_data_fill_missing, mld
            )

            actual_data_reconcile_prepped <- rename_reserved_outcome(actual_data_reconcile_forged$outcomes) %>%
                dplyr::bind_cols(drop_reserved_predictors(actual_data_reconcile_forged$predictors)) %>%
                dplyr::mutate(.key = "actual")

            if (nrow(actual_data_reconcile_prepped) == nrow(actual_data) ) {
                # message("Reconciliation successful.")

                # Rows can come back reordered as well (step_arrange)
                actual_map <- forged_row_map(
                    actual_data_fill_missing, actual_data_reconcile_forged$predictors,
                    row_date_name(actual_data_reconcile_forged$predictors),
                    mld$blueprint
                )
                if (has_named && is.null(actual_map)) {
                    actual_map <- follow_rows(
                        actual_data_fill_missing, actual_data_reconcile_forged$predictors, mld$blueprint
                    )
                }
            }

            if (!is.null(actual_map)) {

                actual_index <- if (has_named) {
                    named_row_dates(object, actual_data, actual_data_reconcile_forged, actual_map)
                } else idx_actual[actual_map]
                actual_data_prepped <- actual_data_reconcile_prepped %>%
                    dplyr::mutate(.index = .env$actual_index)
                actual_data_unprocessed <- actual_data_unprocessed[actual_map, , drop = FALSE]

            } else {
                warn_actual_not_reconciled()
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
    } else if (!is.null(actual_map) && !is.null(row_map) && !identical(actual_map, row_map)) {
        # The recipe dropped rows of new_data, or drew them in another order.
        # fc_calibrate() pairs the actual and prediction rows with these maps.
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

    # Prep for Forge (Assign dummy y_var if needed). These are the columns of the data:
    # the outcome of log(value) ~ date is named "log(value)", but needs `value`.
    y_var <- setdiff(names(mld$blueprint$ptypes$outcomes), names(new_data))
    outcome_placeholder <- length(y_var) > 0

    if (outcome_placeholder) {
        new_data[,y_var] <- 1000
    }

    # A formula computes its predictors without the outcome, whose transformation
    # may not take the placeholder. A recipe needs the outcome.
    forge_outcomes <- !outcome_placeholder || !inherits(mld$blueprint, "formula_blueprint")

    # Apply forge just to get predictors. The handlers only note whether the
    # forge warned or sent a message; the condition goes on to the caller.
    seed_before <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
    forge_signalled <- FALSE
    new_data_forged <- withCallingHandlers(
        tryCatch({
            hardhat::forge(new_data, mld$blueprint, outcomes = forge_outcomes)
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

    # Without this the model would be missing from the forecast without a word
    if (nrow(new_data_forged$predictors) == 0 && nrow(new_data) > 0) {
        rlang::abort(c(
            paste0("The recipe removed every row of `new_data` (", nrow(new_data), "), so there is nothing to predict."),
            i = "A step such as `step_naomit()` or `step_filter()` with `skip = FALSE` also runs on new data. Impute missing values, or set `skip = TRUE`."
        ), class = "fc_all_rows_removed", call = call)
    }

    # Predictors computed from the placeholder outcome are not valid
    if (outcome_placeholder) {
        abort_if_predictors_use_outcome(new_data, mld$blueprint, new_data_forged$predictors, y_var, forge_outcomes)
    }

    # TIMESTAMP + PREDICTORS

    nms_time_stamp_predictors <- row_date_name(new_data_forged$predictors)

    # Row of new_data behind each forged row (NULL if unknown). Recipes can
    # drop rows (step_naomit) or reorder them (step_arrange).
    row_map <- forged_row_map(new_data, new_data_forged$predictors, nms_time_stamp_predictors, mld$blueprint)

    predictors_tbl_df <- is_tbl_df_class(new_data_forged$predictors)

    if (!is.null(named_date(object))) {
        if (is.null(row_map)) row_map <- follow_rows(new_data, new_data_forged$predictors, mld$blueprint)
        index <- named_row_dates(object, new_data, new_data_forged, row_map)
        if (is.null(index)) abort_unmatched_rows(call)
        time_stamp_predictors_tbl <- tibble::tibble(.index = index)
    } else if (!is.na(nms_time_stamp_predictors)) {
        if (predictors_tbl_df) {
            time_stamp_predictors_tbl <- tibble::new_tibble(
                list(.index = posixlt_to_posixct(new_data_forged$predictors[[nms_time_stamp_predictors]])),
                nrow = nrow(new_data_forged$predictors)
            )
        } else {
            time_stamp_predictors_tbl <- new_data_forged$predictors %>%
                dplyr::select(!! rlang::sym(nms_time_stamp_predictors)) %>%
                dplyr::rename(.index = !! rlang::sym(nms_time_stamp_predictors))
        }
    } else {
        # Most ML algorithms won't have time stamp
        idx <- model_index(object, new_data)

        if (is.null(row_map)) {
            abort_unmatched_rows(call)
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
        # The ids that a recipe dummied are attached to the forged rows
        if (is.null(row_map) && !id %in% names(new_data_forged$predictors)) abort_unmatched_rows(call)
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
        # `transform` must not take lags from the placeholder of `value` when the
        # recursion fills in "log(value)"
        forge_input[setdiff(y_var, fit$spec$y_var)] <- NA_real_
        raw <- recursive_raw_data(
            forge_input, forged$predictors, mld$blueprint,
            y_var = fit$spec$y_var, outcomes = forge_outcomes, row_map = row_map
        )
    }

    # Single-series bridges ignore the dates of new_data
    own_dates <- if (is.null(named_date(object)) || is.na(nms_time_stamp_predictors)) {
        time_stamp_predictors_tbl$.index
    } else {
        posixlt_to_posixct(new_data[[nms_time_stamp_predictors]])
    }
    warn_positional_bridge_dates(
        fit,
        own_dates,
        raw = dates_before_recipe(
            object, new_data_unprocessed, row_map, nms_time_stamp_predictors, calibrated = calib_provided
        )
    )

    # PREDICT
    # Recursive models check the date order on the raw new_data, because the
    # forged predictors often do not include the date column
    if (inherits(fit, "recursive")) {
        check_recursive_continuity(fit$spec$train_tail, new_data_unprocessed, idx_col = fit$spec$index_col)
        data_formatted <- fit %>% predict.recursive(new_data = df, .check_order = FALSE, .raw = raw)
    } else if (inherits(fit, "recursive_panel")) {
        check_recursive_continuity(
            fit$spec$train_tail, new_data_unprocessed, id = fit$spec$id, idx_col = fit$spec$index_col
        )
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

# The dates of the rows of `data` for the actual rows. Those with a named date come from
# named_row_dates(); here they only give the type.
actual_dates <- function(object, data, forged) {
    named <- named_date(object)
    if (is.null(named)) return(model_index(object, data))
    if (named %in% date_columns(data)) data[[named]] else built_dates(forged, named)
}

warn_actual_not_reconciled <- function() {
    rlang::warn("Could not reconcile actual data. To reconcile, please remove actual data from fc_forecast() and add manually using bind_rows().")
}

abort_unmatched_rows <- function(call) {
    cli::cli_abort("Problem occurred combining processed data with timestamps. Most likely cause is rows being added, removed or reordered during preprocessing. Try imputing missing values to retain the full number of rows.", call = call)
}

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

# The name for an outcome that is named like the row key or the index of the
# forecast rows, which would take the place of the actual values
outcome_alias <- "..fc_outcome"

rename_reserved_outcome <- function(outcomes) {
    names(outcomes)[names(outcomes) %in% c(".key", ".index")] <- outcome_alias
    outcomes
}

# Some engines leave out rows with missing predictors, such as the support
# vector machines of kernlab. It is not known which rows the others belong to,
# and a single prediction would be repeated for all rows.
check_prediction_count <- function(n_pred, n_rows) {
    if (n_pred == n_rows) return(invisible(NULL))
    rlang::abort(c(
        paste0("The model returned predictions for ", n_pred, " of ", n_rows, " rows."),
        i = "Some engines leave out rows with missing predictors. Impute the missing values, or remove these rows from `new_data`."
    ), class = "fc_prediction_count", call = NULL)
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

    check_prediction_count(nrow(predictions), nrow(time_stamp_tbl))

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

# The same check for the outcome of a workflow, which hardhat computes from the
# new data: the left-hand side of a formula, or the steps of a recipe.
check_forged_outcome <- function(forged, data, mld) {

    blueprint <- mld$blueprint
    if (length(forged$outcomes) != 1) return(forged)
    if (inherits(blueprint$recipe, "recipe")) return(check_baked_outcome(forged, data, mld))
    if (!inherits(blueprint, "formula_blueprint")) return(forged)
    lhs   <- rlang::f_lhs(blueprint$formula)
    y_var <- intersect(all.vars(lhs), names(data))
    if (!is.call(lhs) || length(y_var) == 0) return(forged)

    # The check changes the outcome to values that need not be whole numbers
    blueprint$ptypes$outcomes <- double_ptypes(blueprint$ptypes$outcomes)

    forged$outcomes[[1]] <- drop_estimated_outcome(
        forged$outcomes[[1]],
        evaluate = function(d) hardhat::forge(d, blueprint, outcomes = TRUE)$outcomes[[1]],
        data = data, y_var = y_var[1], lhs = lhs, trained = mld$outcomes[[1]]
    )
    forged
}

# Steps such as step_normalize() keep the values they estimated from the
# training data. step_mutate() evaluates its expressions again, so
# value / max(value) puts new data on another scale than the predictions.
# The outcome is checked with the whole recipe, because one step can compute
# the maximum and the next one divide by it.
check_baked_outcome <- function(forged, data, mld) {

    blueprint <- mld$blueprint
    steps     <- blueprint$recipe$steps
    y_var     <- intersect(names(blueprint$ptypes$outcomes), names(data))
    outcome   <- forged$outcomes[[1]]
    n         <- nrow(data)
    if (length(y_var) != 1 || n == 0 || length(outcome) != n || !is.numeric(outcome)) return(forged)

    sets_outcome <- purrr::map_lgl(steps, can_estimate_outcome, y_var = c(y_var, names(forged$outcomes)))
    # The scale is the one of the training data when all training values are there
    if (!any(sets_outcome) || same_values(outcome, data[[y_var]]) ||
        !has_other_values(mld$outcomes[[1]], outcome)) {
        return(forged)
    }

    # Cleaned values have their own warning (see warn_outcome_cleaning_steps()),
    # and steps that drop or sort rows do not change the scale
    blueprint$recipe$steps <- purrr::map(steps, function(step) {
        if (is_row_order_step(step) || inherits(step, c("step_naomit", "step_filter")) || cleans_outcome(step, y_var)) {
            step$skip <- TRUE
        }
        step
    })
    blueprint$ptypes$outcomes   <- double_ptypes(blueprint$ptypes$outcomes)
    blueprint$ptypes$predictors <- double_ptypes(blueprint$ptypes$predictors)

    evaluate <- function(d) forge_again(d, blueprint)$outcomes[[1]]
    values   <- evaluate(data)
    if (!is.numeric(values) || length(values) != n) return(forged)

    lambda <- purrr::map_lgl(steps[sets_outcome], step_estimates_lambda, y_var = c(y_var, names(forged$outcomes)))
    vars <- c(names(blueprint$ptypes$predictors), y_var)
    if (!any(lambda) && !depends_on_other_rows(values, evaluate, data, y_var, vars)) return(forged)

    step_names <- unique(purrr::map_chr(steps[sets_outcome], function(step) class(step)[1]))
    warn_estimated_outcome(
        paste0("The recipe transforms the outcome with ", paste0(step_names, "()", collapse = ", "), ", and the result depends on all values of the data."),
        "Use a step that keeps the values of the training data, such as `step_normalize()`, `step_range()`, `step_BoxCox()` or `step_log()`, or write them into the recipe as numbers."
    )
    forged$outcomes[[1]] <- rep(NA_real_, n)
    forged
}

# TRUE for a step that is run on new data and can compute the outcome from the
# values of other rows: step_mutate() of the outcome, and steps of other
# packages. A later step can also give a new column the name of the outcome.
# Also used for the date column, which such a step can change in place.
can_estimate_outcome <- function(step, y_var) {
    if (isTRUE(step$skip)) return(FALSE)
    if (!is_recipes_or_timetk_step(step)) return(TRUE)
    # Its trained `inputs` are column names, not expressions
    if (inherits(step, "step_mutate_at")) return(any(step$inputs %in% y_var))
    inherits(step, c("step_mutate", "step_rename", "step_select")) &&
        any(c(names(step$inputs), names(step$terms)) %in% c("", y_var))
}

# estimates_box_cox_lambda() for a step that can_estimate_outcome() found
step_estimates_lambda <- function(step, y_var) {
    if (inherits(step, "step_mutate_at")) {
        fns <- if (is.list(step$fn)) step$fn else list(step$fn)
        return(any(purrr::map_lgl(fns, function(fn) {
            identical(fn, timetk::box_cox_vec) ||
                estimates_box_cox_lambda(if (rlang::is_formula(fn)) rlang::f_rhs(fn) else if (is.function(fn)) body(fn))
        })))
    }
    if (!inherits(step, "step_mutate")) return(FALSE)
    inputs <- step$inputs[names(step$inputs) %in% y_var]
    any(purrr::map_lgl(inputs, function(x) estimates_box_cox_lambda(rlang::quo_get_expr(x))))
}

# Prototypes with the integer columns as double
double_ptypes <- function(ptypes) {
    is_int <- vapply(ptypes, function(x) is.integer(x) && !is.object(x), logical(1))
    ptypes[is_int] <- lapply(ptypes[is_int], as.double)
    ptypes
}

# TRUE when two numeric vectors hold the same values, in any order
same_values <- function(x, y) {
    if (!is.numeric(x) || !is.numeric(y)) return(FALSE)
    x <- sort(as.numeric(x))
    y <- sort(as.numeric(y))
    length(x) == length(y) && !any(outcome_values_differ(x, y))
}

# A transformation that estimates its parameters from the values, such as
# standardize_vec(value) or box_cox_vec(value) without a lambda, estimates them
# again from `data`, on another scale than the predictions. `values` are then
# NA with a warning, unless they are the values the model was trained on.
drop_estimated_outcome <- function(values, evaluate, data, y_var, lhs, trained = NULL) {

    n <- nrow(data)
    if (!is.numeric(values) || length(values) != n || n == 0) return(values)

    if (same_values(values, trained)) return(values)
    if (!estimates_box_cox_lambda(lhs) && !depends_on_other_rows(values, evaluate, data, y_var, all.vars(lhs))) return(values)

    warn_estimated_outcome(
        paste0("The outcome transformation `", rlang::expr_deparse(lhs)[1], "` depends on all values of the data."),
        "Set the parameters in the formula (for example `box_cox_vec(value, lambda = 0.5)`), or use a recipe step such as `step_BoxCox()`, `step_normalize()` or `step_log()` in a workflow."
    )
    rep(NA_real_, n)
}

warn_estimated_outcome <- function(problem, hint) {
    rlang::warn(c(
        problem,
        "x" = "Its parameters for the training data are not known, so the actual values cannot be put on the scale of the predictions. They are NA.",
        "i" = hint
    ), class = "fc_outcome_transform_estimated")
}

# TRUE when most of `values` change with other rows before and after them.
# log() changes none, and lags and differences only the first ones. `vars` are
# the columns that the transformation can use.
depends_on_other_rows <- function(values, evaluate, data, y_var, vars) {

    n      <- nrow(data)
    # A zero stays zero on many scales. The differences of a constant outcome
    # are zero as well, but there every row counts.
    given  <- if (length(y_var) == 1) data[[y_var]]
    flat   <- is.numeric(given) && !anyNA(given) && given[1] != 0 && all(given == given[1])
    known  <- !is.na(values) & (values != 0 | flat)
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
    vars <- Filter(is_varying, intersect(vars, names(data)))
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
    unique(refit_key_string(ids))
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
    unknown   <- !is.na(id_values) & !refit_key_string(id_values) %in% known
    labels    <- refit_key_string(id_values)
    if (!is.null(raw_ids) && length(raw_ids) == length(id_values)) {
        unknown <- unknown | (is.na(id_values) & !is.na(raw_ids))
        labels  <- refit_key_string(raw_ids)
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
        check_prediction_count(nrow(preds_known), sum(!unknown))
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

# The name that the column `nm` of data with the columns `nms` gets in the forecast
kept_column_name <- function(nm, nms) {
    if (!nm %in% nms) return(nm)
    kept_data_names(nms)[match(nm, nms)]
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
#
# When training dates repeat, such as two readings a day, a row with the last date
# can be old or new. Such rows are not counted, so the count is a minimum, and
# there is no warning when all rows are of this kind. Rows that repeat a date are
# consecutive periods for such a model, so repeats in new_data are no problem.
#
# When the recipe or formula made the training dates repeat, such as the first day
# of the month, the dates before it are used if they are known. `raw` has them, from
# dates_before_recipe(), or for a formula a list with only `new`.
warn_positional_bridge_dates <- function(model_fit, idx_new, raw = NULL) {

    bridge <- model_fit$fit
    if (!inherits(bridge, positional_bridge_classes)) return(invisible(NULL))
    if (isTRUE(bridge$extras$is_grouped)) return(invisible(NULL))

    idx_train <- tryCatch(timetk::tk_index(posixlt_to_posixct(bridge$data)), error = function(e) NULL)

    # Dates that tell the order of the rows, and those by which the model sorts them
    idx_order <- idx_new
    idx_sort  <- idx_new
    raw_known <- TRUE
    if (anyDuplicated(idx_train) && !is.null(raw)) {
        if (isTRUE(raw$skipped)) return(invisible(NULL))
        idx_order <- if (!anyNA(raw$new)) raw$new
        raw_known <- !is.null(raw$train) && !is.null(idx_order)
        if (raw_known) {
            idx_train <- raw$train
            idx_new   <- raw$new
        } else if (!is.null(raw$changed)) {
            idx_new   <- raw$changed
        }
    }

    # The message shows the training date as the data has it
    train_end <- if (length(idx_train) > 0) format(max(idx_train))
    if (!raw_known) train_end <- paste(train_end, "after preprocessing")
    if (length(idx_train) > 0 && length(idx_new) > 0) {
        dates     <- comparable_dates(idx_train, idx_new)
        idx_train <- dates[[1]]
        idx_new   <- dates[[2]]
    }

    checkable <- length(idx_train) >= 2 && length(idx_new) > 0 &&
        inherits(idx_train, c("Date", "POSIXct")) &&
        same_date_type(idx_train, idx_new) &&
        !anyNA(idx_train) && !anyNA(idx_new)
    if (!checkable) return(invisible(NULL))
    repeats <- anyDuplicated(idx_train) > 0

    date_use <- bridge_date_use(bridge)
    problems <- character(0)

    n_inside <- sum(if (repeats) idx_new < max(idx_train) else idx_new <= max(idx_train))
    if (n_inside > 0) {
        problems <- c(problems, paste0(
            if (repeats) "At least ", n_inside, " of ", length(idx_new), " rows are on or before the last training date. ",
            "(An rsample split made with `lag` adds training rows to the test data.)"
        ))
    }

    order_problem <- FALSE
    if (date_use$constant) {
        # Every row gets the same forecast, so row order, repeated dates and
        # gaps cannot misplace it
    } else if (!date_use$sorts_by_date) {
        if (is.unsorted(idx_order, strictly = !repeats)) {
            order_problem <- TRUE
            problems <- c(problems, paste0("The rows are not in date order", if (!repeats) ", or dates repeat", "."))
        }
    } else if (!date_use$ties_share_value && is.unsorted(idx_order[order(idx_sort)], strictly = !repeats)) {
        order_problem <- TRUE
        problems <- c(problems, if (!repeats && anyDuplicated(idx_order)) "Dates repeat." else {
            "Rows that have the same date after preprocessing are not in date order."
        })
    }

    if (!order_problem && n_inside == 0 && !date_use$uses_spacing && !date_use$constant) {
        # Largest spacing in the training dates, so that weekends in business
        # day data do not count as gaps
        step_max <- max(diff(as.numeric(sort(idx_train))))
        gaps     <- diff(as.numeric(c(max(idx_train), sort(idx_new))))
        if (step_max > 0 && any(gaps > 1.5 * step_max)) {
            problems <- c(problems, "The dates skip periods after the training data, or between rows.")
        }
    }

    if (length(problems) > 0) {
        model_desc <- tryCatch(get_model_description(model_fit), error = function(e) "A model")
        if (date_use$constant) {
            headline <- paste0(
                model_desc, " forecasts the same value for every row of `new_data`, from its last ",
                "training date (", train_end, ")."
            )
            hint <- paste0(
                "Rows on or before the last training date get this forecast, not a fitted value. ",
                "Use `new_data` that starts after the training data, or refit the model with fc_refit()."
            )
        } else if (date_use$uses_spacing) {
            headline <- paste0(
                model_desc, " places each row of `new_data` in its season by the time steps from ",
                "its last training date (", train_end, ")."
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
                ", as consecutive periods after its last training date (", train_end, "). ",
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

# The dates of `new_data` as the formula of a parsnip model changes them, or NULL when
# it takes a date column as it is. The model stores its dates under the name of the
# formula term, such as "floor_date(date, \"month\")".
formula_dates <- function(object, new_data) {
    term <- if (inherits(object$fit, positional_bridge_classes)) names(object$fit$data)[1]
    if (is.null(term) || term %in% names(new_data)) return(NULL)
    dates <- tryCatch(
        eval(rlang::parse_expr(term), as.list(new_data), rlang::f_env(find_formula(object$preproc))),
        error = function(e) NULL
    )
    if (length(dates) == nrow(new_data)) posixlt_to_posixct(dates)
}

# The dates before the recipe, for warn_positional_bridge_dates(): `new` for the
# forged rows of `new_data`, and `train` for the training rows of the model. Each is
# NULL when not known. `row_map` is from forged_row_map(), and `date_name` is the
# date column of the model. NULL when the recipe leaves this column as it is. A step
# with skip = TRUE that changes it only in the training data is `skipped`: the dates
# of new rows cannot be compared with those of the model.
#
# When `new_data` is the calibration data or extends it with `h` (`calibrated`), it has
# the dates after the recipe. If the recipe changes the column, these are the `changed`
# dates, and those before the recipe are not known.
dates_before_recipe <- function(object, new_data, row_map, date_name, calibrated = FALSE) {

    if (is.na(date_name)) return(NULL)

    blueprint <- stored_blueprint(object)
    skipped   <- purrr::keep(blueprint$recipe$steps, function(step) isTRUE(step$skip))
    if (any(purrr::map_lgl(skipped, function(step) {
        step$skip <- FALSE
        can_estimate_outcome(step, date_name) && sets_column(step, date_name, blueprint_columns(blueprint))
    }))) return(list(skipped = TRUE))

    if (date_name %in% names(new_data) && !recipe_changes_dates(object, date_name)) return(NULL)

    if (calibrated) return(list(changed = posixlt_to_posixct(new_data[[date_name]])))

    # A date that the recipe derives can come from any of several date columns, or
    # from none
    inputs <- c(names(blueprint$ptypes$predictors), blueprint$recipe$var_info$variable)
    given  <- intersect(timetk::tk_get_timeseries_variables(new_data), inputs)
    if (length(given) != 1 && is.na(date_origins(date_name, blueprint))) return(list())

    train <- raw_training_rows(object, pull_fc_residuals(object))$dates
    list(
        new   = if (!is.null(row_map)) tryCatch(dates_before_model(object, new_data)[row_map], error = function(e) NULL),
        train = if (!anyNA(train)) train
    )
}

# WORKFLOW FORGE HELPERS ----

# Name of the date column of the forged predictors that holds the dates of the
# rows: the first one, NA without one. A date that the recipe creates counts as
# well, so that it can build the date from text or from other columns.
row_date_name <- function(predictors) {
    timetk::tk_get_timeseries_variables(predictors)[1]
}

# For each of the date columns `dates` of the forged predictors, the column of the
# data that it comes from, NA for one that the recipe created. A created date that
# took the name of a column of the data, which the recipe removed, stands for that
# column.
date_origins <- function(dates, blueprint) {
    from  <- unname(given_columns(blueprint)[dates])
    taken <- is.na(from) & dates %in% names(blueprint$ptypes$predictors)
    from[taken] <- dates[taken]
    from
}

# The columns of the data under the names that the recipe leaves them: the names in
# the data, named by those in the predictors. A renamed or copied column is still
# the one of the data, also when its values change later.
given_columns <- function(blueprint) {

    columns <- names(blueprint$ptypes$predictors)
    columns <- stats::setNames(columns, columns)

    for (step in blueprint$recipe$steps) {
        if (isTRUE(step$skip)) next
        if (inherits(step, "step_rename")) {
            from    <- purrr::map_chr(step$inputs, renamed_column, names(columns))
            columns <- rename_columns(columns, from, names(step$inputs))
        } else if (inherits(step, "step_rename_at")) {
            from    <- unname(step$inputs)
            holder  <- tibble::as_tibble(as.list(stats::setNames(nm = from)), .name_repair = "minimal")
            columns <- rename_columns(columns, from, names(dplyr::rename_at(holder, from, step$fn)))
        } else if (inherits(step, "step_select")) {
            columns <- stats::setNames(columns[step$terms], names(step$terms))
        } else if (inherits(step, "step_rm")) {
            columns <- columns[setdiff(names(columns), step$removals)]
        } else if (inherits(step, "step_mutate")) {
            for (i in which(nzchar(names(step$inputs)))) {
                from <- copied_column(step$inputs[[i]])
                if (from %in% names(columns)) columns[names(step$inputs)[i]] <- columns[[from]]
            }
        }
        columns <- columns[!is.na(columns)]
    }
    columns
}

# `columns` after the columns `from` took the names `to`
rename_columns <- function(columns, from, to) {
    given   <- unname(columns[from])
    columns <- columns[setdiff(names(columns), c(from, to))]
    columns[to] <- given
    columns
}

# The one of the columns `nms` that step_rename() renames. It takes any selection,
# such as date, "date" or all_of("date"). NA for a column that is not among them.
renamed_column <- function(quo, nms) {
    if (is.numeric(rlang::quo_get_expr(quo))) return(NA_character_)
    holder <- tibble::as_tibble(as.list(stats::setNames(nm = nms)), .name_repair = "minimal")
    tryCatch(
        suppressWarnings(suppressMessages(dplyr::select(holder, !!quo)))[[1]],
        error = function(e) NA_character_
    )
}

# The column that an expression such as `date` or .data$date copies, NA for others
copied_column <- function(quo) {
    expr <- rlang::quo_get_expr(quo)
    if (is.symbol(expr)) return(as.character(expr))
    of_data <- rlang::is_call(expr, c("$", "[["), n = 2) && identical(expr[[2]], quote(.data))
    if (of_data && (is.symbol(expr[[3]]) || is.character(expr[[3]]))) as.character(expr[[3]]) else NA_character_
}

# Positions in `new_data` of the rows a recipe returned, or NULL when they
# cannot be told apart. Recipes can drop rows (step_naomit) or reorder them
# (step_arrange), so forecasts cannot be matched to `new_data` by position.
# Equal row counts prove nothing: the rows are matched by a date that is unique,
# or by following them through the recipe. `ts_col` comes from row_date_name().
forged_row_map <- function(new_data, predictors, ts_col, blueprint) {

    n_new <- nrow(new_data)
    n_out <- nrow(predictors)

    ts_new <- NULL
    ts_out <- NULL
    if (!is.na(ts_col) && ts_col %in% names(new_data)) {
        # A recipe made with POSIXlt dates gives these back
        ts_new <- posixlt_to_posixct(new_data[[ts_col]])
        ts_out <- posixlt_to_posixct(predictors[[ts_col]])
        if (!identical(class(ts_new), class(ts_out))) ts_new <- ts_out <- NULL
    }
    dates_agree <- function(map) {
        is.null(ts_new) || isTRUE(all(ts_new[map] == ts_out | (is.na(ts_new[map]) & is.na(ts_out))))
    }
    unique_dates <- !is.null(ts_new) && !anyNA(ts_new) && !anyDuplicated(ts_new)

    # Same rows in the same order. This needs no second forge when each date is
    # unique, or when no step can move rows.
    can_move <- any(purrr::map_lgl(blueprint$recipe$steps, can_move_rows))
    if (n_out == n_new && (unique_dates || !can_move) && dates_agree(seq_len(n_new))) {
        return(seq_len(n_new))
    }

    # Follow the rows through the recipe by their row numbers, in a column of
    # their own and in the outcome column. The second can change which rows a
    # recipe drops, so dropped rows need the first as well. A new order counts
    # only when the outcome column shows one.
    if (n_out <= n_new) {
        marked   <- forge_row_marks(new_data, predictors, blueprint)
        in_order <- !is.null(marked) && !is.unsorted(marked) && dates_agree(marked)
        if (in_order && n_out < n_new) return(marked)
        tagged <- forge_row_numbers(new_data, predictors, blueprint)
        if (!is.null(tagged)) tagged <- check_row_order(new_data, predictors, blueprint, marked, tagged)
        if (!is.null(tagged)) return(tagged)
        if (in_order) return(marked)
    }

    # Match on dates when each is unique. A date that matches two forged rows
    # means that a row order step repeated the row, or that the recipe changed
    # the dates.
    if (unique_dates) {
        map <- match(ts_out, ts_new)
        if (!anyNA(map) && (!anyDuplicated(map) || only_order_steps_repeat(new_data, ts_col, blueprint))) return(map)
    }

    NULL
}

# Non-skipped recipe steps known to change the order of the rows of new data
is_row_order_step <- function(step) {
    inherits(step, c("step_arrange", "step_sample", "step_slice", "step_ts_pad")) && !isTRUE(step$skip)
}

# TRUE unless a step is known to leave the rows of new data in order. The other
# steps of recipes and timetk do, step_naomit() and step_filter() as well: they
# only drop rows. A step of another package could sort.
can_move_rows <- function(step) {
    if (isTRUE(step$skip)) return(FALSE)
    is_row_order_step(step) || !is_recipes_or_timetk_step(step)
}

# TRUE when a recipe that returned as many rows as it got left them in order:
# no step can move rows, or a column with the row numbers comes back unchanged
rows_stay_in_place <- function(new_data, predictors, blueprint) {
    !any(purrr::map_lgl(blueprint$recipe$steps, can_move_rows)) ||
        identical(forge_row_marks(new_data, predictors, blueprint), seq_len(nrow(new_data)))
}

is_recipes_or_timetk_step <- function(step) {
    cls <- class(step)[1]
    exists(cls, envir = asNamespace("recipes"), inherits = FALSE) ||
        exists(cls, envir = asNamespace("timetk"), inherits = FALSE)
}

# Forge without the conditions, which the first forge raised already, and
# without changing the random numbers that follow. NULL when it fails. `drew`
# tells whether the recipe draws random numbers.
forge_again <- function(new_data, blueprint) {
    seed <- function() get0(".Random.seed", envir = globalenv(), inherits = FALSE)
    withr::with_preserve_seed(tryCatch(
        {
            before <- seed()
            forged <- suppressWarnings(suppressMessages(hardhat::forge(new_data, blueprint, outcomes = TRUE)))
            forged$drew <- !identical(seed(), before)
            forged
        },
        error = function(e) NULL
    ))
}

# Moves on, so that the next forge draws other random numbers. One step is not
# enough: sample() leaves out numbers, and then gives the same order again.
skip_random_numbers <- function() invisible(stats::runif(100))

# The rows `tagged`, read from row numbers in the outcome column, or NULL when they
# are not known to be the forged rows. Rows with equal predictors can change
# places without a trace in the predictors: a recipe that sorts by the outcome
# puts its row numbers in another order than the outcome itself. The rows
# `marked`, read from a column of their own (NULL if unknown), are then right, if
# the recipe moves whole rows. It does when both columns agree in one forge.
check_row_order <- function(new_data, predictors, blueprint, marked, tagged) {

    if (identical(marked, tagged)) return(tagged)

    y_var    <- names(blueprint$ptypes$outcomes)
    numbered <- new_data
    numbered[[y_var]] <- seq_len(nrow(new_data))
    if (!is.null(marked) && identical(forge_row_marks(numbered, predictors, blueprint), tagged)) return(marked)

    # Row numbers that fall, and other random numbers, have to give the same rows
    falling <- withr::with_preserve_seed({
        skip_random_numbers()
        forge_row_numbers(new_data, predictors, blueprint, rev(seq_len(nrow(new_data))))
    })
    if (identical(falling, tagged)) tagged
}

# TRUE when the recipe without its row order steps gives the unique dates of
# `new_data`, so that only these steps can have repeated a date
only_order_steps_repeat <- function(new_data, ts_col, blueprint) {
    if (!any(purrr::map_lgl(blueprint$recipe$steps, is_row_order_step))) return(FALSE)
    dates <- posixlt_to_posixct(forge_again(new_data, without_row_order_steps(blueprint))$predictors[[ts_col]])
    !is.null(dates) && !anyDuplicated(dates) && all(dates %in% posixlt_to_posixct(new_data[[ts_col]]))
}

# Positions in `new_data` of the forged rows, found by forging again with a
# column that holds the row numbers. No step knows this column, so the outcome
# and the predictors stay as they are. NULL when a step loses or changes the
# column, or when rows are added or repeated. Random numbers can change the
# predictors: a second run then has to give the same rows, which tells a
# random predictor from randomly drawn rows. These do not show in the predictors
# when they are equal in all rows.
forge_row_marks <- function(new_data, predictors, blueprint) {
    marked_rows <- function() {
        marked <- forge_marked(new_data, blueprint)
        rows   <- marked$rows
        if (is.null(rows) || length(rows) != nrow(predictors) || anyNA(rows) || anyDuplicated(rows)) return(NULL)
        list(rows = rows, same = !marked$drew && identical(marked$predictors, predictors))
    }
    withr::with_preserve_seed({
        first <- marked_rows()
        if (!is.null(first) && !first$same) {
            skip_random_numbers()
            if (!identical(marked_rows()$rows, first$rows)) first <- NULL
        }
    })
    first$rows
}

# The forge of `new_data` with a column of row numbers: its predictors, the
# position in `new_data` of each forged row as `rows`, NA for a row that the recipe
# added, and `drew` as in forge_again(). NULL when it fails.
forge_marked <- function(new_data, blueprint) {

    rec <- blueprint$recipe
    if (!inherits(rec, "recipe")) return(NULL)

    mark <- "..fc_row"
    while (mark %in% c(names(new_data), rec$term_info$variable)) mark <- paste0(mark, ".")

    # Text, which steps for numeric columns leave alone
    new_data <- tibble::as_tibble(new_data)
    new_data[[mark]] <- as.character(seq_len(nrow(new_data)))
    for (y_var in setdiff(names(blueprint$ptypes$outcomes), names(new_data))) {
        new_data[[y_var]] <- vctrs::vec_init(blueprint$ptypes$outcomes[[y_var]], nrow(new_data))
    }

    # List the column as an outcome of the trained recipe
    y_var <- names(blueprint$ptypes$outcomes)[1]
    for (nm in c("var_info", "term_info", "last_term_info")) {
        info <- dplyr::ungroup(rec[[nm]])
        info <- info[match(y_var, info$variable, nomatch = 1L), ]
        info$variable <- mark
        rec[[nm]] <- dplyr::bind_rows(rec[[nm]], info)
    }
    rec$term_info$role[rec$term_info$variable == mark] <- "outcome"
    # step_select() keeps only the columns it lists
    rec$steps <- purrr::map(rec$steps, function(step) {
        if (inherits(step, "step_select")) step$terms <- c(step$terms, stats::setNames(mark, mark))
        step
    })
    blueprint$recipe <- rec
    blueprint$ptypes$outcomes[[mark]] <- character()

    forged <- forge_again(new_data, blueprint)
    if (is.null(forged)) return(NULL)
    list(
        predictors = forged$predictors,
        rows       = match(as.character(forged$outcomes[[mark]]), new_data[[mark]]),
        drew       = forged$drew
    )
}

# Positions in `new_data` of the forged rows, found by forging again with the
# row numbers as the outcome. NULL when the outcome changes the predictors or
# their order, or when the recipe changes the outcome values in a way that
# does not keep their order. See check_row_order() for recipes that sort by the
# outcome.
forge_row_numbers <- function(new_data, predictors, blueprint, numbers = seq_len(nrow(new_data))) {

    y_var <- names(blueprint$ptypes$outcomes)
    if (length(y_var) != 1 || !y_var %in% names(new_data)) return(NULL)

    tagged <- new_data
    tagged[[y_var]] <- numbers
    forged <- forge_again(tagged, blueprint)
    if (is.null(forged) || !identical(forged$predictors, predictors)) return(NULL)

    valid <- function(rows) {
        is.numeric(rows) && length(rows) == nrow(predictors) && !anyNA(rows) &&
            !anyDuplicated(rows) && all(rows %in% seq_len(nrow(new_data)))
    }
    rows <- forged$outcomes[[1]]
    if (valid(rows)) return(match(rows, numbers))

    # The recipe changed the row numbers (step_log() on the outcome). Forge
    # them again without the row order steps. When the values still rise or
    # fall with the row number, those rows are in the order of new_data, and
    # each forged value gives the position of its row.
    plain <- forge_again(tagged, without_row_order_steps(blueprint))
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

# `new_data` without the outcome gets a placeholder outcome so the recipe can
# run. Predictors computed from the outcome (for example step_lag(value)) would
# then come from the placeholder, so forge again with another value and stop
# when any predictor changes.
abort_if_predictors_use_outcome <- function(new_data, blueprint, predictors, y_var, outcomes = TRUE) {

    new_data[, y_var] <- 2000
    alt <- tryCatch(
        suppressWarnings(suppressMessages(
            hardhat::forge(new_data, blueprint, outcomes = outcomes)$predictors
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
