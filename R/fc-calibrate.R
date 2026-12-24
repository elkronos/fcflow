# FCFLOW CALIBRATE ----

#' Preparation for forecasting
#'
#' Calibration sets the stage for accuracy and forecast confidence
#' by computing predictions and residuals from out of sample data.
#'
#' @param object A fitted model object that is either:
#' 1. A model table that has been created using [fc_table()]
#' 2. A workflow that has been fit by `fit.workflow()` or
#' 3. A parsnip model that has been fit using `fit.model_spec()`
#' @param new_data Either:
#'  - A test data set `tibble` containing future information (timestamps and actual values).
#'  - Resamples with several forecast origins, such as those of [timetk::time_series_cv()].
#'    See Calibrating on Resamples.
#' @param id A quoted column name containing an identifier column identifying time series that are grouped.
#' @param quiet Hide errors (`TRUE`, the default), or display them as they occur?
#' @param ... Not used. Arguments given here are ignored with a warning.
#'  Interval settings such as `conf_interval` are arguments of [fc_forecast()].
#' @param control Used with resamples only, for the verbosity and parallel processing of the
#'  refits. See [control_refit()].
#'
#'
#' @return A Model Table (`fc_tbl`) with nested `.calibration_data` added
#'
#' @details
#'
#' The results of calibration are used for:
#' - __Forecast Confidence Interval Estimation__: The out of sample residual data is used to calculate the
#'   confidence interval. Refer to [fc_forecast()].
#' - __Accuracy Calculations:__ The out of sample actual and prediction values are used to calculate
#'   performance metrics. Refer to [fc_accuracy()]
#'
#' The calibration steps include:
#'
#' 1. If not a Model Table, objects are converted to Model Tables internally
#' 2. Two Columns are added:
#'   - `.type`: Indicates the sample type. This is:
#'      - "Test" if predicted, or
#'      - "Fitted" if residuals were stored during modeling.
#'   - `.calibration_data`:
#'      - Contains a tibble with Timestamps, Actual Values, Predictions and Residuals
#'        calculated from `new_data` (Test Data)
#'      - If `id` is provided, will contain a 5th column that is the identifier variable.
#'
#' __Actual Values of Workflows__
#'
#' For a workflow, `.actual` is the outcome after the recipe is applied to `new_data`, so
#' actuals and predictions are on the same scale (for example after `step_log()`).
#' Recipe steps that clean the outcome, such as `step_ts_clean()`, imputation or smoothing,
#' also clean the test actuals, which makes accuracy and intervals look better than they are.
#' `fc_calibrate()` warns when such steps changed actual values of `new_data`, names
#' the steps and counts the changed values. Steps that leave the test outcome as it is (for
#' example imputation when only the training outcome has missing values) do not warn. When
#' the actual values cannot be compared with `new_data`, the warning says that the steps
#' can change them. Set `skip = TRUE` on these steps so that only the training data is
#' processed.
#' A recipe that reorders the rows (for example `step_arrange()`) returns the calibration
#' data in its order, and each row keeps its own date and, with `id`, its own identifier.
#' With `id`, calibration stops with an error when the rows returned by the recipe cannot
#' be matched to the rows of `new_data` (see Keep Data in [fc_forecast()]).
#'
#' __Calibrating on Resamples__
#'
#' One test set shows the errors of one forecast. With resamples as `new_data`, each model is
#' refitted on the analysis rows of every resample, as [fc_refit()] does, and predicts
#' its assessment rows. This is a backtest, or rolling-origin evaluation. It takes one fit per
#' model and resample. The models in the table stay as they are.
#'
#' - `.calibration_data` holds the rows of all resamples, with the columns `.resample` (the
#'   resample) and `.horizon` (the number of dates ahead, counted within the assessment
#'   rows of the resample, and of the series with `id`).
#' - [fc_accuracy()] gives the mean over the resamples of each metric.
#' - [fc_forecast()] has more errors to estimate intervals from, and
#'   `conf_method = "normal_by_horizon"` gives intervals that widen with the horizon.
#' - [fc_residuals()] returns all rows, for accuracy per resample or per horizon (see Examples).
#'
#' Use an assessment window as long as the forecast you need, and about 5 resamples or more.
#' The assessment dates of a resample must come after its analysis dates. A model that fails for
#' some resamples keeps the others, with a warning.
#'
#' Several resamples make intervals more reliable. They do not always pick another or a better
#' model than one test set does. The errors of resamples that overlap are related, so
#' many overlapping resamples add less information than their number suggests.
#'
#' __Calibrating After a Refit__
#'
#' A table returned by [fc_refit()] records the first and last date of the refit data.
#' `fc_calibrate()` warns when `new_data` has dates in that range, because the refit
#' models were trained on those rows and the residuals are in-sample. For panel data, each
#' row is compared with the dates of its own series (each value of the character, factor
#' and whole-number columns of the refit data), so new rows of a series that ended early
#' do not count.
#'
#'
#' @examples
#' library(dplyr)
#' library(lubridate)
#' library(timetk)
#' library(parsnip)
#' library(rsample)
#'
#' # Data
#' m750 <- m4_monthly %>% filter(id == "M750")
#'
#' # Split Data 80/20
#' splits <- initial_time_split(m750, prop = 0.8)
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
#'     fc_calibrate(
#'         new_data = testing(splits)
#'     )
#'
#' # ---- ACCURACY ----
#'
#' calibration_tbl %>%
#'     fc_accuracy()
#'
#' # ---- FORECAST ----
#'
#' calibration_tbl %>%
#'     fc_forecast(
#'         new_data    = testing(splits),
#'         actual_data = m750
#'     )
#'
#' # ---- SEVERAL FORECAST ORIGINS ----
#'
#' \donttest{
#' resamples <- time_series_cv(
#'     m750,
#'     assess      = "12 months",
#'     skip        = "6 months",
#'     cumulative  = TRUE,
#'     slice_limit = 5
#' )
#'
#' backtest_tbl <- models_tbl %>%
#'     fc_calibrate(new_data = resamples)
#'
#' # Mean accuracy over the resamples
#' backtest_tbl %>% fc_accuracy()
#'
#' # Accuracy at each horizon
#' backtest_tbl %>%
#'     fc_residuals() %>%
#'     group_by(.model_id, .horizon) %>%
#'     summarize_accuracy_metrics(.actual, .prediction, yardstick::metric_set(yardstick::mae))
#'
#' # Intervals that widen with the horizon
#' backtest_tbl %>%
#'     fc_refit(m750) %>%
#'     fc_forecast(h = 12, actual_data = m750, conf_method = "normal_by_horizon")
#' }
#'
#' @name fc_calibrate
NULL

#' @export
#' @rdname fc_calibrate
fc_calibrate <- function(object, new_data, id = NULL,
                                quiet = TRUE, ..., control = control_refit()) {

    # Checks
    if (rlang::is_missing(new_data)) {
        cli::cli_abort("Missing 'new_data'. Try adding a test data set using rsample::testing(splits). See help for more info: {.help fcflow::fc_calibrate}.")
    }

    # Check `id` is one column name of `new_data`. Evaluating `id` fails for an
    # unquoted name, so catch that first.
    id_msg <- "`id` must be a quoted character string that is the name of an identifier column."
    id <- tryCatch(id, error = function(e) rlang::abort(id_msg, parent = e))

    if (!is.null(id)) {

        if (!rlang::is_string(id)) rlang::abort(id_msg)

        data_names <- names(if (is_resamples(new_data)) new_data$splits[[1]]$data else new_data)
        if (!id %in% data_names) {
            cli::cli_abort(c(
                "`id` is not a valid column name in `new_data`: {.val {id}}.",
                i = "The columns of `new_data` are {.val {data_names}}."
            ))
        }

    }

    # Nothing uses the arguments in ...: warn about them. Only their names
    # are read, so an argument that cannot be evaluated (such as a bare
    # column name) gives the warning, not an error. The methods for a fitted
    # model or workflow do not pass them on, so the warning comes once.
    use_dots(rlang::enquos(...), fn = "fc_calibrate")

    UseMethod("fc_calibrate")
}

#' @export
fc_calibrate.default <- function(object, new_data, id = NULL,
                                        quiet = TRUE, ..., control = control_refit()) {
    cli::cli_abort(c(
        x = "Received an object of class: {.obj_type_friendly {object}}.",
        i = "Expected an object of class:",
        "1. 'workflow' - That has been fitted (trained).",
        "2. 'model_fit' - A fitted parsnip model.",
        "3. 'fc_tbl' - A Model Table made with 'fc_table()'."))
}

#' @export
fc_calibrate.fc_tbl <- function(object, new_data, id = NULL,
                                             quiet = TRUE, ..., control = control_refit()) {
    if (is_resamples(new_data)) {
        return(calibrate_on_resamples(object, new_data, id = id, quiet = quiet, control = control))
    }

    data <- object

    # After fc_refit(), warn when new_data overlaps the refit data
    refit_info <- attr(object, "fc_refit")
    warn_calibration_in_refit_data(new_data, refit_info)

    # If object has already been calibrated, remove calibration
    data <- data %>%
        dplyr::select(-dplyr::any_of(c(".type", ".calibration_data")))

    safe_calc_residuals <- purrr::safely(calc_residuals,
                                         otherwise = NA, # Need NA here for plotting correctly
                                         quiet = quiet)

    data <- data %>% dplyr::ungroup()

    # Calibrate outside dplyr::mutate(), so that warnings from the models reach
    # the user as they are instead of wrapped in a dplyr warning
    calibration_results <- purrr::map(data$.model, function(obj) {
        safe_calc_residuals(
            obj,
            test_data = new_data,
            id        = id
        )
    })
    calibration_list <- purrr::map(calibration_results, "result")

    # Why each failed model failed, for the messages below
    failure_text <- calibration_failure_text(data, calibration_results)

    ret <- unnest_model_results(data, calibration_list)
    if (is.null(ret)) {
        ret <- data %>%
            dplyr::mutate(.nested.col = .env$calibration_list) %>%
            # dplyr::select(-.model) %>%
            tidyr::unnest(cols = .nested.col)
    }

    # Stop when errors are Fatal (all calibrations fail)
    # - Example: New levels in the testing(splits) are present
    validate_fc_calibration(ret, failure_text)

    # Remove .nested_col - happens some model fail, but not all models
    if (".nested.col" %in% names(ret)) {
        ret <- ret %>%
            dplyr::select(-.nested.col)
    }

    # Handle NULL .calibration_data - happens when NA values are present
    if (is_tbl_df_class(ret) && !".is_null" %in% names(ret)) {
        is_null <- purrr::map_lgl(ret$.calibration_data, is.null)
        ret$.calibration_data <- ifelse(is_null, list(NA), ret$.calibration_data)
    } else {
        ret <- ret %>%
            dplyr::mutate(.is_null = purrr::map_lgl(.calibration_data, is.null)) %>%
            dplyr::mutate(.calibration_data = ifelse(.is_null, list(NA), .calibration_data)) %>%
            dplyr::select(-.is_null)
    }

    # Workflow actuals come from the processed outcome: warn when recipe
    # steps cleaned it. Models that failed to calibrate have no actuals.
    calibrated <- purrr::map_lgl(ret$.calibration_data, is.data.frame)
    warn_calibration_outcome(
        models    = ret$.model[calibrated],
        model_ids = ret$.model_id[calibrated],
        types     = ret$.type[calibrated],
        actual    = purrr::map(ret$.calibration_data[calibrated], ".actual"),
        new_data  = new_data
    )

    # Alert Failures
    if (!quiet) {
        alert_fc_calibration(ret)
    } else {
        failed_type <- if (".type" %in% names(ret)) is.na(ret$.type) else check_type_not_missing(ret)$fail_check
        if (any(failed_type)) rlang::warn(c(
            "Some models failed during calibration. Re-run with `fc_calibrate(quiet = FALSE)` to find the exact cause.",
            failure_text
        ), class = "fc_models_failed")
    }

    if (!"fc_tbl" %in% class(ret)) {
        class(ret) <- c("fc_tbl", class(ret))
    }

    # Keep the refit dates for later calibrations. This calibration is
    # newer than the refit.
    attr(ret, "fc_refit") <- NULL
    if (!is.null(refit_info)) {
        refit_info$calibration_before_refit <- FALSE
        attr(ret, "fc_refit") <- refit_info
    }

    return(ret)
}

#' @export
fc_calibrate.model_spec <- function(object, new_data, id = NULL,
                                           quiet = TRUE, ..., control = control_refit()) {
    rlang::abort("Model spec must be trained using the 'fit()' function.")
}

#' @export
fc_calibrate.model_fit <- function(object, new_data, id = NULL,
                                          quiet = TRUE, ..., control = control_refit()) {

    ret <- fc_table(object) %>%
        fc_calibrate(new_data = new_data, id = id, quiet = quiet, control = control)

    message("Converting to Model Table.")

    return(ret)

}

#' @export
fc_calibrate.workflow <- function(object, new_data, id = NULL,
                                         quiet = TRUE, ..., control = control_refit()) {

    # Checks
    if (!object$trained) {
        rlang::abort("Workflow must be trained using the 'fit()' function.")
    }

    ret <- fc_table(object) %>%
        fc_calibrate(new_data = new_data, id = id, quiet = quiet, control = control)

    message("Converting to Model Table.")

    return(ret)

}



# UTILITIES ----

# The warnings about recipe steps that change the outcome of the calibration
# data. One element per calibrated model in each argument but `new_data`.
warn_calibration_outcome <- function(models, model_ids, types, actual, new_data) {

    warn_outcome_cleaning_steps(
        models       = models,
        model_ids    = model_ids,
        data         = new_data,
        data_name    = "new_data",
        actual       = actual,
        recipe_order = types %in% "Test",
        result       = paste(
            "The `.actual` values in the calibration data, and the accuracy, residuals",
            "and intervals computed from them, use the processed outcome."
        )
    )

    warn_skipped_outcome_steps(
        models    = models[types %in% "Test"],
        model_ids = model_ids[types %in% "Test"],
        data      = new_data,
        result    = "The residuals, accuracy and intervals compare the two scales and are wrong."
    )
}

fc_model_forecast_to_residuals <- function(forecast_data, test_data, idx_var_text, id_var_text = NULL) {

    # forecast_data<<- forecast_data

    # print("Check 1 - actual")
    # print(forecast_data %>% dplyr::filter(.key == "actual"))
    #
    # print("Check 2 - predictions")
    # print(forecast_data %>% dplyr::filter(.key == "prediction"))

    # Generate Predictions
    # - Return format: .index, actual, prediction

    # OLD - pivot_wider() generates inconsistent return order
    # predictions_tbl <- forecast_data %>%
    #     tidyr::pivot_wider(names_from = .key, values_from = .value, values_fn = list) %>%
    #     tidyr::drop_na() %>%
    #     tidyr::unnest(cols = c(actual, prediction))

    # predictions_tbl <- tibble::tibble(
    #     .index     = forecast_data %>% dplyr::filter(.key == "actual") %>% dplyr::pull(.index),
    #     actual     = forecast_data %>% dplyr::filter(.key == "actual") %>% dplyr::pull(.value),
    #     prediction = forecast_data %>% dplyr::filter(.key == "prediction") %>% dplyr::pull(.value)
    # )

    # Return Residuals
    # A recipe can reorder the rows (step_arrange), so the dates and ids come
    # from the prediction rows, not from the order of test_data. With
    # keep_data, the prediction rows carry the columns of test_data.
    # The rows of each kind, sliced as dplyr::filter() slices them
    key <- forecast_data[[".key"]]
    if (is.factor(key) || is.character(key)) {
        actual_rows <- dplyr::dplyr_row_slice(forecast_data, which(key == "actual"))
        pred_rows   <- dplyr::dplyr_row_slice(forecast_data, which(key == "prediction"))
    } else {
        actual_rows <- forecast_data %>% dplyr::filter(.key == "actual")
        pred_rows   <- forecast_data %>% dplyr::filter(.key == "prediction")
    }

    ret <- new_residual_tbl(actual_rows, pred_rows, idx_var_text)

    if (!is.null(id_var_text)) {
        kept_cols <- setdiff(names(pred_rows), c(".key", ".index", ".value"))
        ids <- if (id_var_text %in% kept_cols) {
            pred_rows[[id_var_text]]
        } else {
            dplyr::pull(test_data, !! rlang::ensym(id_var_text))
        }
        if (is_tbl_df_class(ret) && !id_var_text %in% names(ret) &&
            is.atomic(ids) && !is.null(ids) && length(ids) == nrow(ret)) {
            ret[[id_var_text]] <- ids
        } else {
            ret <- ret %>%
                dplyr::mutate(!! rlang::ensym(id_var_text) := .env$ids)
        }
    }

    return(ret)

}

# The calibration rows
#   tibble::tibble(
#       !!idx_var_text := pred_rows$.index,
#       .actual         = actual_rows$.value,
#       .prediction     = pred_rows$.value
#   ) %>%
#       dplyr::mutate(.residuals = .actual - .prediction)
# built directly when the three columns exist, have the same size and the
# names are valid. Other inputs use these calls with these expressions, which
# recycle or give their errors.
new_residual_tbl <- function(actual_rows, pred_rows, idx_var_text) {

    index      <- pred_rows[[".index"]]
    actual     <- actual_rows[[".value"]]
    prediction <- pred_rows[[".value"]]

    nms <- c(idx_var_text, ".actual", ".prediction", ".residuals")
    direct <- length(idx_var_text) == 1 && is_check_unique_names(nms) &&
        is.numeric(actual) && is.numeric(prediction) &&
        is.atomic(index) && !is.null(index) &&
        length(actual) == length(prediction) && length(index) == length(prediction)

    if (!direct) {
        return(
            tibble::tibble(
                !!idx_var_text   := pred_rows$.index,
                .actual           = actual_rows$.value,
                .prediction       = pred_rows$.value
            ) %>%
                dplyr::mutate(
                    .residuals    = .actual - .prediction
                )
        )
    }

    tibble::new_tibble(
        stats::setNames(list(index, actual, prediction, actual - prediction), nms),
        nrow = length(prediction)
    )
}

# Recipe steps of a workflow that change the outcome's values on new data in a
# way that predictions do not undo: outlier cleaning, imputation and
# smoothing that overwrites the column. Calibration and forecast actuals come
# from the processed outcome, so these steps clean the test actuals. Steps with
# skip = TRUE only run on the training data. Invertible transforms such as
# step_log() are intended: predictions are on the same scale.
#
# Returns the workflow's blueprint, its outcome name and, for each recipe
# step, whether it is such a step. NULL for models without a recipe.
outcome_cleaning_info <- function(object) {

    if (!inherits(object, "workflow")) return(NULL)

    mld <- tryCatch(workflows::extract_mold(object), error = function(e) NULL)
    rec <- mld$blueprint$recipe
    if (!inherits(rec, "recipe")) return(NULL)

    y_var <- names(mld$outcomes)

    cleans_outcome <- function(step) {
        cls <- class(step)[1]
        cleaning <- grepl("impute", cls) ||
            cls == "step_ts_clean" ||
            (cls %in% c("step_smooth", "step_slidify") && is.null(step$names))
        if (!cleaning || isTRUE(step$skip)) return(FALSE)
        terms <- tryCatch(recipes::tidy(step)$terms, error = function(e) character(0))
        any(y_var %in% terms)
    }

    list(
        blueprint = mld$blueprint,
        y_var     = y_var,
        cleaning  = purrr::map_lgl(rec$steps, cleans_outcome)
    )
}

# Class names of the steps found by outcome_cleaning_info()
outcome_cleaning_steps <- function(object) {

    info <- outcome_cleaning_info(object)
    if (is.null(info) || !any(info$cleaning)) return(character(0))

    steps <- info$blueprint$recipe$steps[info$cleaning]
    unique(purrr::map_chr(steps, function(step) class(step)[1]))
}

# Number of rows of `data` whose actual value the cleaning steps changed, or
# NA when the actual values cannot be compared with the outcome of `data`.
#
# `actual` holds the processed outcome as the user gets it: the `.actual`
# column of the calibration data or the values of the forecast's actual rows.
# With `recipe_order = TRUE` these are in the order in which the recipe
# returns the rows of `data`, which can differ from the order of `data`
# (step_arrange()). The rows are matched with forged_row_map(). With
# `recipe_order = FALSE` (stored fitted values) they are in the order of
# `data`, and are compared only when the recipe keeps the rows in place.
# Without `actual`, `data` is processed here as the forecast does for its
# actual rows.
#
# The actual values are first compared with the outcome of `data`. When they
# differ, other steps may have transformed the outcome (step_log()), so the
# count comes from a comparison with the outcome processed with the cleaning
# steps skipped.
outcome_cleaning_changes <- function(object, data, actual = NULL, recipe_order = TRUE) {

    info <- outcome_cleaning_info(object)
    if (is.null(info) || !any(info$cleaning)) return(0L)

    y_var <- info$y_var
    if (!is.data.frame(data) || length(y_var) != 1 || !y_var %in% names(data)) return(NA_integer_)
    n <- nrow(data)

    # Processed outcome of `data`, and the row of `data` behind each value.
    # NULL when the recipe adds or removes rows, or the rows cannot be matched.
    forge_outcome <- function(blueprint) {
        forged <- tryCatch(
            suppressWarnings(suppressMessages(hardhat::forge(data, blueprint, outcomes = TRUE))),
            error = function(e) NULL
        )
        if (is.null(forged) || nrow(forged$outcomes) != n) return(NULL)
        ts_col <- timetk::tk_get_timeseries_variables(forged$predictors)[1]
        map    <- forged_row_map(data, forged$predictors, ts_col, blueprint)
        if (is.null(map)) return(NULL)
        list(values = forged$outcomes[[1]], map = as.integer(map))
    }

    processed <- forge_outcome(info$blueprint)
    if (is.null(processed)) return(NA_integer_)
    map <- processed$map

    if (is.null(actual)) actual <- processed$values
    if (length(actual) != n) return(NA_integer_)
    if (!recipe_order && !identical(map, seq_len(n))) return(NA_integer_)

    if (!any(outcome_values_differ(actual, data[[y_var]][map]))) return(0L)

    blueprint_plain <- info$blueprint
    blueprint_plain$recipe$steps[info$cleaning] <- purrr::map(
        blueprint_plain$recipe$steps[info$cleaning],
        function(step) {
            step$skip <- TRUE
            step
        }
    )
    plain <- forge_outcome(blueprint_plain)
    if (is.null(plain)) return(NA_integer_)

    plain_rows <- match(map, plain$map)
    if (anyNA(plain_rows)) return(NA_integer_)
    reference <- plain$values[plain_rows]

    as.integer(sum(outcome_values_differ(actual, reference)))
}

# Element-wise: TRUE where two outcome vectors differ. Missing values differ
# from any value; numbers are compared with a small relative tolerance.
outcome_values_differ <- function(x, y) {

    na_x <- is.na(x)
    na_y <- is.na(y)
    both <- !na_x & !na_y
    out  <- na_x != na_y

    if (is.numeric(x) && is.numeric(y)) {
        x <- as.numeric(x[both])
        y <- as.numeric(y[both])
        close <- is.finite(x) & is.finite(y) &
            abs(x - y) <= sqrt(.Machine$double.eps) * pmax(abs(x), abs(y))
        out[both] <- !(x == y | close)
    } else {
        out[both] <- as.character(x[both]) != as.character(y[both])
    }

    out
}

# One warning for the models whose recipe steps clean the outcome of new data
# and changed the actual values of `data`. The steps are named. Models whose
# actual values cannot be compared with `data` (see outcome_cleaning_changes())
# are listed as steps that can change the outcome.
#
# `actual` is NULL, or a list with each model's actual values; `recipe_order`
# is NULL (all TRUE) or a logical vector, one per model. `data_name` names
# `data` in the message, and `result` says which output is affected.
warn_outcome_cleaning_steps <- function(models, model_ids, data, data_name, result,
                                        actual = NULL, recipe_order = NULL) {

    steps <- purrr::map(models, function(m) tryCatch(outcome_cleaning_steps(m), error = function(e) character(0)))
    found <- which(lengths(steps) > 0)
    if (length(found) == 0) return(invisible(NULL))

    changes <- purrr::map_int(found, function(i) {
        tryCatch(
            outcome_cleaning_changes(
                models[[i]], data,
                actual       = actual[[i]],
                recipe_order = if (is.null(recipe_order)) TRUE else recipe_order[[i]]
            ),
            error = function(e) NA_integer_
        )
    })

    changed <- !is.na(changes) & changes > 0
    unknown <- is.na(changes)
    if (!any(changed | unknown)) return(invisible(NULL))

    step_text <- purrr::map_chr(steps[found], function(x) paste0(x, "()", collapse = ", "))
    lines <- paste0("Model ", model_ids[found], ": ", step_text)
    lines[changed] <- paste0(lines[changed], " changed ", changes[changed], " of ", nrow(data), " values")
    not_compared <- paste0(
        "The actual values could not be compared with the outcome of `", data_name,
        "`, for example because the recipe adds or removes rows."
    )

    if (any(changed)) {
        lines[unknown] <- paste0(lines[unknown], " can change values (not compared)")
        header <- "Recipe steps changed the outcome of new data, so some actual values are not the observed ones:"
        notes  <- if (any(unknown)) c(i = not_compared) else character(0)
    } else {
        header <- "Recipe steps can change the outcome of new data, so the actual values may not be the observed ones:"
        notes  <- c(i = not_compared)
    }
    lines <- lines[changed | unknown]

    rlang::warn(c(
        header,
        stats::setNames(lines, rep("*", length(lines))),
        notes,
        i = result,
        i = "Set `skip = TRUE` on these steps so that only the training data is processed."
    ))

    invisible(NULL)
}

# Classes of the skip = TRUE recipe steps that put the outcome on another scale,
# such as step_log(value, skip = TRUE). They ran on the training data, so the
# predictions are on the new scale, but the actual values of `data` are not.
# Steps that clean the outcome or remove rows keep the scale and are left out.
skipped_outcome_steps <- function(object, data) {

    if (!inherits(object, "workflow")) return(character(0))

    mld       <- get_workflow_mold(object)
    blueprint <- mld$blueprint
    y_var     <- names(mld$outcomes)
    if (!inherits(blueprint$recipe, "recipe") || length(y_var) != 1 ||
        !y_var %in% names(data) || !is.numeric(data[[y_var]])) {
        return(character(0))
    }

    steps     <- blueprint$recipe$steps
    candidate <- which(purrr::map_lgl(steps, function(step) {
        isTRUE(step$skip) && !is_scale_keeping_step(step)
    }))
    if (length(candidate) == 0) return(character(0))

    outcome_with <- function(run) {
        blueprint$recipe$steps[run] <- lapply(steps[run], function(step) {
            step$skip <- FALSE
            step
        })
        tryCatch(
            suppressWarnings(suppressMessages(
                hardhat::forge(data, blueprint, outcomes = TRUE)$outcomes[[1]]
            )),
            error = function(e) NULL
        )
    }

    as_given <- outcome_with(integer(0))
    if (!is.numeric(as_given)) return(character(0))
    changes <- purrr::map_lgl(candidate, function(i) {
        run <- outcome_with(i)
        is.numeric(run) && has_other_values(run, as_given)
    })
    unique(purrr::map_chr(steps[candidate[changes]], function(step) class(step)[1]))
}

# One warning for the models with such steps. `result` says what is affected.
warn_skipped_outcome_steps <- function(models, model_ids, data, result) {

    steps <- purrr::map(models, function(m) {
        tryCatch(skipped_outcome_steps(m, data), error = function(e) character(0))
    })
    found <- lengths(steps) > 0
    if (!any(found)) return(invisible(NULL))

    lines <- paste0("Model ", model_ids[found], ": ", purrr::map_chr(steps[found], function(x) {
        paste0(x, "()", collapse = ", ")
    }))
    rlang::warn(c(
        "Recipe steps with `skip = TRUE` transformed the outcome of the training data only, so the predictions and the actual values can be on different scales:",
        stats::setNames(lines, rep("*", length(lines))),
        "x" = result,
        "i" = "Set `skip = FALSE` on these steps, or transform the outcome in the data before you fit the model."
    ), class = "fc_outcome_step_skipped")
    invisible(NULL)
}

# Extras of an fcflow bridge inside a model_fit or a workflow
stored_bridge_extras <- function(object) {
    fit_obj <- if (inherits(object, "workflow")) object$fit$fit else object
    fit_obj$fit$extras
}

# Grouped naive, snaive or window model
is_grouped_baseline <- function(object) {
    fit_obj <- if (inherits(object, "workflow")) object$fit$fit else object
    inherits(fit_obj$fit, c("naive_fit_impl", "snaive_fit_impl", "window_function_fit_impl")) &&
        isTRUE(stored_bridge_extras(object)$is_grouped)
}

fc_residuals_to_calibration <- function(residuals_data, .type = "Test") {

    # Return nested calibration tbl
    tibble::new_tibble(
        list(.type = .type, .calibration_data = list(residuals_data)),
        nrow = 1L
    )

}

calc_residuals <- function(object, test_data = NULL, id = NULL, ...) {

    model_fit <- object

    # Training Metrics
    train_metrics_tbl <- tibble::tibble()

    # Testing Metrics
    test_metrics_tbl <- tibble::tibble()

    # CALIBRATION -----
    if (!is.null(test_data)) {

        idx_var_text <- timetk::tk_get_timeseries_variables(test_data)[1]

        if (is_fc_model(object)) {
            # Is fcflow Object

            residual_tbl <- pull_fc_residuals(object)
            residual_nms <- names(residual_tbl)
            if (is_tbl_df_class(residual_tbl) && sum(residual_nms == ".fitted") == 1 &&
                !".prediction" %in% residual_nms) {
                names(residual_tbl)[residual_nms == ".fitted"] <- ".prediction"
            } else {
                residual_tbl <- residual_tbl %>%
                    dplyr::rename(.prediction = .fitted)
            }

            idx_resid <- timetk::tk_index(residual_tbl)
            idx_test  <- timetk::tk_index(test_data)

            is_panel  <- anyDuplicated(idx_resid) > 0
            same_rows <- length(idx_test) == length(idx_resid) && isTRUE(all(idx_test == idx_resid))
            in_dates  <- all(idx_test %in% idx_resid)

            if (is_grouped_baseline(object)) {

                # Grouped naive, snaive and window models: decide row by row,
                # using each series' last training date (see calibrate_grouped_baseline)
                test_metrics_tbl <- calibrate_grouped_baseline(
                    object       = object,
                    test_data    = test_data,
                    id           = id,
                    idx_var_text = idx_var_text,
                    residual_tbl = residual_tbl,
                    in_dates     = in_dates
                )

            } else {

                # Other bridges reuse stored fitted values only when each
                # test_data row maps to a stored row: a single series is matched
                # on date. Panel models (stored dates repeat) are predicted,
                # unless test_data has the training dates in training order and
                # no `id` is requested. The residuals are then the stored ones,
                # and no id has to be attached to them by position.
                use_stored <- in_dates && (!is_panel || (same_rows && is.null(id)))

                if (use_stored) {
                    # Can use Stored Residuals

                    if (!is_panel) {
                        # One row per test_data row, matched on date
                        key_tbl <- tibble::tibble(!! idx_var_text := idx_test)
                        residual_tbl <- key_tbl %>%
                            dplyr::left_join(residual_tbl, by = idx_var_text, multiple = "first")
                    }
                    # (a panel with same_rows keeps every stored row in training order)

                    warn_other_actuals(object, test_data, residual_tbl$.actual)

                    # Recompute residuals on the data scale. Some bridges store
                    # residuals on a relative or Box-Cox scale (multiplicative ETS,
                    # smooth/ADAM, stlm, ARIMA with lambda), which made the intervals
                    # far too narrow.
                    residual_tbl <- residual_tbl %>%
                        dplyr::mutate(.residuals = .actual - .prediction)

                    if (nrow(residual_tbl) > 0 && all(is.na(residual_tbl$.prediction))) {
                        model_desc <- tryCatch(get_model_description(object), error = function(e) "A model")
                        rlang::warn(paste0(
                            model_desc, " has no in-sample fitted values for the calibration dates, ",
                            "so its residuals, accuracy and intervals are NA. Calibrate on data the ",
                            "model was not trained on."
                        ))
                    }

                    if (!is.null(id)) {
                        residual_tbl <- residual_tbl %>%
                            dplyr::mutate(!! rlang::ensym(id) := .env$test_data %>% dplyr::pull(!! rlang::ensym(id)))
                    }

                    test_metrics_tbl <- residual_tbl %>%
                        fc_residuals_to_calibration(.type = "Fitted")
                } else {
                    # Cannot use Stored Residuals
                    test_metrics_tbl <- calc_residuals_by_prediction(object, test_data, idx_var_text, id)
                }
            }
        } else {
            # Not fcflow object
            test_metrics_tbl <- calc_residuals_by_prediction(object, test_data, idx_var_text, id)
        }

    }

    metrics_tbl <- dplyr::bind_rows(train_metrics_tbl, test_metrics_tbl)

    return(metrics_tbl)
}


# In-sample calibration compares the stored fitted values with the stored
# training outcome. Warn when test_data has other values for these dates: a
# revised series, or another series with the same dates.
warn_other_actuals <- function(object, test_data, stored) {

    given <- tryCatch(suppressWarnings(suppressMessages(model_outcome(object, test_data))), error = function(e) NULL)
    if (!is.numeric(given) || !is.numeric(stored) || length(given) != length(stored)) return(invisible(NULL))

    both  <- !is.na(given) & !is.na(stored)
    n_off <- sum(outcome_values_differ(given[both], stored[both]))
    if (n_off == 0) return(invisible(NULL))

    model_desc <- tryCatch(get_model_description(object), error = function(e) "A model")
    rlang::warn(c(
        paste0(model_desc, " was trained on the dates of `new_data`, but with other outcome values in ", n_off, " of ", sum(both), " rows."),
        "x" = "The calibration uses the training values and the stored fitted values, not the outcome of `new_data`.",
        "i" = "Calibrate on the series the model was trained on, or refit the model with `fc_refit()`."
    ), class = "fc_other_actuals")
    invisible(NULL)
}

# The outcome of `data` as the model sees it, one value per row, or NULL when
# this cannot be told
model_outcome <- function(object, data) {

    if (inherits(object, "workflow")) {
        mld   <- get_workflow_mold(object)
        steps <- mld$blueprint$recipe$steps
        # The training outcome also went through the steps with skip = TRUE
        if (any(purrr::map_lgl(steps, ~ isTRUE(.x$skip) || is_row_order_step(.x)))) return(NULL)
        forged <- hardhat::forge(data, mld$blueprint, outcomes = TRUE)
        if (nrow(forged$outcomes) != nrow(data)) return(NULL)
        return(check_forged_outcome(forged, data, mld)$outcomes[[1]])
    }

    if (length(object$preproc$y_var) == 0) return(NULL)
    nm <- outcome_column(object, data)
    if (!nm %in% names(data)) return(NULL)
    form <- find_formula(object$preproc)
    if (is.null(rlang::f_lhs(form)) || is_unchanged_outcome(rlang::f_lhs(form), rlang::sym(nm), data)) {
        return(data[[nm]])
    }
    transform_outcome(form, data, nm, training_outcome(object))
}

# Calibration data from predictions of test_data ("Test")
calc_residuals_by_prediction <- function(object, test_data, idx_var_text, id) {

    # keep_data returns the columns of test_data in the order of the
    # forecast rows, so each id stays with its row when a recipe reorders
    # them. Columns of test_data named like the forecast columns would clash.
    keep_ids <- !is.null(id) && !any(c(".key", ".index", ".value") %in% names(test_data))

    forecast_tbl <- tryCatch(
        fc_model_forecast(
            object,
            new_data      = test_data,
            actual_data   = test_data,
            keep_data     = keep_ids
        ),
        fc_keep_data_unmatched = function(e) {
            rlang::abort(c(
                "`fc_calibrate()` could not match the calibration rows to the rows of `new_data`, so the `id` of each row is unknown.",
                i = "The recipe removed, added or reordered rows of `new_data`, and they could not be matched by their missing values, by date or by row number.",
                i = "Calibrate without `id`, or sort and filter `new_data` the way the recipe does."
            ))
        }
    )

    # A recipe can drop rows (step_naomit() with skip = FALSE). Their actual
    # values are kept, but there is no prediction to compare them with.
    key    <- forecast_tbl$.key
    n_act  <- sum(key == "actual")
    n_pred <- sum(key == "prediction")
    if (n_act != n_pred) {
        maps  <- attr(forecast_tbl, "fc_row_maps", exact = TRUE)
        pairs <- match(maps$prediction, maps$actual)
        if (is.null(maps) || n_act != length(maps$actual) || n_pred != length(maps$prediction) || anyNA(pairs)) {
            rlang::abort(c(
                "`fc_calibrate()` could not pair the predictions with the actual values.",
                x = paste0("The recipe gives ", n_pred, " predictions and ", n_act, " actual values for ", nrow(test_data), " rows of `new_data`."),
                i = "Filter or impute `new_data` before calibrating instead of in the recipe."
            ))
        }
        rlang::warn(paste0(
            "The recipe removed ", nrow(test_data) - n_pred, " of ", nrow(test_data),
            " rows of `new_data`. The calibration leaves them out."
        ), class = "fc_calibration_rows_removed")
        forecast_tbl <- dplyr::bind_rows(
            dplyr::dplyr_row_slice(forecast_tbl, which(key == "actual")[pairs]),
            dplyr::dplyr_row_slice(forecast_tbl, which(key == "prediction"))
        )
        test_data <- test_data[maps$prediction, , drop = FALSE]
    }

    forecast_tbl %>%
        fc_model_forecast_to_residuals(
            test_data    = test_data,
            idx_var_text = idx_var_text,
            id_var_text  = id
        ) %>%
        fc_residuals_to_calibration(.type = "Test")
}

# Ids of test_data rows as the model saw them. A workflow's recipe can rename
# or transform the id (for example step_normalize on a numeric id), so the
# rows are passed through the stored blueprint first.
grouped_baseline_test_ids <- function(object, test_data, id_col) {
    if (inherits(object, "workflow")) {
        forged <- tryCatch(
            hardhat::forge(test_data, workflows::extract_mold(object)$blueprint, outcomes = TRUE)$predictors,
            error = function(e) NULL
        )
        if (!is.null(forged) && id_col %in% names(forged) && nrow(forged) == nrow(test_data)) {
            return(as.character(forged[[id_col]]))
        }
    }
    if (id_col %in% names(test_data)) return(as.character(test_data[[id_col]]))
    NULL
}

# Last training date of each series, keyed by the model's id values
grouped_baseline_last_dates <- function(object, residual_tbl) {
    extras  <- stored_bridge_extras(object)
    idx_col <- names(residual_tbl)[1]

    if (!is.null(extras$id_values) && length(extras$id_values) == nrow(residual_tbl)) {
        series <- as.character(extras$id_values)
        dates  <- residual_tbl[[idx_col]]
    } else {
        # Fits made before ids were saved: naive and snaive keep each series'
        # last rows, with id and date, in model_1
        fit_obj <- if (inherits(object, "workflow")) object$fit$fit else object
        m1      <- fit_obj$fit$models$model_1
        if (!is.data.frame(m1) || !all(c(extras$id, extras$idx_column) %in% names(m1))) return(NULL)
        series <- as.character(m1[[extras$id]])
        dates  <- m1[[extras$idx_column]]
    }

    last <- tapply(seq_along(series), factor(series, exclude = NULL), function(i) i[which.max(dates[i])])
    tibble::tibble(.series = names(last), .last = dates[unlist(last)])
}

# In-sample calibration of grouped naive, snaive and window models. These
# models forecast from the end of each series whatever the date, so a row
# inside its own series' training data must use the stored one-step fitted
# value. Each row is checked against its own series' last training date:
# - rows inside it take the stored fitted value for (date, id), or NA when
#   the model has none (fits made before ids were saved, rows dropped at fit);
# - rows after it are predicted.
calibrate_grouped_baseline <- function(object, test_data, id, idx_var_text, residual_tbl, in_dates) {

    extras   <- stored_bridge_extras(object)
    idx_test <- timetk::tk_index(test_data)

    test_ids <- grouped_baseline_test_ids(object, test_data, extras$id)
    last_tbl <- grouped_baseline_last_dates(object, residual_tbl)
    has_ids  <- !is.null(extras$id_values) && length(extras$id_values) == nrow(residual_tbl)

    unmatched_msg <- paste0(
        "The series ids in new_data could not be matched to the stored fitted values of ",
        "this grouped naive or window model, so in-sample predictions are NA. "
    )

    known <- !is.null(test_ids) && !is.null(last_tbl) &&
        identical(class(idx_test), class(last_tbl$.last)) &&
        any(test_ids %in% last_tbl$.series)

    if (!known) {
        cal_tbl <- calc_residuals_by_prediction(object, test_data, idx_var_text, id)
        if (in_dates) {
            rlang::warn(paste0(unmatched_msg, "Refit the model with this version."))
            cal_tbl$.calibration_data[[1]] <- cal_tbl$.calibration_data[[1]] %>%
                dplyr::mutate(.prediction = NA_real_, .residuals = NA_real_)
        }
        return(cal_tbl)
    }

    last_by_row <- last_tbl$.last[match(test_ids, last_tbl$.series)]
    in_sample   <- !is.na(last_by_row) & idx_test <= last_by_row

    if (!any(in_sample)) return(calc_residuals_by_prediction(object, test_data, idx_var_text, id))

    if (has_ids) {
        key_tbl <- tibble::tibble(.date = idx_test, .series = test_ids)
        stored_tbl <- tibble::tibble(
            .date       = residual_tbl[[1]],
            .series     = as.character(extras$id_values),
            .stored_act = residual_tbl$.actual,
            .stored     = residual_tbl$.prediction
        )
        stored <- key_tbl %>%
            dplyr::left_join(stored_tbl, by = c(".date", ".series"), multiple = "first")
    } else {
        rlang::warn(paste0(unmatched_msg, "The model was fit before ids were saved; refit it."))
        stored <- NULL
    }

    if (all(in_sample) && has_ids) {
        cal_data <- tibble::tibble(
            !! idx_var_text := idx_test,
            .actual          = stored$.stored_act,
            .prediction      = stored$.stored
        ) %>%
            dplyr::mutate(.residuals = .actual - .prediction)
        if (!is.null(id)) cal_data[[id]] <- test_data[[id]]
        return(fc_residuals_to_calibration(cal_data, .type = "Fitted"))
    }

    cal_tbl  <- calc_residuals_by_prediction(object, test_data, idx_var_text, id)
    cal_data <- cal_tbl$.calibration_data[[1]]

    cal_data$.prediction[in_sample] <- if (is.null(stored)) NA_real_ else stored$.stored[in_sample]
    if (any(!in_sample)) {
        # Positional (seasonal) forecasts must start at the first out-of-sample row
        oos_tbl <- calc_residuals_by_prediction(object, test_data[!in_sample, , drop = FALSE], idx_var_text, NULL)
        cal_data$.prediction[!in_sample] <- oos_tbl$.calibration_data[[1]]$.prediction
    }
    cal_data$.residuals <- cal_data$.actual - cal_data$.prediction
    cal_tbl$.calibration_data[[1]] <- cal_data

    if (all(in_sample)) cal_tbl$.type <- "Fitted"

    cal_tbl
}
