# FCFLOW CALIBRATE ----

#' Calibrate models on out-of-sample data
#'
#' Computes predictions and residuals on data that the models were not trained on.
#' [fc_accuracy()] uses them for its metrics and [fc_forecast()] for its confidence intervals.
#'
#' @param object One of:
#' 1. A Model Table created with [fc_table()]
#' 2. A fitted workflow
#' 3. A fitted parsnip model
#' @param new_data Either:
#'  - A test set: a tibble with dates and actual values.
#'  - Resamples with several forecast origins, such as those of [timetk::time_series_cv()].
#'    See Calibrating on Resamples.
#' @param id The name of the column that identifies each time series, as a string.
#'  It cannot be named `.actual`, `.prediction` or `.residuals`.
#' @param quiet Hide errors (`TRUE`, the default), or display them as they occur?
#' @param ... Not used. `fc_calibrate()` ignores arguments given here, with a warning.
#'  Interval settings such as `conf_interval` are arguments of [fc_forecast()].
#' @param control Verbosity and parallel processing of the refits. Used with resamples only.
#'  See [control_refit()].
#' @param date_var The name of the date column of the rows, as a string, such as `"date"`.
#'  `NULL` (the default) keeps the choice made earlier, if any. See the section "The date
#'  column".
#'
#' @return A Model Table (`fc_tbl`) with two more columns:
#'
#' - `.type`: "Test" for predictions on `new_data`, "Fitted" for the fitted values stored when
#'   the model was trained, or `NA` for a model that failed.
#' - `.calibration_data`: A tibble per model with the date column, `.actual`, `.prediction`
#'   and `.residuals`, plus the `id` column if you give one.
#'
#' @details
#'
#' `fc_calibrate()` converts a workflow or parsnip model to a Model Table first. Models that fail
#' to calibrate stay in the table, with a warning. If all models fail, it stops with an error.
#'
#' __Actual Values of Workflows__
#'
#' For a workflow, `.actual` is the outcome after the recipe is applied to `new_data`, so
#' actuals and predictions are on the same scale (for example after `step_log()`).
#'
#' Recipe steps that clean the outcome, such as `step_ts_clean()`, imputation or smoothing,
#' also clean the test actuals, which makes accuracy and intervals look better than they are.
#' `fc_calibrate()` then warns, names the steps and counts the changed values. If it cannot
#' compare the values with `new_data`, it warns that the steps can change them. Set
#' `skip = TRUE` on these steps to clean only the training data.
#'
#' Each model is calibrated on the scale it was trained on. In a table with a model of the
#' value and one with `step_log()` or the formula `log(value) ~ date`, the errors of the two
#' cannot be compared. [fc_accuracy()], [fc_forecast()] and [fc_nested_select_best()] warn about
#' models with different actual values for the same rows. They do not back-transform.
#'
#' With `id`, a model fails when the recipe removes or reorders rows and `fc_calibrate()` cannot
#' match them to `new_data` (see Keep Data in [fc_forecast()]).
#'
#' __Calibrating on Resamples__
#'
#' If you pass resamples as `new_data`, `fc_calibrate()` refits each model on the analysis rows
#' of every resample, as [fc_refit()] does, and predicts its assessment rows. This backtest
#' (rolling-origin evaluation) takes one fit per model and resample. The models in the table
#' stay as they are.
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
#' Several resamples make intervals more reliable. They do not always lead you to a better
#' model than one test set does. Overlapping resamples add less information than their number
#' suggests, because their errors are related.
#'
#' __Calibrating After a Refit__
#'
#' `fc_calibrate()` warns when a test set has dates within the data passed to [fc_refit()]: the
#' refit models were trained on those rows, so the residuals are in-sample. For panel data, it
#' compares each row with the dates of its own series (each value of the character, factor and
#' whole-number columns of the refit data).
#'
#' @section The date column:
#'
#' Each row of a calibration or forecast has a date. Without `date_var`, predicted rows get
#' the first date column after the recipe, and actual rows a date column of the data. These
#' can be the wrong date, or two different ones, and there is no warning.
#'
#' Use `date_var` when:
#'
#' - the data has more than one date column, such as a load or launch date, or
#' - the recipe makes a new date, such as `due = date + 30`, or it removes, renames or converts
#'   the date of the rows.
#'
#' It names the column to use for all rows:
#'
#' - If the data has this date column, each row gets its value in the data. Changes that the
#'   recipe makes to it do not show.
#' - Otherwise, each row gets the column of this name that the recipe makes, for example a
#'   date made from text.
#'
#' The column has to be a date or date-time in the data, or after the recipe. fcflow does not
#' convert text, factors or numbers. It stops with an error of class `fc_date_var_not_a_date`,
#' which says how to convert the column before you make the recipe and fit the model, such as
#' `data$date <- as.Date(data$date)`. If one model of a table does not have the date, the function
#' stops for the whole table and names the model.
#'
#' `date_var` does not change what the model predicts for given data. With `h`,
#' [fc_forecast()] extends the dates of this column. Each model keeps the name, also when you
#' save, combine or refit it. Give `date_var` again to replace it. If you change it after the
#' calibration, calibrate again. A model that [update_fc_model()] puts in its place does not
#' get the name.
#'
#' A forecast has one set of actual rows for all models. They get the dates of the first model.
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
#'     fc_calibrate(
#'         new_data = testing(splits)
#'     )
#'
#' # Accuracy
#'
#' calibration_tbl %>%
#'     fc_accuracy()
#'
#' # Forecast
#'
#' calibration_tbl %>%
#'     fc_forecast(
#'         new_data    = testing(splits),
#'         actual_data = m750
#'     )
#'
#' # Name the date column
#'
#' # This recipe makes a second date and removes the first one. Without `date_var`, the
#' # forecast would show the dates in `due`.
#' recipe_due <- recipes::recipe(value ~ date, training(splits)) %>%
#'     recipes::step_mutate(due = date + 30) %>%
#'     recipes::step_rm(date)
#'
#' workflows::workflow() %>%
#'     workflows::add_recipe(recipe_due) %>%
#'     workflows::add_model(linear_reg() %>% set_engine("lm")) %>%
#'     fit(training(splits)) %>%
#'     fc_table() %>%
#'     fc_calibrate(testing(splits), date_var = "date") %>%
#'     fc_forecast(new_data = testing(splits), actual_data = m750)
#'
#' # Several forecast origins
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
                                quiet = TRUE, ..., control = control_refit(), date_var = NULL) {

    # Checks
    check_date_var_arg(date_var)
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

        if (id %in% c(".actual", ".prediction", ".residuals")) {
            cli::cli_abort(c(
                "`id` cannot be named {.val {id}}: the calibration data has a column with this name.",
                i = "Rename the column in `new_data`, and in the training data if the models use it."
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
                                        quiet = TRUE, ..., control = control_refit(), date_var = NULL) {
    cli::cli_abort(c(
        x = "Received an object of class: {.obj_type_friendly {object}}.",
        i = "Expected an object of class:",
        "1. 'workflow' - That has been fitted (trained).",
        "2. 'model_fit' - A fitted parsnip model.",
        "3. 'fc_tbl' - A Model Table made with 'fc_table()'."))
}

#' @export
fc_calibrate.fc_tbl <- function(object, new_data, id = NULL,
                                             quiet = TRUE, ..., control = control_refit(), date_var = NULL) {
    if (!is.null(date_var)) object$.model <- set_named_dates(object$.model, date_var)
    check_named_dates(
        object$.model, if (is_resamples(new_data)) new_data$splits[[1]]$data else new_data, "new_data",
        model_ids = object$.model_id
    )

    if (is_resamples(new_data)) {
        return(calibrate_on_resamples(object, new_data, id = id, quiet = quiet, control = control))
    }

    data <- object

    new_data <- table_index_first(data$.model, posixlt_to_posixct(new_data))

    # After fc_refit(), warn when new_data overlaps the refit data
    refit_info <- attr(object, "fc_refit")
    warn_calibration_in_refit_data(new_data, refit_info, data$.model)
    refit_data <- purrr::compact(purrr::map(refit_info$parts %||% list(refit_info), "training_rows"))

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
            test_data  = new_data,
            id         = id,
            refit_data = refit_data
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
    ret$.calibration_data[calibrated] <- purrr::map2(
        ret$.model[calibrated], ret$.calibration_data[calibrated], keep_data_dates, data = new_data
    )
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
                                           quiet = TRUE, ..., control = control_refit(), date_var = NULL) {
    rlang::abort("Model spec must be trained using the 'fit()' function.")
}

#' @export
fc_calibrate.model_fit <- function(object, new_data, id = NULL,
                                          quiet = TRUE, ..., control = control_refit(), date_var = NULL) {

    ret <- fc_table(object) %>%
        fc_calibrate(new_data = new_data, id = id, quiet = quiet, control = control, date_var = date_var)

    message("Converting to Model Table.")

    return(ret)

}

#' @export
fc_calibrate.workflow <- function(object, new_data, id = NULL,
                                         quiet = TRUE, ..., control = control_refit(), date_var = NULL) {

    # Checks
    if (!object$trained) {
        rlang::abort("Workflow must be trained using the 'fit()' function.")
    }

    ret <- fc_table(object) %>%
        fc_calibrate(new_data = new_data, id = id, quiet = quiet, control = control, date_var = date_var)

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
        # keep_data renames a column that is named like a forecast column
        kept_id   <- kept_column_name(id_var_text, names(test_data))
        kept_cols <- setdiff(names(pred_rows), c(".key", ".index", ".value"))
        ids <- if (kept_id %in% kept_cols) {
            pred_rows[[kept_id]]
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

    list(
        blueprint = mld$blueprint,
        y_var     = y_var,
        cleaning  = purrr::map_lgl(rec$steps, cleans_outcome, y_var = y_var)
    )
}

cleans_outcome <- function(step, y_var) {
    cls <- class(step)[1]
    cleaning <- grepl("impute", cls) ||
        cls == "step_ts_clean" ||
        (cls %in% c("step_smooth", "step_slidify") && is.null(step$names))
    if (!cleaning || isTRUE(step$skip)) return(FALSE)
    terms <- tryCatch(recipes::tidy(step)$terms, error = function(e) character(0))
    any(y_var %in% terms)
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
        ts_col <- row_date_name(forged$predictors)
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

# One warning for a table whose models have the outcome on different scales, such
# as value and log(value). Each model is calibrated on the scale it was trained
# on, so nothing is wrong with its own results, but they cannot be compared with
# those of the others. `result` says what is affected.
#
# The models are those with other actual values for the same rows. Data that
# differs (a table of models calibrated on several series, or a revised series),
# cleaned values and dropped rows also give other values, so the recipes or
# formulas have to transform the outcome in another way as well.
warn_outcome_scales <- function(models, model_ids, calibration_data, result) {

    pairs <- outcome_scale_pairs(models, calibration_data)
    if (length(pairs) == 0) return(invisible(NULL))

    rows   <- sort(unique(unlist(pairs)))
    scales <- purrr::map_chr(models[rows], function(m) paste(names(outcome_transforms(m)), collapse = ", "))
    scales[scales == ""] <- "the outcome as in the data"
    lines  <- purrr::map_chr(unique(scales), function(x) {
        ids <- model_ids[rows][scales == x]
        paste0(if (length(ids) > 1) "Models " else "Model ", paste(ids, collapse = ", "), ": ", x)
    })
    if (length(lines) == 1) lines <- paste(lines, "with different settings")

    rlang::warn(c(
        "The models have different actual values for the same rows, because their recipes or formulas transform the outcome in different ways:",
        stats::setNames(lines, rep("*", length(lines))),
        "x" = result,
        "i" = "Give all models the same transformation of the outcome, or compute the metrics from back-transformed predictions (see `fc_residuals()`)."
    ), class = "fc_outcome_scales")
    invisible(NULL)
}

# The pairs of models (positions in `models`) on different scales
outcome_scale_pairs <- function(models, calibration_data) {

    usable <- which(purrr::map_lgl(calibration_data, function(cal) {
        is.data.frame(cal) && nrow(cal) > 0 && is.numeric(cal[[".actual"]])
    }))
    if (length(usable) < 2) return(list())

    # Most models share their calibration rows and actual values. Only one
    # model of each such set is compared with the others.
    same_rows <- function(x, y) {
        nms <- setdiff(names(x), c(".prediction", ".residuals"))
        identical(nms, setdiff(names(y), c(".prediction", ".residuals"))) && identical(as.list(x)[nms], as.list(y)[nms])
    }
    sets <- list()
    for (i in usable) {
        k <- purrr::detect_index(sets, function(set) same_rows(calibration_data[[set[1]]], calibration_data[[i]]))
        if (k == 0) sets[[length(sets) + 1]] <- i else sets[[k]] <- c(sets[[k]], i)
    }
    if (length(sets) < 2) return(list())

    transforms <- vector("list", length(models))
    transforms[usable] <- purrr::map(models[usable], function(m) unname(outcome_transforms(m)))
    own_dates <- purrr::map_lgl(sets, function(set) {
        all(purrr::map_lgl(set, function(i) {
            name  <- names(calibration_data[[i]])[1]
            named <- named_date(models[[i]])
            if (is.null(named)) recipe_changes_dates(models[[i]], name) else name != named
        }))
    })

    pairs <- list()
    for (a in seq_along(sets)[-length(sets)]) {
        for (b in seq(a + 1, length(sets))) {
            if (!has_other_actuals(
                calibration_data[[sets[[a]][1]]], calibration_data[[sets[[b]][1]]],
                by_date = !own_dates[a] && !own_dates[b]
            )) next
            for (i in sets[[a]]) for (j in sets[[b]]) {
                # It is not known for a workflow without its mold
                if (is.null(transforms[[i]]) || is.null(transforms[[j]])) next
                if (!identical(transforms[[i]], transforms[[j]])) pairs[[length(pairs) + 1]] <- c(i, j)
            }
        }
    }
    pairs
}

# TRUE when most of the rows that two calibrations share have different actual
# values. Rows are shared when they have the same date, id and resample. Values
# of repeated dates, such as those of a panel without `id`, are compared only when
# none of them is missing. `by_date = FALSE` compares all values of a series in this
# way: a recipe that changes the dates, for example with floor_date(), gives the rows
# of a model other dates.
#
# Which of these rows belong together is not known. The values have to differ in each
# order in which they can: by size, as the rows are, and by date, where a recipe can
# have reversed the rows of a date. By size alone, one cleaned value moves the others.
has_other_actuals <- function(x, y, by_date = TRUE) {

    key_cols <- intersect(c(calibration_id_cols(x), ".resample"), names(x))
    if (!setequal(key_cols, intersect(c(calibration_id_cols(y), ".resample"), names(y)))) return(FALSE)

    dates <- comparable_dates(x[[1]], y[[1]])
    if (!by_date) dates <- list(rep(0, nrow(x)), rep(0, nrow(y)))
    if (!same_date_type(dates[[1]], dates[[2]])) return(FALSE)

    keys <- c(
        list(date = as.numeric(unlist(lapply(dates, as.numeric)))),
        lapply(rlang::set_names(key_cols), function(col) c(refit_key_string(x[[col]]), refit_key_string(y[[col]])))
    )
    rows <- tibble::tibble(
        key    = vctrs::vec_group_id(tibble::new_tibble(keys)),
        first  = rep(c(TRUE, FALSE), c(nrow(x), nrow(y))),
        date   = as.numeric(c(as.numeric(x[[1]]), as.numeric(y[[1]]))),
        actual = as.numeric(c(x[[".actual"]], y[[".actual"]]))
    )
    rows  <- rows[!is.na(rows$actual), ]
    n_key <- max(c(rows$key, 0L))
    same_count <- tabulate(rows$key[rows$first], n_key) == tabulate(rows$key[!rows$first], n_key)
    rows  <- rows[same_count[rows$key], ]

    x <- rows[rows$first, ]
    y <- rows[!rows$first, ]
    most_differ <- function(order_x, order_y = order_x) {
        a <- x$actual[order_x(x)]
        b <- y$actual[order_y(y)]
        # A zero stays zero on many scales, such as log1p(value)
        known <- a != 0 | b != 0
        any(known) && sum(outcome_values_differ(a[known], b[known])) > sum(known) / 2
    }
    by_size  <- function(z) order(z$key, z$actual)
    as_given <- function(z) order(z$key)
    in_time  <- function(z) order(z$key, z$date)
    reversed <- function(z) order(z$key, z$date, -seq_len(nrow(z)))
    most_differ(by_size) && most_differ(as_given) && most_differ(in_time) &&
        most_differ(reversed, in_time) && most_differ(in_time, reversed)
}

# How a model transforms its outcome: a text per transformation with the values
# it uses, named by its short form for messages. Empty when it does not. Steps
# that clean the outcome or change the rows are left out. NULL when the mold was
# removed from a workflow to save memory: it has the recipe or formula.
outcome_transforms <- function(object) {

    if (is.null(object)) return(character())

    if (inherits(object, "workflow")) {
        blueprint <- stored_blueprint(object)
        if (is.null(blueprint)) return(NULL)
        if (inherits(blueprint, "formula_blueprint")) return(formula_transform(blueprint$formula))
        if (!inherits(blueprint$recipe, "recipe")) return(character())
        y_var   <- names(blueprint$ptypes$outcomes)
        if (length(y_var) != 1) return(character())
        columns <- blueprint_columns(blueprint)
        steps   <- purrr::discard(blueprint$recipe$steps, function(step) {
            is_scale_keeping_step(step) || is_row_order_step(step)
        })
        found <- which(purrr::map_lgl(steps, sets_column, column = y_var, columns = columns))
        text  <- purrr::map_chr(found, function(i) outcome_step_text(steps[seq_len(i)], y_var, names(columns)))
        names(text) <- purrr::map_chr(steps[found], function(step) paste0(class(step)[1], "()"))
        return(text)
    }

    if (length(object$preproc$y_var) == 0) return(character())
    form <- find_formula(object$preproc)
    if (is.null(form) || is.null(rlang::f_lhs(form))) form <- find_formula(object$fit)
    formula_transform(form)
}

formula_transform <- function(form) {
    lhs <- if (!is.null(form)) rlang::f_lhs(form)
    if (!is.call(lhs)) return(character())
    label <- paste(rlang::expr_deparse(lhs), collapse = " ")
    stats::setNames(expression_text(lhs, rlang::f_env(form)), paste0("`", label, "`"))
}

# The columns that a recipe gets, without rows
blueprint_columns <- function(blueprint) {
    tibble::new_tibble(c(as.list(blueprint$ptypes$predictors), as.list(blueprint$ptypes$outcomes)), nrow = 0L)
}

# TRUE when a step can give the column `column` other values. A step_mutate()
# input without a name, such as across(), is run on the columns without rows to
# see which ones it sets. What cannot be told counts as TRUE.
sets_column <- function(step, column, columns) {

    if (inherits(step, "step_mutate")) {
        named <- names(step$inputs) != ""
        if (column %in% names(step$inputs)[named]) return(TRUE)
        if (all(named)) return(FALSE)
        set <- tryCatch(
            suppressWarnings(suppressMessages(names(dplyr::mutate(columns, !!!step$inputs[!named], .keep = "none")))),
            error = function(e) column
        )
        return(column %in% set)
    }

    terms <- tryCatch(suppressWarnings(recipes::tidy(step)$terms), error = function(e) NULL)
    if (column %in% terms) return(TRUE)
    # A step of another package can describe its columns in its own way
    !is_recipes_or_timetk_step(step) && (is.null(terms) || !all(terms %in% names(columns)))
}

# What the last of `steps` does to the outcome, with its settings
outcome_step_text <- function(steps, y_var, columns) {

    step <- steps[[length(steps)]]
    if (inherits(step, "step_mutate")) {
        # An earlier step_mutate() can compute a value that this one uses
        inputs <- unlist(lapply(purrr::keep(steps, inherits, "step_mutate"), function(x) as.list(x$inputs)))
        text   <- purrr::map_chr(inputs, function(x) expression_text(rlang::quo_get_expr(x), rlang::quo_get_env(x), columns))
        return(paste(c("step_mutate", names(inputs), text), collapse = " "))
    }

    # tidy() has the values estimated for the outcome, but not all arguments,
    # such as the offset of step_log()
    info <- tryCatch(as.data.frame(recipes::tidy(step)), error = function(e) NULL)
    info <- if ("terms" %in% names(info)) as.list(info[info$terms %in% y_var, setdiff(names(info), "id"), drop = FALSE])
    args <- purrr::keep(unclass(step), function(x) {
        (is.numeric(x) || is.logical(x)) && length(x) == 1 && is.null(names(x))
    })
    args <- args[setdiff(names(args), c("role", "trained", "skip"))]
    text <- purrr::map(c(info, args), function(x) if (is.numeric(x)) signif(x, 8) else as.character(x))
    # The function of step_mutate_at()
    fun  <- if (!is.null(step[["fn"]])) deparse(step[["fn"]], control = NULL)
    paste(c(class(step)[1], unlist(text), fun), collapse = " ")
}

# The text of an expression, with a hash of the objects that it uses from the
# code around it, such as `k` in value / k. Package functions under their own name
# are left out.
expression_text <- function(expr, env, columns = character()) {
    used <- purrr::map(setdiff(all.names(expr), columns), function(nm) {
        x <- tryCatch(get(nm, envir = env), error = function(e) NULL)
        if (is.null(x)) return(NULL)
        if (is.function(x)) {
            pkg <- environment(x) %||% baseenv()
            if (identical(pkg, baseenv()) || rlang::is_namespace(pkg)) {
                if (identical(get0(nm, envir = pkg), x)) return(NULL)
            }
        }
        if (is.function(x) || is.language(x)) x <- deparse(x, control = NULL)
        rlang::hash(x)
    })
    paste(c(rlang::expr_deparse(expr), unlist(used)), collapse = " ")
}

# The blueprint of a fitted workflow, or NULL when its mold was removed
stored_blueprint <- function(object) {
    tryCatch(get_workflow_mold(object)$blueprint, error = function(e) NULL)
}

# TRUE when the recipe of a model can change the dates of its rows in place
recipe_changes_dates <- function(object, date_name) {
    if (!inherits(object, "workflow")) return(FALSE)
    blueprint <- stored_blueprint(object)
    if (!inherits(blueprint$recipe, "recipe")) return(FALSE)
    columns <- blueprint_columns(blueprint)
    any(purrr::map_lgl(blueprint$recipe$steps, function(step) {
        can_estimate_outcome(step, date_name) && sets_column(step, date_name, columns)
    }))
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

# `refit_data` lists the data that the model can have been refit on, for
# raw_training_rows()
calc_residuals <- function(object, test_data = NULL, id = NULL, ..., refit_data = list()) {

    model_fit <- object

    # Training Metrics
    train_metrics_tbl <- tibble::tibble()

    # Testing Metrics
    test_metrics_tbl <- tibble::tibble()

    # CALIBRATION -----
    if (!is.null(test_data)) {

        idx_var_text <- model_index_name(object, test_data)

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

            if (is_grouped_baseline(object)) {

                # Grouped naive, snaive and window models: decide row by row,
                # using each series' last training date (see calibrate_grouped_baseline)
                test_metrics_tbl <- calibrate_grouped_baseline(
                    object       = object,
                    test_data    = test_data,
                    id           = id,
                    idx_var_text = idx_var_text,
                    residual_tbl = residual_tbl,
                    refit_data   = refit_data
                )

            } else {

                # Other bridges reuse stored fitted values only when each
                # test_data row maps to a stored row: a single series is matched
                # on date. Panel models (stored dates repeat) are predicted,
                # unless test_data has the training dates in training order and
                # no `id` is requested. The residuals are then the stored ones,
                # and no id has to be attached to them by position.
                seen      <- model_seen_dates(object, test_data, names(residual_tbl)[1])
                dates     <- comparable_dates(seen$dates, timetk::tk_index(residual_tbl))
                idx_test  <- dates[[1]]
                idx_resid <- dates[[2]]

                # A date that the recipe changed does not show that the row is a
                # training row: later days of the same month can have it too. The
                # dates before the recipe do. When they are not known, all rows
                # have to be training rows for certain.
                certain <- TRUE
                if (seen$can_change && !anyNA(match_dates(idx_test, idx_resid))) {
                    raw_stored <- raw_training_rows(object, residual_tbl, refit_data)$dates
                    if (is.null(raw_stored)) {
                        found <- match_changed_dates(
                            residual_tbl, rep("1", length(idx_resid)), seen, rep("1", length(idx_test)),
                            in_unmatched_data(object, seen, refit_data)
                        )
                        certain <- all(found$in_sample & !is.na(found$rows))
                    } else if (seen$raw_known && raw_dates_tell(raw_stored, idx_resid, seen$raw, idx_test)) {
                        dates     <- comparable_dates(seen$raw, raw_stored)
                        idx_test  <- dates[[1]]
                        idx_resid <- dates[[2]]
                    }
                }

                is_panel  <- anyDuplicated(idx_resid) > 0
                same_rows <- length(idx_test) == length(idx_resid) && isTRUE(all(idx_test == idx_resid))
                in_dates  <- !anyNA(match_dates(idx_test, idx_resid))

                use_stored <- in_dates && certain && (!is_panel || (same_rows && is.null(id)))
                if (!certain && !is_panel) warn_possible_training_rows(object, found)

                if (use_stored) {
                    # Can use Stored Residuals

                    all_stored  <- residual_tbl
                    stored_rows <- seq_len(nrow(residual_tbl))
                    if (!is_panel) {
                        # One row per test_data row, matched on date
                        stored_rows  <- match_dates(idx_test, idx_resid)
                        residual_tbl <- residual_tbl[stored_rows, ]
                    }
                    # (a panel with same_rows keeps every stored row in training order)
                    residual_tbl[[1]]      <- seen$shown
                    names(residual_tbl)[1] <- idx_var_text

                    warn_other_actuals(
                        object, model_outcome(object, test_data), residual_tbl$.actual,
                        data        = test_data,
                        map         = seq_len(nrow(test_data)),
                        training    = raw_training_rows(object, all_stored, refit_data)$data,
                        stored_rows = stored_rows
                    )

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


# TRUE when the recipe `steps` can give the model other dates than those of `data`
can_change_dates <- function(steps, date_name, data) {
    !date_name %in% names(data) || any(purrr::map_lgl(steps, can_estimate_outcome, y_var = date_name))
}

# The dates of the rows of `data` as a workflow's model saw them. A recipe can
# change the dates (floor_date() in step_mutate()), and the stored fitted values
# have the changed ones. `date_name` is the date column of the model.
#
# `dates` holds these dates, and `shown` those that the forecast rows get (`date_var` or
# row_date_name()). Both are in the order of `data`, or with `recipe_order = TRUE`
# in the order in which the recipe returns the rows, of which `map` holds the
# positions in `data` (NULL when they cannot be told apart). `raw` holds the dates
# before the recipe and `outcome` the processed outcome (NULL when not known), in the
# same order. `forged` is the processed data (NULL when not needed), and `can_change`
# tells whether the recipe has a step that can change the dates. `raw_known` is FALSE when
# the recipe builds the date of `date_var` from other columns, such as text: `raw` is then NA.
model_seen_dates <- function(object, data, date_name, recipe_order = FALSE) {

    named   <- named_date(object)
    in_data <- !is.null(named) && named %in% date_columns(data)
    built   <- !is.null(named) && !in_data
    raw       <- dates_before_model(object, data)
    raw_known <- !is.null(raw)
    if (!raw_known) raw <- rep(as.Date(NA), nrow(data))
    given <- if (in_data) posixlt_to_posixct(data[[named]]) else raw
    out <- list(
        dates = raw, shown = given, raw = raw, outcome = NULL,
        map = seq_len(nrow(data)), forged = NULL, can_change = FALSE, raw_known = raw_known
    )
    if (!inherits(object, "workflow")) return(out)

    # Without a step that can change the dates or, when it matters, the rows, the
    # model gets the dates of `data`
    blueprint <- get_workflow_mold(object)$blueprint
    steps     <- blueprint$recipe$steps
    if (length(steps) == 0) return(out)
    can_change <- can_change_dates(steps, date_name, data)
    if (!recipe_order && !can_change && !built) return(out)
    out$can_change <- can_change

    forged <- forge_again(data, blueprint)
    if (is.null(forged)) return(out)
    predictors <- forged$predictors
    shown_name <- row_date_name(predictors)
    map        <- forged_row_map(data, predictors, shown_name, blueprint)
    if (is.null(map) && can_change && nrow(predictors) < nrow(data)) {
        # The changed dates cannot confirm the rows, and row numbers in the outcome
        # column do not work when the recipe drops rows by their outcome
        map <- forge_row_marks(data, predictors, blueprint)
    }

    out["map"]    <- list(map)
    out["forged"] <- list(forged)
    seen          <- posixlt_to_posixct(predictors[[date_name]])

    if (is.null(map)) {
        # Unknown rows: the dates of `data` count only when the recipe kept them
        if (!is.null(seen) && anyNA(match_dates(raw, seen))) out$dates[] <- NA
        if (built) out$shown[] <- NA
        return(out)
    }

    shown <- if (in_data) given[map] else if (built) built_dates(forged, named) else
        if (is.na(shown_name)) raw[map] else posixlt_to_posixct(predictors[[shown_name]])
    if (is.null(seen)) seen <- raw[map]
    # Rows that the recipe removed have no date
    rows <- if (recipe_order) seq_along(map) else match(seq_len(nrow(data)), map)
    out$dates   <- seen[rows]
    out$shown   <- shown[rows]
    out$raw     <- raw[map][rows]
    out$outcome <- forged$outcomes[[1]][rows]
    out
}

# In-sample calibration compares the stored fitted values with the stored
# training outcome. Warn when test_data has other values for these dates: a
# revised series, or another series with the same dates. `given` is the outcome
# of test_data from model_outcome(), and `rows` tells which rows have a stored one.
#
# A recipe that cleans or smooths the outcome gives other values when it gets another
# set of rows. The rows of `data` in `map` are therefore also compared with their
# `stored_rows` in `training`, the training data before the recipe (NULL when it is
# not known). `training` is evaluated only when it is needed.
warn_other_actuals <- function(object, given, stored, rows = rep(TRUE, length(stored)),
                               data = NULL, map = NULL, training = NULL, stored_rows = NULL) {

    given <- tryCatch(suppressWarnings(suppressMessages(given)), error = function(e) NULL)
    if (!is.numeric(given) || !is.numeric(stored) || length(given) != length(stored)) return(invisible(NULL))

    both  <- rows & !is.na(given) & !is.na(stored)
    n_off <- sum(outcome_values_differ(given[both], stored[both]))
    if (n_off == 0) return(invisible(NULL))

    n_raw <- tryCatch(
        suppressWarnings(suppressMessages(
            count_other_outcomes(object, given, both, rows, data, map, training, stored_rows)
        )),
        error = function(e) NULL
    )
    if (!is.null(n_raw)) n_off <- n_raw
    if (n_off == 0) return(invisible(NULL))
    steps <- if (is.null(n_raw)) outcome_row_steps(object)

    model_desc <- tryCatch(get_model_description(object), error = function(e) "A model")
    rlang::warn(c(
        paste0(
            model_desc, " was trained on ", if (all(rows)) "the dates" else paste(sum(rows), "of the rows"),
            " of `new_data`, but with other outcome values in ", n_off, " of ", sum(both), " rows."
        ),
        "x" = "The calibration of these rows uses the training values and the stored fitted values, not the outcome of `new_data`.",
        "i" = "Calibrate on the series the model was trained on, or refit the model with `fc_refit()`.",
        "i" = if (length(steps) > 0) paste0(
            paste0(steps, "()", collapse = ", "), " can also give the same data other values when it uses the values of other rows and ",
            "`new_data` has only some of the training rows. The outcome before the recipe could not be compared."
        )
    ), class = "fc_other_actuals")
    invisible(NULL)
}

# The number of rows in which `data` has another outcome than `training`, both before
# the recipe, or NULL when `training` is not known. See warn_other_actuals(). A value
# that is missing in only one of them, and that the recipe imputed, is another outcome.
count_other_outcomes <- function(object, given, both, rows, data, map, training, stored_rows) {

    if (is.null(training)) return(NULL)
    blueprint   <- stored_blueprint(object)
    data_rows   <- map[rows]
    stored_rows <- stored_rows[rows]
    columns     <- rlang::set_names(intersect(names(training), names(data)))
    differ      <- purrr::map(columns, function(nm) {
        outcome_values_differ(data[[nm]][data_rows], training[[nm]][stored_rows])
    })

    n_off <- sum(differ[[names(blueprint$ptypes$outcomes)]][both[rows]])
    if (n_off > 0) return(n_off)

    # The recipe can compute the outcome from other columns: compare it with the one
    # that `data` gives with the training values
    changed <- columns[purrr::map_lgl(differ, any)]
    if (length(changed) == 0) return(0L)
    for (nm in changed) data[[nm]][data_rows] <- training[[nm]][stored_rows]
    unchanged <- forge_again(data, blueprint)$outcomes[[1]]
    if (length(unchanged) != length(given)) return(NULL)
    sum(outcome_values_differ(given[both], unchanged[both]))
}

# Class names of the recipe steps that can compute the outcome from other rows
outcome_row_steps <- function(object) {
    mld   <- tryCatch(get_workflow_mold(object), error = function(e) NULL)
    y_var <- c(names(mld$blueprint$ptypes$outcomes), names(mld$outcomes))
    steps <- purrr::keep(mld$blueprint$recipe$steps, function(step) {
        cleans_outcome(step, y_var) ||
            (can_estimate_outcome(step, y_var) && !inherits(step, c("step_rename", "step_select")))
    })
    unique(purrr::map_chr(steps, function(step) class(step)[1]))
}

# The outcome of `data` as the model sees it, one value per row, or NULL when
# this cannot be told. With `forged`, the data processed by the workflow of a
# model with a recipe, the values are in the order of its rows.
model_outcome <- function(object, data, forged = NULL) {

    if (inherits(object, "workflow")) {
        mld   <- get_workflow_mold(object)
        steps <- mld$blueprint$recipe$steps
        # The training outcome also went through the steps with skip = TRUE
        if (any(purrr::map_lgl(steps, ~ isTRUE(.x$skip)))) return(NULL)
        if (is.null(forged)) {
            if (any(purrr::map_lgl(steps, is_row_order_step))) return(NULL)
            forged <- hardhat::forge(data, mld$blueprint, outcomes = TRUE)
            if (nrow(forged$outcomes) != nrow(data)) return(NULL)
        }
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

warn_calibration_rows_removed <- function(n_before, n_after) {
    if (n_after >= n_before) return(invisible(NULL))
    rlang::warn(paste0(
        "The recipe removed ", n_before - n_after, " of ", n_before,
        " rows of `new_data`. The calibration leaves them out."
    ), class = "fc_calibration_rows_removed")
}

# Calibration data from predictions of test_data ("Test")
calc_residuals_by_prediction <- function(object, test_data, idx_var_text, id) {

    # keep_data returns the columns of test_data in the order of the
    # forecast rows, so each id stays with its row when a recipe reorders
    # them. Columns named like the forecast columns are kept under another name
    # (see fc_model_forecast_to_residuals()).
    forecast_tbl <- tryCatch(
        fc_model_forecast(
            object,
            new_data      = test_data,
            actual_data   = test_data,
            keep_data     = !is.null(id)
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
    maps   <- attr(forecast_tbl, "fc_row_maps", exact = TRUE)
    if (n_act != n_pred || !is.null(maps)) {
        pairs <- match(maps$prediction, maps$actual)
        if (is.null(maps) || n_act != length(maps$actual) || n_pred != length(maps$prediction) || anyNA(pairs)) {
            rlang::abort(c(
                "`fc_calibrate()` could not pair the predictions with the actual values.",
                x = paste0("The recipe gives ", n_pred, " predictions and ", n_act, " actual values for ", nrow(test_data), " rows of `new_data`."),
                i = "Filter or impute `new_data` before calibrating instead of in the recipe."
            ))
        }
        warn_calibration_rows_removed(nrow(test_data), n_pred)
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
# rows are passed through the stored blueprint first. The recipe can also sort
# or remove rows: `map` holds the row of test_data behind each id, NULL when
# the recipe's rows cannot be told apart. The dates are those of
# model_seen_dates(), in the same order.
grouped_baseline_test_rows <- function(object, test_data, id_col, date_name) {
    rows <- model_seen_dates(object, test_data, date_name, recipe_order = TRUE)
    predictors <- rows$forged$predictors
    if (!is.null(rows$map) && !is.null(id_col)) {
        rows$ids <- if (id_col %in% names(predictors)) {
            refit_key_string(predictors[[id_col]])
        } else if (id_col %in% names(test_data)) {
            refit_key_string(test_data[[id_col]])[rows$map]
        }
    }
    rows
}

# Last training date of each series, keyed by the model's id values
grouped_baseline_last_dates <- function(object, residual_tbl) {
    extras  <- stored_bridge_extras(object)
    idx_col <- names(residual_tbl)[1]

    if (!is.null(extras$id_values) && length(extras$id_values) == nrow(residual_tbl)) {
        series <- refit_key_string(extras$id_values)
        dates  <- residual_tbl[[idx_col]]
    } else {
        # Fits made before ids were saved: naive and snaive keep each series'
        # last rows, with id and date, in model_1
        fit_obj <- if (inherits(object, "workflow")) object$fit$fit else object
        m1      <- fit_obj$fit$models$model_1
        if (!is.data.frame(m1) || !all(c(extras$id, extras$idx_column) %in% names(m1))) return(NULL)
        series <- refit_key_string(m1[[extras$id]])
        dates  <- m1[[extras$idx_column]]
    }

    last <- tapply(seq_along(series), factor(series, exclude = NULL), function(i) i[which.max(dates[i])])
    tibble::tibble(.series = names(last), .last = dates[unlist(last)])
}

# The `dates` and the `data` that the training rows of a workflow had before the
# recipe, one row per stored row, or NULL. The model keeps only those after the recipe.
# The data can be the one that the recipe was made with or, after a refit, one of
# `refit_data`. Either can be other data than the model was trained on, so it counts
# only when it gives the stored dates, ids and outcome. `series` holds the ids of a
# grouped baseline model.
raw_training_rows <- function(object, residual_tbl, refit_data = list(), id_col = NULL, series = NULL) {
    trained <- object
    trained$pre$mold$blueprint <- training_blueprint(object)
    rows_of <- function(data) {
        rows  <- grouped_baseline_test_rows(trained, data, id_col, names(residual_tbl)[1])
        dates <- comparable_dates(rows$dates, residual_tbl[[1]])
        same  <- identical(rows$ids, series) &&
            length(rows$outcome) == nrow(residual_tbl) &&
            isTRUE(all(dates[[1]] == dates[[2]])) &&
            !any(outcome_values_differ(rows$outcome, residual_tbl$.actual), na.rm = TRUE)
        if (same) list(dates = rows$raw, data = data[rows$map, ])
    }
    for (data in c(list(recipe_template(object)), refit_data)) {
        rows <- tryCatch(rows_of(data), error = function(e) NULL)
        if (!is.null(rows)) return(rows)
    }
    NULL
}

# TRUE when the dates before the recipe tell training rows from later ones: in each
# series, the dates after it (`*_seen`) are in the same order. That is so for changed
# dates, such as the first of the month. It is not for a date that the recipe builds from
# other columns, such as text or a day and an hour: the dates of the data are then
# those of something else, such as the day the row was loaded, or not complete.
raw_dates_tell <- function(stored_raw, stored_seen, raw, seen, stored_series = NULL, series = NULL) {
    raw  <- comparable_dates(stored_raw, raw)
    raw  <- as.numeric(vctrs::vec_c(raw[[1]], raw[[2]]))
    seen <- as.numeric(vctrs::vec_c(stored_seen, seen))
    # Rows of a series without training rows are later ones whatever their date. The
    # id can be missing: match() finds a missing one when the training data has it too.
    key  <- if (is.null(stored_series)) rep(1L, length(raw)) else match(c(stored_series, series), stored_series)
    rows <- which(!is.na(key))
    if (anyNA(raw[rows]) || anyNA(seen[rows])) return(TRUE)
    rows <- rows[order(key[rows], raw[rows], seen[rows])]
    same <- diff(key[rows]) == 0
    step <- diff(seen[rows])[same]
    all(step >= 0 & (diff(raw[rows])[same] > 0 | step == 0))
}

# The data that the recipe of a workflow was made with, or NULL
recipe_template <- function(object) {
    tryCatch(workflows::extract_preprocessor(object)$template, error = function(e) NULL)
}

# The blueprint of a workflow as training ran it: also with the steps that have
# skip = TRUE
training_blueprint <- function(object) {
    blueprint <- stored_blueprint(object)
    blueprint$recipe$steps <- purrr::map(blueprint$recipe$steps, function(step) {
        step$skip <- FALSE
        step
    })
    blueprint
}

# Which of `rows` from model_seen_dates(), of the series `ids`, have a date and id of
# the data that the model was probably fitted on. For use when raw_training_rows()
# finds nothing. That happens after a refit when the recipe does not give the same
# rows again, such as step_sample(). Without a refit the data of the recipe counts
# only when the recipe draws random numbers: otherwise it is other data.
in_unmatched_data <- function(object, rows, refit_data = list(), id_col = NULL, ids = NULL) {
    template <- recipe_template(object)
    if (length(refit_data) == 0 && isTRUE(forge_again(template, training_blueprint(object))$drew)) {
        refit_data <- list(template)
    }
    found <- purrr::map(refit_data, function(data) {
        tryCatch({
            dates  <- comparable_dates(rows$raw, dates_before_model(object, data))
            series <- if (is.null(id_col)) rep("1", nrow(data)) else refit_key_string(data[[id_col]])
            keys   <- date_series_keys(dates[[2]], series, dates[[1]], ids %||% rep("1", length(rows$raw)))
            keys$given %in% keys$stored
        }, error = function(e) logical(length(rows$raw)))
    })
    purrr::reduce(found, `|`, .init = logical(length(rows$raw)))
}

# The rows of the refit data `data` for raw_training_rows(), or NULL. The recipes
# in `models` still have the data that they were made with. Only models with stored
# fitted values whose recipe can change the dates, or compute the outcome from other
# rows, need them.
refit_training_rows <- function(models, data) {
    columns <- purrr::map(models, function(object) {
        tryCatch({
            recipe <- stored_blueprint(object)$recipe
            needed <- inherits(recipe, "recipe") && is_fc_model(object) && (
                can_change_dates(recipe$steps, names(pull_fc_residuals(object))[1], data) ||
                    length(outcome_row_steps(object)) > 0
            )
            if (needed) recipe$var_info$variable
        }, error = function(e) NULL)
    })
    columns <- intersect(names(data), unlist(columns))
    if (length(columns) > 0) dplyr::ungroup(data)[columns]
}

# Keys of date and series, for the stored rows and the test rows
date_series_keys <- function(stored_dates, stored_series, dates, series) {
    keys <- vctrs::vec_group_id(tibble::tibble(
        date   = vctrs::vec_c(stored_dates, dates),
        series = c(stored_series, series)
    ))
    first <- seq_along(stored_series)
    list(stored = as.integer(keys[first]), given = as.integer(keys[-first]))
}

# Which test rows are training rows, when a recipe can change the dates and the
# original training dates are not known. `rows` is from model_seen_dates(), and
# `series` and `stored_series` hold the series of each row.
#
# Rows of a series with the same changed date are counted in the order of their own
# dates. When the stored rows are not sorted, their order within a date is known
# only for new_data in the same order. Otherwise a date with several rows has no
# known row.
# - Rows with an earlier date than the last one of their series are within the
#   training data. The stored row is known only when new_data has all the rows of
#   that date.
# - Rows with the last date can also come after the training data. They count as
#   training rows only when this is certain: the recipe kept the date, or new_data
#   has earlier rows of the series, and either all its training rows or the same
#   outcome in the rows with the last date. `possible` tells which of the other rows
#   can be training rows: these come before the later ones, so the first row with
#   the last date then has a training outcome. Later rows can have one by chance,
#   such as small counts. That chance is taken from the training outcomes with the
#   last date that their series has more than once, and more series have to match.
#   Rows in `in_data`, from in_unmatched_data(), need no such test: `known` tells
#   which of these are possible training rows.
match_changed_dates <- function(residual_tbl, stored_series, rows, series, in_data) {

    dates        <- comparable_dates(rows$dates, residual_tbl[[1]])
    stored_dates <- dates[[2]]
    dates        <- dates[[1]]
    is_kept      <- do.call(`==`, unname(comparable_dates(rows$raw, rows$dates)))
    keys         <- date_series_keys(stored_dates, stored_series, dates, series)
    given        <- keys$given
    stored       <- keys$stored
    position     <- function(key) stats::ave(seq_along(key), key, FUN = seq_along)

    ids          <- unique(stored_series)
    by_series    <- split(as.numeric(stored_dates), match(stored_series, ids))
    sorted       <- !any(vapply(by_series, is.unsorted, logical(1), na.rm = TRUE))
    same_order   <- !sorted && identical(given, stored)
    by_date      <- if (same_order) seq_along(given) else order(rows$raw)
    pos          <- integer(length(given))
    pos[by_date] <- position(given[by_date])
    count_stored <- tabulate(stored, max(given, stored))
    count_given  <- tabulate(given, max(given, stored))
    n_stored     <- count_stored[given]

    found <- match(paste(given, pos), paste(stored, position(stored)))
    if (!sorted && !same_order) found[n_stored > 1] <- NA

    last    <- vapply(by_series, max, numeric(1), na.rm = TRUE)[match(series, ids)]
    inside  <- !is.na(last) & as.numeric(dates) < last
    at_last <- !is.na(last) & as.numeric(dates) == last & pos <= n_stored

    kept     <- n_stored == 1 & !is.na(is_kept) & is_kept
    complete <- !series %in% stored_series[count_given[stored] < count_stored[stored]]
    other    <- if (is.null(rows$outcome)) TRUE else {
        is.na(found) | is.na(rows$outcome) | outcome_values_differ(rows$outcome, residual_tbl$.actual[found])
    }
    same_outcome <- !series %in% series[at_last & other]

    at_last <- at_last & (kept | (series %in% series[inside] & (complete | same_outcome)))
    found[!at_last & count_given[given] != n_stored] <- NA
    in_sample <- inside | at_last

    possible <- !in_sample & !is.na(last) & as.numeric(dates) == last
    known    <- possible & in_data
    if (is.null(rows$outcome)) possible[] <- FALSE
    if (any(possible)) {
        groups  <- split(which(possible), given[possible])
        trained <- split(residual_tbl$.actual, stored)[names(groups)]
        matches <- purrr::map2_lgl(groups, trained, function(i, trained) {
            # The first one in the data when their dates are not known
            first <- rows$outcome[i[c(which.min(rows$raw[i]), 1L)[1]]]
            any(!outcome_values_differ(rep(first, length(trained)), trained) & !is.na(trained))
        })
        value    <- vctrs::vec_group_id(tibble::tibble(stored_series, signif(residual_tbl$.actual, 8)))
        repeated <- duplicated(value) | duplicated(value, fromLast = TRUE)
        chance   <- mean(repeated[stored %in% given[possible]])
        if (stats::pbinom(sum(matches) - 1, length(matches), chance, lower.tail = FALSE) >= 0.01) matches[] <- FALSE
        possible[unlist(groups[!matches])] <- FALSE
    }
    list(in_sample = in_sample, rows = found, possible = possible | known, known = known)
}

# Rows that match_changed_dates(), which gives `found`, cannot tell from later ones
# are predicted
warn_possible_training_rows <- function(object, found) {
    possible <- found$possible
    if (!any(possible)) return(invisible(NULL))
    known      <- any(found$known)
    model_desc <- tryCatch(get_model_description(object), error = function(e) "A model")
    rlang::warn(c(
        paste0(
            sum(possible), " of ", length(possible), " rows of `new_data` may be training rows of ", model_desc,
            ": the recipe gives them the last training date, and ",
            if (known) "the training data has their dates." else "they start with an outcome of that date."
        ),
        "x" = "They get the forecast after the training data, not a fitted value.",
        "i" = if (known) {
            "The recipe does not give the rows of the training data again, so their fitted values are not known. Calibrate on data after the training data."
        } else {
            "The training dates before the recipe are not known. Make the recipe with the data that the model is fitted on, or refit the model with `fc_refit()`."
        }
    ), class = "fc_possible_training_rows")
    invisible(NULL)
}

# In-sample calibration of grouped naive, snaive and window models. These
# models forecast from the end of each series whatever the date, so a row
# inside its own series' training data must use the stored one-step fitted
# value. Each row is checked against its own series' last training date:
# - rows inside it take the stored fitted value and the training outcome for
#   (date, id), as single series do. Without a stored row (fits made before ids
#   were saved, rows that the training data lacked) the prediction is NA, and
#   .actual is the outcome of test_data;
# - rows after it are predicted.
calibrate_grouped_baseline <- function(object, test_data, id, idx_var_text, residual_tbl, refit_data = list()) {

    extras   <- stored_bridge_extras(object)

    # The calibration rows are in the order of the recipe, so the dates and ids
    # have to be as well. The stored dates went through the recipe, so these are
    # the dates after the recipe too.
    date_name <- names(residual_tbl)[1]
    test_rows <- grouped_baseline_test_rows(object, test_data, extras$id, date_name)
    row_map   <- test_rows$map
    test_ids  <- test_rows$ids
    idx_test  <- test_rows$dates

    has_ids <- !is.null(extras$id_values) && length(extras$id_values) == nrow(residual_tbl)
    series  <- if (has_ids) refit_key_string(extras$id_values)

    # A date that the recipe changed does not tell the last training rows from the
    # first rows after them. The dates before the recipe do.
    all_stored <- residual_tbl
    trained    <- function() raw_training_rows(object, all_stored, refit_data, extras$id, series)
    raw_stored <- if (has_ids && test_rows$can_change) trained()$dates
    unsure     <- test_rows$can_change && is.null(raw_stored)
    if (!is.null(raw_stored)) {
        seen <- comparable_dates(residual_tbl[[1]], idx_test)
        if (test_rows$raw_known && (is.null(test_ids) ||
            raw_dates_tell(raw_stored, seen[[1]], test_rows$raw, seen[[2]], series, test_ids))) {
            idx_test          <- test_rows$raw
            residual_tbl[[1]] <- raw_stored
        } else {
            # Dates that the recipe built, unless they repeat within a series
            unsure <- vctrs::vec_duplicate_any(tibble::tibble(date = seen[[1]], series = series))
        }
    }

    # The model can have dates and new_data date-times, or the other way round
    dates             <- comparable_dates(idx_test, residual_tbl[[1]])
    idx_test          <- dates[[1]]
    residual_tbl[[1]] <- dates[[2]]

    last_tbl <- grouped_baseline_last_dates(object, residual_tbl)

    unmatched_msg <- paste0(
        "The series ids in new_data could not be matched to the stored fitted values of ",
        "this grouped naive or window model, so in-sample predictions are NA. "
    )

    known <- !is.null(test_ids) && !is.null(last_tbl) &&
        same_date_type(idx_test, last_tbl$.last) &&
        any(test_ids %in% last_tbl$.series)

    if (!known) {
        cal_tbl <- calc_residuals_by_prediction(object, test_data, idx_var_text, id)
        if (!anyNA(match_dates(idx_test, residual_tbl[[1]]))) {
            rlang::warn(paste0(unmatched_msg, "Refit the model with this version."))
            cal_tbl$.calibration_data[[1]] <- cal_tbl$.calibration_data[[1]] %>%
                dplyr::mutate(.prediction = NA_real_, .residuals = NA_real_)
        }
        return(cal_tbl)
    }

    last_by_row <- last_tbl$.last[match(test_ids, last_tbl$.series)]
    in_sample   <- !is.na(last_by_row) & idx_test <= last_by_row
    if (has_ids && unsure) {
        in_data     <- in_unmatched_data(object, test_rows, refit_data, extras$id, test_ids)
        found       <- match_changed_dates(residual_tbl, series, test_rows, test_ids, in_data)
        in_sample   <- found$in_sample
        stored_rows <- found$rows
        warn_possible_training_rows(object, found)
    } else if (has_ids) {
        keys        <- date_series_keys(residual_tbl[[1]], series, idx_test, test_ids)
        stored_rows <- match(keys$given, keys$stored)
    } else if (unsure) {
        in_sample   <- in_sample & (idx_test < last_by_row | do.call(`==`, comparable_dates(test_rows$raw, idx_test)))
    }

    if (!any(in_sample)) return(calc_residuals_by_prediction(object, test_data, idx_var_text, id))

    if (has_ids) {
        stored <- tibble::tibble(
            .stored_act = residual_tbl$.actual[stored_rows],
            .stored     = residual_tbl$.prediction[stored_rows]
        )
    } else {
        rlang::warn(paste0(unmatched_msg, "The model was fit before ids were saved; refit it."))
        stored_rows <- rep(NA_integer_, length(in_sample))
        stored      <- tibble::tibble(.stored_act = NA_real_, .stored = NA_real_)[stored_rows, ]
    }

    has_stored <- in_sample & !is.na(stored_rows)
    if (any(has_stored)) {
        warn_other_actuals(
            object, model_outcome(object, test_data, test_rows$forged), stored$.stored_act, has_stored,
            data        = test_data,
            map         = row_map,
            training    = trained()$data,
            stored_rows = stored_rows
        )
    }

    if (all(has_stored)) {
        cal_data <- tibble::tibble(
            !! idx_var_text := test_rows$shown,
            .actual          = stored$.stored_act,
            .prediction      = stored$.stored
        ) %>%
            dplyr::mutate(.residuals = .actual - .prediction)
        if (!is.null(id)) cal_data[[id]] <- test_data[[id]][row_map]
        warn_calibration_rows_removed(nrow(test_data), nrow(cal_data))
        return(fc_residuals_to_calibration(cal_data, .type = "Fitted"))
    }

    cal_tbl  <- calc_residuals_by_prediction(object, test_data, idx_var_text, id)
    cal_data <- cal_tbl$.calibration_data[[1]]

    n_unknown <- sum(in_sample & !has_stored & !is.na(cal_data$.actual))
    if (has_ids && n_unknown > 0) {
        rlang::warn(c(
            paste0(
                n_unknown, " of ", length(in_sample), " rows of `new_data` are within the training dates of their series, but ",
                get_model_description(object), " has no fitted value for them."
            ),
            i = "The training data did not have these rows, or it had several for the same series and date. Their predictions are NA."
        ), class = "fc_no_fitted_value")
    }

    cal_data$.prediction[in_sample] <- stored$.stored[in_sample]
    cal_data$.actual[has_stored]    <- stored$.stored_act[has_stored]
    if (any(!in_sample)) {
        # Positional (seasonal) forecasts must start at the first out-of-sample
        # row. The recipe can sort these rows too, so they are matched back.
        oos_rows <- sort(row_map[!in_sample])
        oos_data <- test_data[oos_rows, , drop = FALSE]
        oos_tbl  <- calc_residuals_by_prediction(object, oos_data, idx_var_text, NULL)
        oos_map  <- oos_rows[grouped_baseline_test_rows(object, oos_data, extras$id, date_name)$map]
        oos_pred <- oos_tbl$.calibration_data[[1]]$.prediction
        if (length(oos_pred) != length(oos_map)) {
            rlang::abort("`fc_calibrate()` could not match the calibration rows to the rows of `new_data`.")
        }
        cal_data$.prediction[!in_sample] <- oos_pred[match(row_map[!in_sample], oos_map)]
    }
    cal_data$.residuals <- cal_data$.actual - cal_data$.prediction
    cal_tbl$.calibration_data[[1]] <- cal_data

    if (all(in_sample)) cal_tbl$.type <- "Fitted"

    cal_tbl
}
