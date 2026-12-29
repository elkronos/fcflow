# FCFLOW REFIT ----

#' Refit trained models on new data
#'
#' Retrains each model of a Model Table on new data, with the parameters and preprocessing
#' steps it was trained with. Refit on all your data before you forecast the future.
#'
#' @param object A Model Table
#' @param data A tibble with the data to retrain the models on.
#' @param ... Additional arguments passed on to the refit method of each
#'   model. Workflows and fitted parsnip models ignore them. A model class
#'   with its own `fc_model_refit()` method can use them.
#'
#' @param control Verbosity and parallel processing. See [control_refit()].
#' @param date_var The name of the date column of the rows, as a string. The models keep it.
#'  `NULL` (the default) keeps the choice made earlier, if any. See [fc_calibrate()].
#'
#' @return
#' A Model Table with the retrained models. A model that fails to refit is `NULL` in the
#' `.model` column, and `fc_refit()` shows its error message.
#'
#' @details
#'
#' __Parameters__
#'
#' - __Automated models__ (e.g. "auto_arima") select their parameters again.
#' - __Non-automated models__ (e.g. "arima") keep the parameters you set.
#' - Arguments you set from a variable, as in `for (p in 1:3) arima_reg(non_seasonal_ar = p)`,
#'   keep the value they had when the model was trained. See the exception below.
#' - Workflows apply their preprocessing steps to the new data.
#'
#' Other parsnip models that you trained with `fit()` do not store the value of a variable, only
#' its name. `fc_refit()` takes the value from the trained engine object. Some engines do not keep
#' every value there, for example `min_n` of "randomForest", `mtry`, `stop_iter`, `validation`,
#' `colsample_bytree` and a `params` list of "xgboost", `path_values` of "glmnet", and `rbf_sigma`, `degree` and
#' `scale_factor` of "kernlab". The refit then uses what the variable holds at that time. The same
#' applies to variables next to a data descriptor, as in `mtry = .cols() - k`, and to fcflow
#' models that you trained with an earlier version of fcflow. If the variable can
#' change, insert its value with `!!`, as in `boost_tree(mtry = !!m)`.
#'
#' A trained fcflow model stores the values themselves, so a large object in an argument makes the
#' saved model larger.
#'
#' Variables inside a formula, a recipe step such as `step_mutate()` or a function you pass as an
#' argument are looked up again in each refit. So are variables inside a function that uses a data
#' descriptor, as in `leaf <- function() .obs() %/% k` and `min_n = leaf()`.
#'
#' An engine argument can hold one value per training row, such as `case.weights` of "ranger". If
#' you update its variable together with the data, so that both have another number of rows than in
#' the training, the refit uses the updated values. If only the values of the variable changed, or
#' only the data, the refit uses the values from the training. It warns if the variable changed.
#'
#' `fc_refit()` cannot refit models trained with `fit_xy()`. It refits parsnip models without
#' their case weights, with a warning if the fit shows that it had some (fits of
#' "xgboost" do not). To keep case weights, use a workflow with
#' [workflows::add_case_weights()].
#'
#' __Model Descriptions__
#'
#' A description you chose stays after the refit: a name given in
#' `fc_table(my_arima = model_fit)` or set with [update_model_description()]. A description that
#' `fc_table()` made from the model becomes "UPDATE: " and the new description when the refit
#' changes it, for example when an automated model picks other orders. The refit
#' updates the short descriptions of a nested fit, such as "ETSMAA" for "ETS(M,A,A)", without
#' the "UPDATE: " prefix.
#'
#' __Calibration After Refitting__
#'
#' `fc_refit()` keeps the calibration data, so [fc_accuracy()], [fc_residuals()] and the
#' intervals from [fc_forecast()] still describe the models before the refit.
#' `fc_accuracy()` and `fc_residuals()` show a note about this once per session.
#'
#' To evaluate the refit models, calibrate them on data that the refit did not use.
#' [fc_calibrate()] warns if a test set has rows within the dates of `data` (of the same series,
#' for panel data): the residuals are then in-sample, accuracy looks better than it is and
#' intervals are too narrow.
#'
#' @seealso
#' [control_refit()]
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
#' # Split Data 90/10
#' splits <- initial_time_split(m750, prop = 0.9)
#'
#' # Models
#'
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
#' # - Calibrate on the test set
#' calibration_tbl <- models_tbl %>%
#'     fc_calibrate(new_data = testing(splits))
#'
#'
#' # Refit
#' # - Refit on the full data set
#' refit_tbl <- calibration_tbl %>%
#'     fc_refit(m750)
#'
#'
#' @name fc_refit
#' @importFrom parsnip fit fit_xy
NULL

#' @export
#' @rdname fc_refit
fc_refit <- function(object, data, ..., control = control_refit(), date_var = NULL) {
    check_date_var_arg(date_var)
    UseMethod("fc_refit", object)
}

#' @export
fc_refit.fc_tbl <- function(object, data, ..., control = control_refit(), date_var = NULL) {

    if (!is.null(date_var)) object$.model <- set_named_dates(object$.model, date_var)
    check_named_dates(object$.model, data, "data", model_ids = object$.model_id)

    new_data <- data
    data     <- object # object is a Model Table

    # Backwards compatibility
    if (is.null(control)) control <- control_refit()

    warn_dropped_case_weights(object$.model, object$.model_id)

    # Save current model descriptions
    model_desc_user_vec   <- unname(as.character(object$.model_desc))
    model_desc_fc_old_vec <- unname(purrr::map_chr(object$.model, get_model_description))

    # Parallel or Sequential
    if ((control$cores > 1) && control$allow_par) {
        object$.model <- pin_models(object$.model, new_data)
        ret <- fc_refit_parallel(object, data = new_data, control = control, ...)
    } else {
        ret <- fc_refit_sequential(object, data = new_data, control = control, ...)
    }
    attr(ret, "refit_errors") <- NULL

    validate_models_are_not_null(ret, msg_main = "Some models failed during fitting: fc_refit()")

    # Get new Model Descriptions
    ret$.model_desc <- refit_model_desc(
        desc = model_desc_user_vec,
        old  = model_desc_fc_old_vec,
        # A model that failed to refit keeps its description
        new  = unname(purrr::map_chr(ret$.model, function(m) {
            if (is.null(m)) NA_character_ else get_model_description(m)
        }))
    )

    # Record the dates of the refit data, and whether the calibration in the
    # table was made before this refit. fc_calibrate() warns when its
    # new_data falls inside these dates, and fc_accuracy() and
    # fc_residuals() note results that predate the refit.
    # The refits above got the classes that their recipes were made with.
    new_data         <- posixlt_to_posixct(new_data)
    refit_index_name <- table_index_name(ret$.model, new_data)
    refit_index      <- if (!is.na(refit_index_name)) tryCatch(table_index(ret$.model, new_data), error = function(e) NULL)
    attr(ret, "fc_refit") <- list(
        index_range              = refit_index_range(refit_index),
        index_name               = refit_index_name,
        series_ranges            = refit_series_ranges(new_data, refit_index),
        training_rows            = refit_training_rows(ret$.model, new_data),
        # Resampled calibration describes refits of its own, not these models
        calibration_before_refit = is_calibrated(ret) && !is_calibrated_on_resamples(ret)
    )

    return(ret)

}

# DESCRIPTION AFTER A REFIT ----

# The description of each model after a refit. `desc` holds the descriptions
# in the table, `old` and `new` the descriptions made from each model before
# and after the refit. A description the user chose, such as a name given in
# fc_table() or one set with update_model_description(), stays. An automatic
# description, the one made from the model or the "UPDATE: " form a previous
# refit gave it, becomes "UPDATE: " and the new description when the refit
# changed it. The shortened description that fc_nested_fit() gives a model
# in a nested model table, such as "ETSMAA" for "ETS(M,A,A)", becomes the
# shortened new description, as in fc_nested_refit(). The result has no names.
refit_model_desc <- function(desc, old, new) {
    same      <- function(a, b) !is.na(a) & !is.na(b) & a == b
    automatic <- is.na(desc) | same(desc, old) | same(desc, paste0("UPDATE: ", old))
    changed   <- !is.na(new) & !same(old, new)
    short     <- !automatic & !is.na(new) & same(desc, short_model_desc(old))
    out        <- ifelse(automatic & changed, paste0("UPDATE: ", new), desc)
    out[short] <- short_model_desc(new)[short]
    unname(out)
}

# REFIT INFO HELPERS ----

# First and last date of the refit data, or NULL when it has no date column
# The refit dates of two combined tables. `parts` holds those of each refit.
combine_refit_info <- function(x, y) {

    ranges <- purrr::compact(list(x$index_range, y$index_range))
    if (length(ranges) == 2) ranges <- comparable_dates(ranges[[1]], ranges[[2]])
    if (length(ranges) == 2 && same_date_type(ranges[[1]], ranges[[2]])) {
        ranges <- list(range(c(ranges[[1]], ranges[[2]])))
    }
    list(
        index_range              = if (length(ranges) > 0) ranges[[1]] else NULL,
        calibration_before_refit = isTRUE(x$calibration_before_refit) || isTRUE(y$calibration_before_refit),
        parts                    = unique(c(x$parts %||% list(x), y$parts %||% list(y)))
    )
}

refit_index_range <- function(idx) {
    if (length(idx) == 0 || all(is.na(idx))) return(NULL)
    range(idx, na.rm = TRUE)
}

# First and last date of the refit data for each value of its character,
# factor and whole-number columns, such as a series id (read.csv and readr
# read numeric ids as integer and double). A row of later data can only be in
# the refit data when its date is within the dates of each of its values.
# Columns with more distinct values than half the rows are left out to keep
# this small.
refit_series_ranges <- function(data, idx = timetk::tk_index(data)) {

    if (length(idx) == 0 || all(is.na(idx))) return(list())

    is_key <- purrr::map_lgl(data, function(x) {
        is.character(x) || is.factor(x) ||
            (is.numeric(x) && isTRUE(all(x == trunc(x), na.rm = TRUE)))
    })

    ranges <- list()
    for (col in names(data)[is_key]) {
        x    <- data[[col]]
        keep <- !is.na(x) & !is.na(idx)
        if (!any(keep)) next

        # Sort the rows by value, then date, once: the first and last row of
        # each value hold its first and last date. Grouping instead takes
        # seconds per column when lag or count columns have many values.
        val <- if (is.numeric(x)) as.double(x[keep]) else as.character(x[keep])
        dt  <- idx[keep]
        ord <- order(val, dt, method = "radix")
        val <- val[ord]
        dt  <- dt[ord]
        first <- !duplicated(val)
        last  <- c(first[-1], TRUE)
        key   <- refit_key_string(val[first])
        if (length(unique(key)) > nrow(data) / 2) next

        rng <- tibble::tibble(value = key, min = dt[first], max = dt[last])
        if (anyDuplicated(key)) {
            # Numbers that differ only after 15 significant digits share a key
            rng <- rng %>%
                dplyr::group_by(.data$value) %>%
                dplyr::summarise(min = min(.data$min), max = max(.data$max), .groups = "drop")
        }
        ranges[[col]] <- rng
    }
    ranges
}

# Values of a key column as text. Numbers are written the same way whether
# they are integer or double (as.character(1e5) gives "1e+05"), and -0 is
# written as 0.
refit_key_string <- function(x) {
    if (!is.numeric(x)) return(as.character(x))
    key <- sprintf("%.15g", as.double(x) + 0)
    key[is.na(x)] <- NA_character_
    key
}

# Warn when calibration data falls inside the dates the models were refit on.
# For panel data, a row counts only when its date is within the dates of its
# own series, so new rows of a series that ended early do not count.
warn_calibration_in_refit_data <- function(new_data, refit_info, models = list()) {

    # Combined tables can hold models from several refits
    parts  <- refit_info$parts %||% list(refit_info)
    inside <- purrr::map(parts, ~ rows_in_refit_data(new_data, .x, models))
    n_rows <- purrr::map_int(inside, sum)
    if (length(n_rows) == 0) return(invisible(NULL))
    worst       <- which.max(n_rows)
    inside      <- inside[[worst]]
    index_range <- parts[[worst]]$index_range

    if (any(inside)) {
        rlang::warn(c(
            paste0(
                sum(inside), " of ", length(inside), " rows of `new_data` fall within the data passed to ",
                "fc_refit() (", format(index_range[1]), " to ", format(index_range[2]), ")."
            ),
            i = paste0(
                "The refit models were trained on these rows, so the calibration residuals are ",
                "in-sample: accuracy looks better than it is and intervals are too narrow."
            ),
            i = "Calibrate on data that the refit did not use."
        ))
    }

    invisible(NULL)
}

# TRUE for each row of new_data within the dates of one refit
rows_in_refit_data <- function(new_data, refit_info, models = list()) {

    index_range <- refit_info$index_range
    is_named    <- has_named_dates(models) && !isTRUE(refit_info$index_name %in% date_columns(new_data))
    # Tables refit by earlier versions have no index_name
    idx <- if (is_named) {
        # The recipe builds the date that `date_var` names
        tryCatch(table_index(models, new_data), error = function(e) NULL)
    } else if (isTRUE(refit_info$index_name %in% names(new_data))) new_data[[refit_info$index_name]] else {
        tryCatch(timetk::tk_index(new_data), error = function(e) NULL)
    }
    if (is.null(index_range) || length(idx) == 0) return(rep(FALSE, length(idx)))
    # The refit data can have dates and new_data date-times, or the other way round
    raw         <- idx
    dates       <- comparable_dates(raw, index_range)
    idx         <- dates[[1]]
    index_range <- dates[[2]]
    if (!same_date_type(idx, index_range)) return(rep(FALSE, length(idx)))

    inside <- !is.na(idx) & idx >= index_range[1] & idx <= index_range[2]

    for (col in intersect(names(refit_info$series_ranges), names(new_data))) {
        ranges     <- refit_info$series_ranges[[col]]
        ranges$min <- comparable_dates(raw, ranges$min)[[2]]
        ranges$max <- comparable_dates(raw, ranges$max)[[2]]
        key       <- refit_key_string(new_data[[col]])
        pos       <- match(key, ranges$value)
        in_series <- !is.na(pos) & idx >= ranges$min[pos] & idx <= ranges$max[pos]
        # Values missing from new_data do not rule a row out
        inside    <- inside & (is.na(key) | in_series)
    }
    inside[is.na(inside)] <- FALSE
    inside
}

# Shown by fc_accuracy() and fc_residuals() when the calibration
# in the table was made before fc_refit(). Shown once per session.
inform_calibration_before_refit <- function(object) {
    if (isTRUE(attr(object, "fc_refit")$calibration_before_refit)) {
        rlang::inform(
            c(
                paste0(
                    "The calibration data was made before fc_refit(), so these results ",
                    "describe the models before the refit, under the refit model descriptions."
                ),
                i = "To evaluate the refit models, calibrate them on data the refit did not use."
            ),
            .frequency    = "once",
            .frequency_id = "fcflow_calibration_before_refit"
        )
    }
    invisible(NULL)
}

fc_refit_sequential <- function(object, data, ..., control) {

    t1 <- Sys.time()

    new_data <- data
    data     <- object # object is a Model Table

    # Safely refit
    safe_fc_refit <- purrr::safely(refit_named, otherwise = NULL, quiet = TRUE)

    # One seed per model, drawn as in the parallel path
    seeds    <- draw_task_seeds(nrow(data))
    rng_kind <- RNGkind()

    # BEGIN LOOP
    # if (control$verbose) {
    #     t <- Sys.time()
    #     message(stringr::str_glue(" Beginning Sequential Loop | {round(t-t1, 3)} seconds"))
    # }

    errors <- list()

    # Defined outside the verb, so that columns of the model table never take
    # the place of its variables
    refit_one <- function(obj, id, seed) {

        if (control$verbose) {
            cli::cli_alert_info(cli::col_grey("Refitting Model: Model ID {id}"))
        }

        ret <- with_task_warnings(with_task_seed(seed, rng_kind = rng_kind, safe_fc_refit(
            obj,
            data    = new_data,
            control = control,
            ...
        )))
        signal_task_warnings(ret$warnings, id)

        res <- ret %>% purrr::pluck("result")

        if (!is.null(ret$error)) message(stringr::str_glue("Model {id} Error: {conditionMessage(ret$error)}"))
        errors <<- c(errors, list(ret$error))

        if (control$verbose) {
            if (is.null(res)) {
                cli::cli_alert_danger(cli::col_grey("Model Failed Refitting: Model ID {id}"))
            } else {
                cli::cli_alert_success(cli::col_grey("Model Successfully Refitted: Model ID {id}"))
            }
        }

        return(res)
    }

    # Refit outside dplyr::mutate(), which would wrap the warnings
    ret    <- dplyr::ungroup(data)
    models <- purrr::pmap(list(ret$.model, ret$.model_id, seeds), refit_one)
    ret    <- dplyr::mutate(ret, .model = .env$models)

    # The error of each model (NULL without one), for fc_calibrate() on resamples
    attr(ret, "refit_errors") <- errors

    # PRINT TOTAL TIME
    if (control$verbose) {
        t <- Sys.time()
        message(stringr::str_glue("Total time | {round(t-t1, 3)} seconds"))
    }

    return(ret)

}

fc_refit_parallel <- function(object, data, ..., control) {

    t1 <- Sys.time()

    new_data <- data
    data     <- object # object is a Model Table

    # One seed per model, drawn before the backend starts as in the sequential path
    seeds    <- draw_task_seeds(nrow(data))
    rng_kind <- RNGkind()

    # Parallel Detection
    is_par_setup <- foreach::getDoParWorkers() > 1

    # If parallel processing is not set up, set up parallel backend.
    # The teardown stops workers started here, also on error.
    par_setup_info <- setup_parallel_processing(control, is_par_setup, t1)
    on.exit(par_setup_info$teardown(), add = TRUE)

    # Setup Foreach
    `%op%` <- get_operator(allow_par = control$allow_par)

    # Safely refit
    safe_fc_refit <- purrr::safely(refit_named, otherwise = NULL, quiet = FALSE)

    ret <- data %>% dplyr::ungroup()

    # BEGIN LOOP
    if (control$verbose) {
        t <- Sys.time()
        message(stringr::str_glue(" Beginning Parallel Loop | {round(t-t1, 3)} seconds"))
    }

    # Tasks seed themselves, so skip doFuture's check for undeclared RNG use
    local_task_seed_loop()

    # Ship only the models (not the whole model table with its
    # calibration data) to the workers
    mod_list <- refit_models_foreach(
        models     = ret$.model,
        seeds      = seeds,
        new_data   = new_data,
        control    = control,
        dots       = list(...),
        rng_kind   = rng_kind,
        safe_refit = safe_fc_refit,
        `%op%`     = `%op%`
    )

    # Collect models
    models <- mod_list %>% purrr::map(~ .x$res)

    # Collect errors, named by .model_id (not list position)
    error_messages <- mod_list %>% purrr::map(~ .x$err)
    purrr::walk2(
        error_messages,
        ret$.model_id,
        function (e, id) {
            if (!is.null(e)) message(stringr::str_glue("Model {id} Error: {conditionMessage(e)}"))
        }
    )

    purrr::walk2(mod_list, ret$.model_id, function(x, id) signal_task_warnings(x$warnings, id))

    # Recombine models with model table
    ret <- ret %>%
        dplyr::mutate(.model = .env$models)
    attr(ret, "refit_errors") <- unname(error_messages)

    # Finish Parallel Backend. Close clusters if we set up internally.
    finish_parallel_processing(
        control, par_setup_info$clusters_made, par_setup_info$cl, t1,
        teardown = par_setup_info$teardown, internal = par_setup_info$internal
    )

    # PRINT TOTAL TIME
    if (control$verbose) {
        t <- Sys.time()
        message(stringr::str_glue(" Total time | {round(t-t1, 3)} seconds"))
    }

    return(ret)

}

# Refit the models in a foreach loop whose form depends on the backend
# (refit_model_tasks()).
#
# doParallel with a cluster (doParallelSNOW), any backend not named below,
# and `%do%` run main's loop: an iteration per model position that reads
# models[[i]]. doParallel exports the model list once to each worker and
# hands each task to the next free worker (clusterApplyLB), so uneven refit
# times balance out. A task per model would make doParallel serialize each
# task by itself, so models that share an environment (models fitted inside
# one function, a workflow set fitted in a function) would send that
# environment again with each model, up to 4 times main's bytes. Chunks of
# models avoided part of that but lost the balancing: 1.3 to 1.5 times
# main's time on uneven tables, and still 1.5 to 1.9 times main's bytes. A
# check for shared environments costs a serialization pass over every
# model.
#
# doFuture and the fork backends (doParallel started with `cores` on Unix,
# and doMC) run a task per model, each model in an environment of its own.
# doFuture makes one future per worker from consecutive iterations and sends
# the globals of the loop body with each future, so main's loop sent the
# whole model list to every worker; a task per model sends each model once,
# to the worker that refits it. Fork backends serialize no task, so a task
# per model costs them nothing.
#
# Median seconds of 24 runs (4 rounds of main and this version, each in its
# own process, alternating, 6 runs each; 2 workers on 4 shared CPUs) and MB
# sent to the busiest worker (traced in parallel:::sendData):
#
#                                 doParallel              doFuture
#                                 main        now         main        now
#                                 s     MB    s     MB    s     MB    s     MB
#   20 lm workflows, 0.06 MB      0.68  1.2   0.68  1.2   0.89  1.2   0.89  0.7
#   20 lm workflows, 6.4 MB       2.00  128   1.89  128   1.86  128   1.58  65
#   8 lm, one 40 MB frame         1.42  38    1.36  38    0.48  38    0.49  38
#   6 models, slowest first       0.90  0.6   0.88  0.6   1.38  0.7   1.45  0.6
#
# With doParallel both loops send the same messages and bytes. Model sizes
# are serialized sizes. The 6 models are ets, an xgboost workflow,
# auto_arima, prophet, snaive and lm on M750.
#
# In a task per model, each model travels in an environment of its own,
# not as the iterated value itself. doFuture scans iterated values for
# globals, and for a fitted model that takes 10 to 90 ms and collects
# objects from the user's workspace whose names appear in stored calls
# (such as `data` or `x`). It does not look inside environments.
#
# The names doFuture finds are looked up from this function's frame. A stored
# call that contains `..1` (as a purrr lambda kept in a recipe step does)
# cannot be looked up from a frame whose `...` is empty, so this function has
# no `...`.
refit_models_foreach <- function(models, seeds, new_data, control, dots,
                                 rng_kind, safe_refit, `%op%`) {

    # foreach exports objects from this frame only, so bind the helper here
    with_task_seed     <- with_task_seed
    with_task_warnings <- with_task_warnings
    fit_opts           <- fit_options()

    if (!refit_model_tasks(control$allow_par)) {
        return(
            foreach::foreach(
                i         = seq_along(models),
                seed      = seeds,
                .inorder  = TRUE,
                .packages = get_foreach_packages(control),
                .verbose  = FALSE
            ) %op% {

                mod <- with_task_warnings(with_task_seed(seed, rng_kind = rng_kind, options = fit_opts, do.call(
                    safe_refit,
                    c(list(models[[i]], new_data, control = control), dots)
                )))

                list(res = mod$result, err = mod$error, warnings = mod$warnings)

            }
        )
    }

    model_envs <- lapply(models, function(model) {
        env <- new.env(parent = emptyenv())
        env$model <- model
        env
    })

    foreach::foreach(
        model_env = model_envs,
        seed      = seeds,
        .inorder  = TRUE,
        .packages = get_foreach_packages(control),
        .verbose  = FALSE
    ) %op% {

        mod <- with_task_warnings(with_task_seed(seed, rng_kind = rng_kind, options = fit_opts, do.call(
            safe_refit,
            c(list(model_env$model, new_data, control = control), dots)
        )))

        list(res = mod$result, err = mod$error, warnings = mod$warnings)

    }
}

# TRUE when refit_models_foreach() runs a task per model: with `%dopar%` on
# doFuture or on a fork backend (doParallel started with `cores` on Unix, or
# doMC). FALSE for doParallel with a cluster, other backends and `%do%`.
refit_model_tasks <- function(allow_par) {
    use_dopar(allow_par) &&
        isTRUE(foreach::getDoParName() %in% c("doFuture", "doParallelMC", "doMC"))
}


# REFIT ----

#' fcflow refit helpers
#'
#' Refit a single parsnip model or workflow. [fc_refit()] calls these low-level functions for
#' each model. They are not intended for direct use.
#'
#' @inheritParams fc_refit
#'
#' @return The refitted model.
#' @keywords internal
#'
#' @export
fc_model_refit <- function(object, data, ..., control = NULL) {
    UseMethod("fc_model_refit", object)
}

#' @export
fc_model_refit.default <- function(object, data, ..., control = NULL) {
    cli::cli_abort("No method for an object of class: {.obj_type_friendly {object}}. .")
}

# fc_model_refit(), whose methods of other packages do not know `date_var`
refit_named <- function(object, data, ...) {
    ret <- fc_model_refit(object, data = data, ...)
    if (identical(named_date(ret), named_date(object))) ret else set_named_date(ret, named_date(object))
}

#' @export
fc_model_refit.workflow <- function(object, data, ..., control = NULL) {

    ret <- pin_model_args(object, data) %>% fit(data)

    return(set_named_date(ret, named_date(object)))

}

#' @export
fc_model_refit.model_fit <- function(object, data, ...,  control = NULL) {

    model_spec <- pin_model_args(object, data)$spec

    # translate() of parsnip::mlp() leaves its default for hidden_units as a
    # number, and the next translate() takes only quosures
    is_bare <- !vapply(model_spec$args, rlang::is_quosure, logical(1))
    if (any(is_bare)) {
        model_spec$args[is_bare] <- lapply(model_spec$args[is_bare], rlang::new_quosure, env = baseenv())
    }

    form <- object %>% pull_parsnip_preprocessor()

    ret <- model_spec %>%
        parsnip::fit(form, data = posixlt_to_posixct(data))

    return(set_named_date(ret, named_date(object)))

}

# A parsnip fit does not keep which case weights it was trained with, only that
# the engine was called with some. A refit cannot use them again.
warn_dropped_case_weights <- function(models, model_ids) {
    weighted <- purrr::map_lgl(models, function(object) {
        if (!inherits(object, "model_fit") || !is.list(object$fit) || isS4(object$fit)) return(FALSE)
        call <- object$fit[["call", exact = TRUE]]
        is.call(call) && any(c("weights", "case.weights") %in% names(call))
    })
    if (!any(weighted)) return(invisible(NULL))
    rlang::warn(c(
        paste0(
            "Model(s) ", paste(model_ids[weighted], collapse = ", "),
            " were trained with case weights, but `fc_refit()` refits a parsnip model without them."
        ),
        i = "Use a workflow with `workflows::add_case_weights()` to refit with weights."
    ), class = "fc_refit_drops_weights")
}

#' @export
fc_model_refit.recursive <- function(object, data, ..., control = NULL) {

    if (inherits(object, "model_fit")) {

        # Swap out train_tail
        train_tail_old <- object$spec$train_tail

        # The new tail is the end of the refit data in date order
        object$spec$train_tail <- recursive_refit_tail(
            data, n = nrow(train_tail_old), idx_col = recursive_refit_index_col(object)
        )

        # Refit
        object <- fc_model_refit.model_fit(object, data, ..., control = control)

        # Reconstruct class
        .class        <- class(object)
        class(object) <- c(.class[1], "recursive", .class[2])


    } else {

        # Get transformer
        transformer <- object$fit$fit$spec$transform

        # Create new train tail
        train_tail_old <- object$fit$fit$spec$train_tail
        chunk_size_old <- object$fit$fit$spec$chunk_size

        train_tail_new <- recursive_refit_tail(
            data, n = nrow(train_tail_old), idx_col = recursive_refit_index_col(object)
        )

        # Refit
        object <- fc_model_refit.workflow(object, data, ..., control = control)

        # Make Recursive
        object <- recursive(object,
                            transform = transformer,
                            train_tail = train_tail_new,
                            chunk_size = chunk_size_old)

        # Need to overwrite transformer
        object$fit$fit$spec$transform <- transformer

    }

    return(object)


}


#' @export
fc_model_refit.recursive_panel <- function(object, data, ..., control = NULL) {

    if (inherits(object, "model_fit")) {

        # Swap out train_tail
        train_tail_old <- object$spec$train_tail

        # Keep as many rows per id as the longest stored tail. Predict uses
        # the same size, and a shorter tail leaves lags of long series NA.
        n <- as.integer(max(table(train_tail_old[[object$spec$id]])))

        object$spec$train_tail <- recursive_refit_tail(
            data, n = n, id = object$spec$id, idx_col = recursive_refit_index_col(object)
        )

        # Refit
        object <- fc_model_refit.model_fit(object, data, ..., control = control)

        # Reconstruct class
        .class        <- class(object)
        class(object) <- c(.class[1], "recursive_panel", .class[2])


    } else {

        # Get transformer
        transformer <- object$fit$fit$spec$transform

        # Create new train tail
        train_tail_old <- object$fit$fit$spec$train_tail

        # print("Spec ID")
        # print(object$fit$fit$spec$id)

        # Keep as many rows per id as the longest stored tail (see above)
        n <- as.integer(max(table(train_tail_old[[object$fit$fit$spec$id]])))

        train_tail_new <- recursive_refit_tail(
            data, n = n, id = object$fit$fit$spec$id, idx_col = recursive_refit_index_col(object)
        )

        id_old <- object$fit$fit$spec$id
        chunk_size_old <- object$fit$fit$spec$chunk_size

        # Refit
        object <- fc_model_refit.workflow(object, data, ..., control = control)

        # Make Recursive
        object <- recursive(
            object,
            transform  = transformer,
            train_tail = train_tail_new,
            id         = id_old,
            chunk_size = chunk_size_old
        )

        # Need to overwrite transformer
        object$fit$fit$spec$transform <- transformer

    }

    return(object)


}



# # REFIT XY ----
#
# #' @export
# fc_model_refit_xy.workflow <- function(object, x, y, control = NULL, ...) {
#     rlang::abort("Using 'fc_model_refit_xy()' on a workflow object is not allowed. Try using 'fc_refit()'.")
# }
#
# #' @export
# fc_model_refit_xy.model_fit <- function(object, x, y, control = NULL, ...) {
#
#     if (is.null(control)) {
#         control <- parsnip::control_parsnip()
#     }
#
#     model_spec <- object$spec
#
#     ret <- model_spec %>%
#         fit_xy(x = x, y = y, control = control, ...)
#
#     return(ret)
#
# }
#
# #' @export
# fc_model_refit_xy.default <- function(object, x, y, control = NULL, ...) {
#     rlang::abort(paste0("No method for class '", class(object)[1], "'."))
# }
