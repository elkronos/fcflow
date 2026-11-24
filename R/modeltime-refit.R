# MODELTIME REFIT ----

#' Refit one or more trained models to new data
#'
#' This is a wrapper for `fit()` that takes a
#' Modeltime Table and retrains each model on _new data_ re-using the parameters
#' and preprocessing steps used during the training process.
#'
#' @param object A Modeltime Table
#' @param data A `tibble` that contains data to retrain the model(s) using.
#' @param ... Additional arguments to control refitting.
#'
#'  __Ensemble Model Spec (`modeltime.ensemble`):__
#'
#'    When making a meta-learner with `modeltime.ensemble::ensemble_model_spec()`,
#'    used to pass `resamples` argument containing results
#'    from `modeltime.resample::modeltime_fit_resamples()`.
#'
#' @param control Used to control verbosity and parallel processing.
#'  See [control_refit()].
#'
#' @return
#' A Modeltime Table containing one or more re-trained models.
#'
#' @details
#'
#' Refitting is an important step prior to forecasting time series models.
#' The `modeltime_refit()` function makes it easy to recycle models,
#' retraining on new data.
#'
#' __Recycling Parameters__
#'
#' Parameters are recycled during retraining using the following criteria:
#'
#' - __Automated models__ (e.g. "auto arima") will have parameters recalculated.
#' - __Non-automated models__ (e.g. "arima") will have parameters preserved.
#' - All preprocessing steps will be reused on the data
#'
#' __Refit__
#'
#' The `modeltime_refit()` function is used to retrain models trained with `fit()`.
#'
#' __Refit XY__
#'
#' The XY format is not supported at this time.
#'
#' __Calibration After Refitting__
#'
#' Refitting replaces the models but keeps the calibration data, so
#' [modeltime_accuracy()], [modeltime_residuals()] and the intervals from
#' [modeltime_forecast()] still come from the models as they were before the refit.
#' `modeltime_accuracy()` and `modeltime_residuals()` show a note about this once per session.
#'
#' The refit table records the first and last date of `data`, overall and for each value
#' of its character, factor and whole-number columns (such as a series id). When the
#' table is calibrated again, [modeltime_calibrate()] warns if `new_data` has rows in that range:
#' the refit models were trained on those rows, so the residuals are in-sample,
#' accuracy looks better than it is and intervals are too narrow. For panel data, a row
#' counts only when its date is within the dates of its own series in `data`.
#' Calibrate on data that the refit did not use.
#'
#' @seealso
#' [control_refit()]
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
#' splits <- initial_time_split(m750, prop = 0.9)
#'
#' # --- MODELS ---
#'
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
#' # ---- CALIBRATE ----
#' # - Calibrate on training data set
#'
#' calibration_tbl <- models_tbl %>%
#'     modeltime_calibrate(new_data = testing(splits))
#'
#'
#' # ---- REFIT ----
#' # - Refit on full data set
#'
#' refit_tbl <- calibration_tbl %>%
#'     modeltime_refit(m750)
#'
#'
#' @name modeltime_refit
#' @importFrom parsnip fit fit_xy
NULL

#' @export
#' @rdname modeltime_refit
modeltime_refit <- function(object, data, ..., control = control_refit()) {
    UseMethod("modeltime_refit", object)
}

#' @export
modeltime_refit.mdl_time_tbl <- function(object, data, ..., control = control_refit()) {

    new_data <- data
    data     <- object # object is a Modeltime Table

    # Backwards compatibility
    if (is.null(control)) control <- control_refit()

    # Save current model descriptions
    model_desc_user_vec          <- object$.model_desc
    model_desc_modeltime_old_vec <- object$.model %>% purrr::map_chr(get_model_description)

    # Parallel or Sequential
    if ((control$cores > 1) && control$allow_par) {
        ret <- modeltime_refit_parallel(object, data = new_data, control = control, ...)
    } else {
        ret <- modeltime_refit_sequential(object, data = new_data, control = control, ...)
    }

    validate_models_are_not_null(ret, msg_main = "Some models failed during fitting: modeltime_refit()")

    # Get new Model Descriptions
    ret <- ret %>%
        dplyr::mutate(.model_desc_user = model_desc_user_vec) %>%
        dplyr::mutate(.model_desc_old  = model_desc_modeltime_old_vec) %>%
        dplyr::mutate(.model_desc_new  = purrr::map_chr(.model, .f = get_model_description)) %>%

        # Description Logic
        dplyr::mutate(.model_desc = ifelse(
            .model_desc_old == .model_desc_new,
            # TRUE - Let User Choice Alone
            .model_desc_user,
            # FALSE - Model Algorithm Parameters Have Changed
            # - Reflect Updated Model Params in Description
            paste0("UPDATE: ", .model_desc_new)
            )
        ) %>%

        # Clean up columns
        dplyr::select(-.model_desc_user, -.model_desc_old, -.model_desc_new)

    # Record the dates of the refit data, and whether the calibration in the
    # table was made before this refit. modeltime_calibrate() warns when its
    # new_data falls inside these dates, and modeltime_accuracy() and
    # modeltime_residuals() note results that predate the refit.
    attr(ret, "modeltime_refit") <- list(
        index_range              = refit_index_range(new_data),
        series_ranges            = refit_series_ranges(new_data),
        calibration_before_refit = is_calibrated(ret)
    )

    return(ret)

}

# REFIT INFO HELPERS ----

# First and last date of the refit data, or NULL when it has no date column
refit_index_range <- function(data) {
    idx <- tryCatch(timetk::tk_index(data), error = function(e) NULL)
    if (length(idx) == 0 || all(is.na(idx))) return(NULL)
    range(idx, na.rm = TRUE)
}

# First and last date of the refit data for each value of its character,
# factor and whole-number columns, such as a series id (read.csv and readr
# read numeric ids as integer and double). A row of later data can only be in
# the refit data when its date is within the dates of each of its values.
# Columns with more distinct values than half the rows are left out to keep
# this small.
refit_series_ranges <- function(data) {

    idx <- tryCatch(timetk::tk_index(data), error = function(e) NULL)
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
warn_calibration_in_refit_data <- function(new_data, refit_info) {

    index_range <- refit_info$index_range
    if (is.null(index_range)) return(invisible(NULL))

    idx <- tryCatch(timetk::tk_index(new_data), error = function(e) NULL)
    if (length(idx) == 0 || !identical(class(idx), class(index_range))) return(invisible(NULL))

    inside <- !is.na(idx) & idx >= index_range[1] & idx <= index_range[2]

    for (col in intersect(names(refit_info$series_ranges), names(new_data))) {
        ranges    <- refit_info$series_ranges[[col]]
        key       <- refit_key_string(new_data[[col]])
        pos       <- match(key, ranges$value)
        in_series <- !is.na(pos) & idx >= ranges$min[pos] & idx <= ranges$max[pos]
        # Values missing from new_data do not rule a row out
        inside    <- inside & (is.na(key) | in_series)
    }
    inside[is.na(inside)] <- FALSE

    if (any(inside)) {
        rlang::warn(c(
            paste0(
                sum(inside), " of ", length(idx), " rows of `new_data` fall within the data passed to ",
                "modeltime_refit() (", format(index_range[1]), " to ", format(index_range[2]), ")."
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

# Shown by modeltime_accuracy() and modeltime_residuals() when the calibration
# in the table was made before modeltime_refit(). Shown once per session.
inform_calibration_before_refit <- function(object) {
    if (isTRUE(attr(object, "modeltime_refit")$calibration_before_refit)) {
        rlang::inform(
            c(
                paste0(
                    "The calibration data was made before modeltime_refit(), so these results ",
                    "describe the models before the refit, under the refit model descriptions."
                ),
                i = "To evaluate the refit models, calibrate them on data the refit did not use."
            ),
            .frequency    = "once",
            .frequency_id = "modeltime_calibration_before_refit"
        )
    }
    invisible(NULL)
}

modeltime_refit_sequential <- function(object, data, ..., control) {

    t1 <- Sys.time()

    new_data <- data
    data     <- object # object is a Modeltime Table

    # Safely refit
    safe_modeltime_refit <- purrr::safely(mdl_time_refit, otherwise = NULL, quiet = TRUE)

    # One seed per model, drawn as in the parallel path
    seeds    <- draw_task_seeds(nrow(data))
    rng_kind <- RNGkind()

    # BEGIN LOOP
    # if (control$verbose) {
    #     t <- Sys.time()
    #     message(stringr::str_glue(" Beginning Sequential Loop | {round(t-t1, 3)} seconds"))
    # }

    ret <- data %>%
        dplyr::ungroup() %>%
        dplyr::mutate(.model = purrr::pmap(
            .l         = list(.model, .model_id, seeds),
            .f         = function(obj, id, seed) {

                if (control$verbose) {
                    cli::cli_alert_info(cli::col_grey("Refitting Model: Model ID {id}"))
                }

                ret <- with_task_seed(seed, rng_kind = rng_kind, safe_modeltime_refit(
                    obj,
                    data    = new_data,
                    control = control,
                    ...
                ))

                res <- ret %>% purrr::pluck("result")

                if (!is.null(ret$error)) message(stringr::str_glue("Model {id} Error: {conditionMessage(ret$error)}"))

                if (control$verbose) {
                    if (is.null(res)) {
                        cli::cli_alert_danger(cli::col_grey("Model Failed Refitting: Model ID {id}"))
                    } else {
                        cli::cli_alert_success(cli::col_grey("Model Successfully Refitted: Model ID {id}"))
                    }
                }

                return(res)
            })
        )

    # PRINT TOTAL TIME
    if (control$verbose) {
        t <- Sys.time()
        message(stringr::str_glue("Total time | {round(t-t1, 3)} seconds"))
    }

    return(ret)

}

modeltime_refit_parallel <- function(object, data, ..., control) {

    t1 <- Sys.time()

    new_data <- data
    data     <- object # object is a Modeltime Table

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
    safe_modeltime_refit <- purrr::safely(mdl_time_refit, otherwise = NULL, quiet = FALSE)

    ret <- data %>% dplyr::ungroup()

    # BEGIN LOOP
    if (control$verbose) {
        t <- Sys.time()
        message(stringr::str_glue(" Beginning Parallel Loop | {round(t-t1, 3)} seconds"))
    }

    # Tasks seed themselves, so skip doFuture's check for undeclared RNG use
    local_task_seed_loop()

    # Ship only the models (not the whole modeltime table with its
    # calibration data) to the workers
    mod_list <- refit_models_foreach(
        models     = ret$.model,
        seeds      = seeds,
        new_data   = new_data,
        control    = control,
        dots       = list(...),
        rng_kind   = rng_kind,
        safe_refit = safe_modeltime_refit,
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

    # Recombine models with modeltime table
    ret <- ret %>%
        dplyr::mutate(.model = models)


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
    with_task_seed <- with_task_seed

    if (!refit_model_tasks(control$allow_par)) {
        return(
            foreach::foreach(
                i         = seq_along(models),
                seed      = seeds,
                .inorder  = TRUE,
                .packages = get_foreach_packages(control),
                .verbose  = FALSE
            ) %op% {

                mod <- with_task_seed(seed, rng_kind = rng_kind, do.call(
                    safe_refit,
                    c(list(models[[i]], new_data, control = control), dots)
                ))

                list(res = mod$result, err = mod$error)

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

        mod <- with_task_seed(seed, rng_kind = rng_kind, do.call(
            safe_refit,
            c(list(model_env$model, new_data, control = control), dots)
        ))

        list(res = mod$result, err = mod$error)

    }
}

# TRUE when refit_models_foreach() runs a task per model: with `%dopar%` on
# doFuture or on a fork backend (doParallel started with `cores` on Unix, or
# doMC). FALSE for doParallel with a cluster, other backends and `%do%`.
refit_model_tasks <- function(allow_par) {
    use_dopar(allow_par) &&
        isTRUE(foreach::getDoParName() %in% c("doFuture", "doParallelMC", "doMC"))
}


# #' @export
# modeltime_refit_xy.mdl_time_tbl <- function(object, x, y, ..., control = NULL) {
#     rlang::abort("Only models and workflows trained using `fit()` are supported at this time.")
# }


# REFIT ----

#' Modeltime Refit Helpers
#'
#' Used for low-level refitting of modeltime, parnsip and workflow models
#' These functions are not intended for user use.
#'
#' @inheritParams modeltime_refit
#'
#' @return A tibble with forecast features
#'
#' @keywords internal
#'
#' @export
mdl_time_refit <- function(object, data, ..., control = NULL) {
    UseMethod("mdl_time_refit", object)
}

#' @export
mdl_time_refit.default <- function(object, data, ..., control = NULL) {
    cli::cli_abort("No method for an object of class: {.obj_type_friendly {object}}. .")
}

#' @export
mdl_time_refit.workflow <- function(object, data, ..., control = NULL) {

    ret <- object %>% fit(data)

    return(ret)

}

#' @export
mdl_time_refit.model_fit <- function(object, data, ...,  control = NULL) {

    model_spec <- object$spec

    form <- object %>% pull_parsnip_preprocessor()

    ret <- model_spec %>%
        parsnip::fit(form, data = data)

    return(ret)

}

#' @export
mdl_time_refit.recursive <- function(object, data, ..., control = NULL) {

    if (inherits(object, "model_fit")) {

        # Swap out train_tail
        train_tail_old <- object$spec$train_tail

        # The new tail is the end of the refit data in date order
        object$spec$train_tail <- recursive_refit_tail(data, n = nrow(train_tail_old))

        # Refit
        object <- mdl_time_refit.model_fit(object, data, ..., control = control)

        # Reconstruct class
        .class        <- class(object)
        class(object) <- c(.class[1], "recursive", .class[2])


    } else {

        # Get transformer
        transformer <- object$fit$fit$spec$transform

        # Create new train tail
        train_tail_old <- object$fit$fit$spec$train_tail
        chunk_size_old <- object$fit$fit$spec$chunk_size

        train_tail_new <- recursive_refit_tail(data, n = nrow(train_tail_old))

        # Refit
        object <- mdl_time_refit.workflow(object, data, ..., control = control)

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
mdl_time_refit.recursive_panel <- function(object, data, ..., control = NULL) {

    if (inherits(object, "model_fit")) {

        # Swap out train_tail
        train_tail_old <- object$spec$train_tail

        # Keep as many rows per id as the longest stored tail. Predict uses
        # the same size, and a shorter tail leaves lags of long series NA.
        n <- as.integer(max(table(train_tail_old[[object$spec$id]])))

        object$spec$train_tail <- recursive_refit_tail(data, n = n, id = object$spec$id)

        # Refit
        object <- mdl_time_refit.model_fit(object, data, ..., control = control)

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

        train_tail_new <- recursive_refit_tail(data, n = n, id = object$fit$fit$spec$id)

        id_old <- object$fit$fit$spec$id
        chunk_size_old <- object$fit$fit$spec$chunk_size

        # Refit
        object <- mdl_time_refit.workflow(object, data, ..., control = control)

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
# mdl_time_refit_xy.workflow <- function(object, x, y, control = NULL, ...) {
#     rlang::abort("Using 'mdl_time_refit_xy()' on a workflow object is not allowed. Try using 'modeltime_refit()'.")
# }
#
# #' @export
# mdl_time_refit_xy.model_fit <- function(object, x, y, control = NULL, ...) {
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
# mdl_time_refit_xy.default <- function(object, x, y, control = NULL, ...) {
#     rlang::abort(paste0("No method for class '", class(object)[1], "'."))
# }
