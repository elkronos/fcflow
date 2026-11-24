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
    # calibration data) to the workers, each model to the worker that refits it
    mod_list <- refit_models_foreach(
        models     = ret$.model,
        seeds      = seeds,
        new_data   = new_data,
        control    = control,
        dots       = list(...),
        rng_kind   = rng_kind,
        safe_refit = safe_modeltime_refit,
        `%op%`     = `%op%`,
        n_chunks   = refit_n_chunks(ret$.model, allow_par = control$allow_par)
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

# Refit the models in a foreach loop over chunks of models, so each worker
# receives only the models it refits, each model once.
#
# Model i goes to chunk ((i - 1) %% n_chunks) + 1, and each chunk is one
# foreach task that refits its models in turn, each with its own seed. The
# results go back in table order, so they match the sequential refit. A chunk
# is one message: an environment that its models share, such as the frame of
# a function that fitted them, is serialized once per chunk.
#
# refit_n_chunks() sets the number of chunks. Main exported every model to
# every worker and handed out one model per task to the next free worker.
# P2-7 first sent each model as a task of its own, and doParallel serializes
# each task by itself: 8 lm models fitted in one function whose frame holds
# 40 MB sent 153 MB to each worker instead of 38 MB, and took 2.5 times as
# long. Time relative to main's loop run alternately in the same process
# (median of 9 to 27 rounds, 2 workers on 4 shared CPUs), and MB sent to the
# busiest worker:
#
#                          20 lm      8 lm, one   6 models,   the same,    5 models of
#                          workflows  40 MB frame ets 5th     slow first   the P2 timings
#   doParallel  main        1    1.2  1    38     1    0.6    1    0.6     1    1.0
#     a task per model      1.15 0.8  2.54 153    1.07 0.5    1.09 0.6     1.07 1.0
#     one chunk per worker  0.92 0.6  0.53 38     1.12 0.5    1.30 0.5     1.22 0.5
#     preschedule = TRUE    0.86 0.6  0.45 38     0.81 0.5    1.49 0.5     1.09 0.9
#     two chunks per worker 0.97 0.6  1.16 76     0.91 0.5    1.13 0.6     1.04 1.0
#   doFuture    main        1    1.2  1    38     1    0.7    1    0.7     1    1.0
#     a task per model      1.00 0.7  0.99 38     1.05 0.6    1.02 0.6     1.02 0.9
#     one chunk per worker  0.96 0.7  1.00 38     1.18 0.6    0.93 0.6     1.09 0.6
#     two chunks per worker 0.99 0.7  1.03 38     1.16 0.5    0.97 0.6     1.21 0.6
#
# No split stays within 5 percent of main in every case, and a fixed split
# cannot follow uneven refit times. One chunk per worker sends the least but
# was up to 49 percent slower with doParallel. Two chunks per worker leave
# each worker about two tasks. A workflow set also lists its models
# preprocessor by preprocessor, so when the number of model specs divides the
# number of chunks, the interleaved split puts every model of one spec in one
# chunk, and one worker refits all the slow ones. With doParallel and 2
# workers (median of 5 to 7 refits, one process per version), seconds and MB
# sent to the busiest worker:
#
#                                      main          two chunks    as now
#                                      s     MB      s     MB      s     MB
#   8 models, every 4th takes 1 s      1.65  0.6     2.47  0.3     1.61  0.5
#   12 models, every 4th takes 0.8 s   2.19  0.9     3.05  0.5     2.22  0.5
#   24 models, lognormal times         4.77  1.7     6.20  0.9     4.79  1.2
#   20 lm workflows                    0.69  1.2     0.68  0.6     0.67  0.8
#   workflow set, 2 slow RF of 8       1.80  38      2.49  38      1.76  20
#   8 lm, one 40 MB frame              1.07  38      0.89  76      0.97  76
#   16 lm, one 40 MB frame             1.36  39      0.94  77      0.80  77
#
# So refit_n_chunks() keeps one task per model, which lets doParallel give
# each model to the next free worker and still sends each model once. Only
# when the models share environments that per-model tasks would send again,
# for more than half the size of the models (refit_models_share_envs()), does
# it ask for two chunks per worker, as for the last two rows. A shared
# environment then goes out once per chunk. clusterApplyLB can hand one
# worker up to w + 1 of the 2w chunks, so that worker can receive it up to
# w + 1 times, and these chunks keep the models of one spec together.
# doFuture makes one future per worker from consecutive iterations, as on
# main, so there each model stays a chunk of its own; other splits only
# changed which models share a future. Fork backends (doParallel started
# with `cores` on Unix, and doMC) send no task to their workers, so there
# each model stays a chunk of its own too, and the check is skipped.
#
# Each chunk travels in an environment of its own. doFuture scans iterated
# values for globals, and for a fitted model that takes 10 to 90 ms and
# collects objects from the user's workspace whose names appear in stored
# calls (such as `data` or `x`). It does not look inside environments.
#
# The names doFuture finds are looked up from this function's frame. A stored
# call that contains `..1` (as a purrr lambda kept in a recipe step does)
# cannot be looked up from a frame whose `...` is empty, so this function has
# no `...`.
refit_models_foreach <- function(models, seeds, new_data, control, dots,
                                 rng_kind, safe_refit, `%op%`,
                                 n_chunks = length(models)) {

    # foreach exports objects from this frame only, so bind the helper here
    with_task_seed <- with_task_seed

    # Model i goes to chunk ((i - 1) %% n_chunks) + 1
    n_models <- length(models)
    if (!is.finite(n_chunks) || n_chunks < 1) n_chunks <- n_models
    n_chunks <- min(n_models, as.integer(n_chunks))
    chunk_of <- (seq_len(n_models) - 1L) %% n_chunks + 1L

    # doParallel exports every name of the loop body that this frame holds,
    # also a name after `$`, so the chunk fields have names of their own
    chunk_envs <- lapply(seq_len(n_chunks), function(j) {
        env <- new.env(parent = emptyenv())
        env$chunk_models <- models[chunk_of == j]
        env$chunk_seeds  <- seeds[chunk_of == j]
        env
    })

    chunk_results <- foreach::foreach(
        chunk     = chunk_envs,
        .inorder  = TRUE,
        .packages = get_foreach_packages(control),
        .verbose  = FALSE
    ) %op% {

        # Each model with its own seed, as in the sequential refit
        lapply(seq_along(chunk$chunk_models), function(pos) {
            mod <- with_task_seed(chunk$chunk_seeds[[pos]], rng_kind = rng_kind, do.call(
                safe_refit,
                c(list(chunk$chunk_models[[pos]], new_data, control = control), dots)
            ))
            list(res = mod$result, err = mod$error)
        })

    }

    # Back to table order
    mod_list <- vector("list", n_models)
    for (j in seq_len(n_chunks)) {
        mod_list[chunk_of == j] <- chunk_results[[j]]
    }
    mod_list
}



# Number of chunks for refit_models_foreach(). Without a parallel backend
# (`%do%`), each model is a chunk of its own. doFuture makes one future per
# worker from consecutive iterations, as it did on main, so there each model
# is an iteration of its own and doFuture groups them. Fork backends
# (doParallelMC, doMC) hand the workers a forked copy of this session and
# serialize no task, so splitting saves nothing and each model is a chunk of
# its own, as on main. Other backends, such as doParallel with a cluster, give
# each task to the next free worker: one task per model keeps that balancing
# and sends each model once. Only when the models share environments that
# each of those tasks would send again do they go in two chunks per worker.
refit_n_chunks <- function(models, allow_par) {
    n_models <- length(models)
    if (!use_dopar(allow_par)) {
        return(n_models)
    }
    backend <- foreach::getDoParName()
    if (isTRUE(backend %in% c("doFuture", "doParallelMC", "doMC"))) {
        return(n_models)
    }
    if (!refit_models_share_envs(models)) {
        return(n_models)
    }
    2L * foreach::getDoParWorkers()
}

# TRUE when one task per model would send environments that several models
# reach again, for more than half the size of the models and for at least
# 1 MB.
#
# A first pass streams each model to the null device with a reference hook
# that records which models reach each environment. An environment that an
# earlier model reached is recorded for this model too and not written again.
# The pass makes no serialized copy of a model: serializing each model to a
# raw vector, as 210ee00 did, took 0.6 s and raised the peak heap by 518 MB
# on a table of 4 xgboost workflows of 125 MB each, whose recipes keep the
# training data. Only the environments that several models reach are then
# serialized, to measure them. The size of the models is the sum of
# utils::object.size(), which leaves out the environments a model reaches,
# plus each shared environment once. Global, base, empty, namespace and
# package environments are never serialized, so they never count.
refit_models_share_envs <- function(models) {

    envs    <- new.env(parent = emptyenv()) # address -> environment
    owners  <- new.env(parent = emptyenv()) # address -> models that reach it
    current <- 0L

    hook <- function(x) {
        # serialize() also passes external pointers and weak references
        if (!is.environment(x)) return(NULL)
        key <- rlang::obj_address(x)
        if (is.null(envs[[key]])) {
            envs[[key]]   <- x
            owners[[key]] <- current
            return(NULL)
        }
        owners[[key]] <- union(owners[[key]], current)
        key
    }

    # nullfile() needs R >= 3.6.0, which DESCRIPTION requires
    con <- file(nullfile(), open = "wb")
    on.exit(close(con), add = TRUE)
    for (i in seq_along(models)) {
        current <- i
        serialize(models[[i]], con, xdr = FALSE, refhook = hook)
    }

    shared <- Filter(
        function(key) length(owners[[key]]) > 1L,
        ls(owners, all.names = TRUE, sorted = FALSE)
    )
    if (length(shared) == 0L) return(FALSE)

    env_bytes <- vapply(shared, function(key) {
        as.numeric(length(serialize(envs[[key]], NULL, xdr = FALSE)))
    }, numeric(1))
    n_owners <- vapply(shared, function(key) length(owners[[key]]), integer(1))

    model_bytes <- vapply(models, function(m) as.numeric(utils::object.size(m)), numeric(1))
    total <- sum(model_bytes) + sum(env_bytes)
    extra <- sum((n_owners - 1L) * env_bytes)
    extra > max(0.5 * total, 2^20)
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
