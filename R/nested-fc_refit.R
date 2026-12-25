
# NESTED REFIT ----

#' Refit a Nested Model Table
#'
#' @description
#' Refits the models of each time series to all of its actual data and forecasts
#' its future data. `fc_nested_refit()` does the following for each time series:
#'
#' 1. Refits each model to `.actual_data`.
#' 2. Forecasts `.future_data` and logs the forecast. Get it with
#'    [extract_nested_future_forecast()].
#' 3. Logs each model that fails, with the stage that failed. Get the errors with
#'    [extract_nested_error_report()].
#'
#' @param object A Nested Model Table from [fc_nested_fit()]. Use
#'  [fc_nested_select_best()] first to refit only the best model of each time series.
#' @param control Settings for printing and parallel processing. See
#'  [control_nested_refit()].
#'
#' @return A Nested Model Table with the refitted models. Its error and warning reports
#'  cover the refit and replace those of the fit. A time series without
#'  `.future_data` gets refitted models and an error in the report, but no forecast.
#'
#' @export
fc_nested_refit <- function(object, control = control_nested_refit()) {

    UseMethod("fc_nested_refit", object)

}

#' @export
fc_nested_refit.fc_nested_tbl <- function(object, control = control_nested_refit()) {

    # Parallel or Sequential
    if ((control$cores > 1) && control$allow_par) {
        object$.model_tables <- purrr::map(object$.model_tables, function(tbl) {
            if (!is.null(tbl)) tbl$.model <- pin_models(tbl$.model)
            tbl
        })
        ret <- fc_nested_refit_parallel(
            object        = object,
            control       = control
        )
    } else {
        ret <- fc_nested_refit_sequential(
            object        = object,
            control       = control
        )
    }

    return(ret)

}

# *** PARALLEL *** ----

fc_nested_refit_parallel <- function(object, control) {

    t1 <- Sys.time()

    # HANDLE INPUTS ----

    id_text <- attr(object, "id")

    object <- object %>%
        dplyr::select(dplyr::all_of(id_text), ".actual_data", ".future_data", ".splits", ".model_tables")

    conf_interval <- attr(object, "conf_interval")

    conf_method <- attr(object, "conf_method")
    if (is.null(conf_method)) {conf_method <- "conformal_default"}

    # Names given to the models at the fit
    model_names <- nested_model_names(object)

    # One seed per id, drawn before the backend starts as in the sequential path
    seeds    <- draw_task_seeds(nrow(object))
    rng_kind <- RNGkind()
    fit_opts <- fit_options()

    # Parallel Detection
    is_par_setup <- foreach::getDoParWorkers() > 1

    # If parallel processing is not set up, set up parallel backend.
    # The teardown stops workers started here, also on error.
    par_setup_info <- setup_parallel_processing(control, is_par_setup, t1)
    on.exit(par_setup_info$teardown(), add = TRUE)

    # Setup Foreach
    `%op%` <- get_operator(allow_par = control$allow_par)

    # foreach exports objects from this frame only, so bind the helpers here
    nested_refit_id <- nested_refit_id
    with_task_seed  <- with_task_seed

    # BEGIN LOOP -----
    if (control$verbose) {
        t <- Sys.time()
        message(stringr::str_glue(" Beginning Parallel Loop | {round(t-t1, 3)} seconds"))
    }

    # Tasks seed themselves, so skip doFuture's check for undeclared RNG use
    local_task_seed_loop()

    ret <- foreach::foreach(
        x                   = object$.model_tables,
        d                   = object$.actual_data,
        f                   = object$.future_data,
        id                  = object[[id_text]],
        seed                = seeds,
        .inorder            = TRUE,
        .packages           = get_foreach_packages(control),
        .verbose            = FALSE
    ) %op% {

        with_task_seed(seed, rng_kind = rng_kind, options = fit_opts, nested_refit_id(
            x             = x,
            d             = d,
            f             = f,
            id            = id,
            id_text       = id_text,
            conf_interval = conf_interval,
            conf_method   = conf_method,
            model_names   = model_names
        ))

    } # END LOOP | returns ret

    # Finish Parallel Backend ----
    #   Close clusters if we set up internally.
    finish_parallel_processing(
        control, par_setup_info$clusters_made, par_setup_info$cl, t1,
        teardown = par_setup_info$teardown, internal = par_setup_info$internal
    )

    nested_refit_results(object, ret, id_text, control, t1)

}

# *** SEQUENTIAL *** ----
fc_nested_refit_sequential <- function(object, control) {

    t1 <- Sys.time()

    # HANDLE INPUTS ----

    id_text <- attr(object, "id")

    object <- object %>%
        dplyr::select(dplyr::all_of(id_text), ".actual_data", ".future_data", ".splits", ".model_tables")

    n_ids   <- nrow(object)

    conf_interval <- attr(object, "conf_interval")

    conf_method <- attr(object, "conf_method")
    if (is.null(conf_method)) {conf_method <- "conformal_default"}

    # Names given to the models at the fit
    model_names <- nested_model_names(object)

    # One seed per id, drawn as in the parallel path
    seeds    <- draw_task_seeds(n_ids)
    rng_kind <- RNGkind()

    # SETUP PROGRESS
    progress_env <- rlang::env()

    if (!control$verbose) cli::cli_progress_bar("Fitting models on actual data...", total = n_ids, .envir = progress_env)

    # LOOP LOGIC ----

    ret <- purrr::map(seq_len(n_ids), function(i) {

        id <- object[[id_text]][i]

        if (control$verbose) cli::cli_alert_info("[{i}/{n_ids}] Starting Model Table: ID {id}...")

        res <- with_task_seed(seeds[[i]], rng_kind = rng_kind, nested_refit_id(
            x             = object$.model_tables[[i]],
            d             = object$.actual_data[[i]],
            f             = object$.future_data[[i]],
            id            = id,
            id_text       = id_text,
            conf_interval = conf_interval,
            conf_method   = conf_method,
            verbose       = control$verbose,
            model_names   = model_names
        ))

        # Finish ----

        if (control$verbose) cli::cli_alert_success("[{i}/{n_ids}] Finished Model Table: ID {id}")
        if (control$verbose) cat("\n")

        if (!control$verbose) cli::cli_progress_update(.envir = progress_env)

        res
    })

    if (!control$verbose) cli::cli_progress_done(.envir = progress_env)

    nested_refit_results(object, ret, id_text, control, t1)
}

# Refit all models for one id on its actual data and forecast its future
# data. Used by the sequential and the parallel loop.
# `model_names`: the names given to the models at the fit, named by .model_id
nested_refit_id <- function(x, d, f, id, id_text, conf_interval, conf_method, verbose = FALSE,
                            model_names = NULL) {

    log <- nested_error_log(id_text, id)

    model_ids  <- x$.model_id
    model_list <- x$.model

    # A model with a name keeps it as its description
    model_names <- if (is.null(model_names)) {
        rep(NA_character_, length(model_ids))
    } else {
        unname(model_names[as.character(model_ids)])
    }

    safe_fit <- purrr::safely(fc_model_refit, otherwise = NULL, quiet = TRUE)

    if (length(model_list) == 0) {
        log$add(NA_integer_, NA_character_, "fit", "There are no models to refit for this id.")
    }

    # Refit each model ----
    refitted <- purrr::map(seq_along(model_list), function(k) {

        mod    <- model_list[[k]]
        mod_id <- model_ids[[k]]
        desc   <- dplyr::coalesce(model_names[k], get_model_description(mod))

        if (is.null(mod)) {
            log$add(
                mod_id, desc, "fit",
                "There is no model to refit. It failed to fit, or no best model was selected for this id."
            )
            return(NULL)
        }

        fit_list <- suppress_nested_conditions(
            safe_fit(mod, data = d),
            on_warning = function(w) log$warn(mod_id, desc, "fit", w)
        )

        if (!is.null(fit_list$error)) {
            err <- nested_error_text(fit_list$error)
            log$add(mod_id, desc, "fit", err)
            if (verbose) cli::cli_alert_danger("Model {mod_id} Failed {desc}: {err}")
        } else if (verbose) {
            cli::cli_alert_success("Model {mod_id} Passed {desc}.")
        }

        fit_list$result
    })

    is_fit <- !purrr::map_lgl(refitted, is.null)

    # Convert to Model Table -----
    ret <- tibble::tibble(
        .model = refitted
    ) %>%
        dplyr::mutate(.model_id = as.integer(.env$model_ids)) %>%
        dplyr::mutate(.model_desc = nested_model_desc(.model, .env$model_names))

    # Add calibration
    tryCatch({
        ret <- ret %>%
            dplyr::bind_cols(x[c(".type", ".calibration_data")])
    }, error = function(e) {
        # If calibration does not exist, do nothing
    })

    # Update class
    class(ret) <- c("fc_tbl", class(ret))

    # Future Forecast ----
    fcast_tbl <- NULL
    if (any(is_fit) && (is.null(f) || nrow(f) == 0)) {
        # fc_forecast() without new data would forecast the test rows again
        log$add(
            ret$.model_id[is_fit], ret$.model_desc[is_fit], "future_forecast",
            "This id has no `.future_data` to forecast. Use `extend_timeseries()` before `nest_timeseries()`."
        )
    } else if (any(is_fit)) {
        fcast_tbl <- nested_forecast_and_log(
            log           = log,
            object        = ret,
            is_fit        = is_fit,
            stage         = "future_forecast",
            id_text       = id_text,
            id            = id,
            new_data      = f,
            actual_data   = d,
            conf_interval = conf_interval,
            conf_method   = conf_method
        )
    }

    list(
        fc_tbl = ret,
        error_list   = log$get(),
        warning_list = log$get_warnings(),
        fcast_tbl    = fcast_tbl
    )
}

nested_refit_results <- function(object, results, id_text, control, t1) {

    # CONSOLIDATE RESULTS

    fc_list <- results %>% purrr::map(purrr::pluck("fc_tbl"))
    error_list    <- results %>% purrr::map(purrr::pluck("error_list"))
    fcast_list    <- results %>% purrr::map(purrr::pluck("fcast_tbl"))

    # FORMAT RESULTS ----

    nested_fc_object <- object %>%
        dplyr::mutate(.model_tables = .env$fc_list)

    error_tbl <- bind_nested_errors(error_list, id_text, object[[id_text]])

    warning_tbl <- bind_nested_warnings(results, id_text, object[[id_text]])

    fcast_tbl <- fcast_list %>% dplyr::bind_rows()

    # FINISH TIMING ----
    t2 <- Sys.time()

    time_elapsed <- difftime(t2, t1, units = "auto") %>%
        utils::capture.output() %>%
        stringr::str_remove("Time difference of ")

    if (control$verbose) cli::cli_inform(stringr::str_glue("Finished in: {time_elapsed}."))

    # STRUCTURE ----

    attr(nested_fc_object, "error_tbl")           <- error_tbl
    attr(nested_fc_object, "warning_tbl")         <- warning_tbl
    attr(nested_fc_object, "future_forecast_tbl") <- fcast_tbl
    attr(nested_fc_object, "fit_column")          <- ".actual_data"
    attr(nested_fc_object, "time_elapsed")        <- time_elapsed

    warn_nested_errors(error_tbl)
    signal_nested_warnings(warning_tbl)

    return(nested_fc_object)
}

