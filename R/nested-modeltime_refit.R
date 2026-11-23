
# NESTED REFIT ----

#' Refits a Nested Modeltime Table
#'
#' @description
#' Refits a Nested Modeltime Table to actual data using the following process:
#'
#' 1. Models are iteratively refit to .actual_data.
#' 2. Any model that returns an error while refitting or forecasting the future data
#'  is logged with the stage that failed.
#'  Errors can be retrieved with [extract_nested_error_report()]
#' 3. Forecast is predicted on future_data and is logged.
#'  Forecast can be retrieved with [extract_nested_future_forecast()]
#'
#' @param object A Nested Modeltime Table
#' @param control Used to control verbosity and parallel processing. See [control_nested_refit()].
#'
#' @export
modeltime_nested_refit <- function(object, control = control_nested_refit()) {

    UseMethod("modeltime_nested_refit", object)

}

#' @export
modeltime_nested_refit.nested_mdl_time <- function(object, control = control_nested_refit()) {

    # Parallel or Sequential
    if ((control$cores > 1) && control$allow_par) {
        ret <- modeltime_nested_refit_parallel(
            object        = object,
            control       = control
        )
    } else {
        ret <- modeltime_nested_refit_sequential(
            object        = object,
            control       = control
        )
    }

}

# *** PARALLEL *** ----

modeltime_nested_refit_parallel <- function(object, control) {

    t1 <- Sys.time()

    # HANDLE INPUTS ----

    id_text <- attr(object, "id")

    object <- object %>%
        dplyr::select(dplyr::one_of(id_text), ".actual_data", ".future_data", ".splits", ".modeltime_tables")

    conf_interval <- attr(object, "conf_interval")

    conf_method <- attr(object, "conf_method")
    if (is.null(conf_method)) {conf_method <- "conformal_default"}

    # One seed per id, drawn before the backend starts as in the sequential path
    seeds    <- draw_task_seeds(nrow(object))
    rng_kind <- RNGkind()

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
        x                   = object$.modeltime_tables,
        d                   = object$.actual_data,
        f                   = object$.future_data,
        id                  = object[[id_text]],
        seed                = seeds,
        .inorder            = TRUE,
        .packages           = get_foreach_packages(control),
        .verbose            = FALSE
    ) %op% {

        with_task_seed(seed, rng_kind = rng_kind, nested_refit_id(
            x             = x,
            d             = d,
            f             = f,
            id            = id,
            id_text       = id_text,
            conf_interval = conf_interval,
            conf_method   = conf_method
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
modeltime_nested_refit_sequential <- function(object, control) {

    t1 <- Sys.time()

    # HANDLE INPUTS ----

    id_text <- attr(object, "id")

    object <- object %>%
        dplyr::select(dplyr::one_of(id_text), ".actual_data", ".future_data", ".splits", ".modeltime_tables")

    n_ids   <- nrow(object)

    conf_interval <- attr(object, "conf_interval")

    conf_method <- attr(object, "conf_method")
    if (is.null(conf_method)) {conf_method <- "conformal_default"}

    # One seed per id, drawn as in the parallel path
    seeds    <- draw_task_seeds(n_ids)
    rng_kind <- RNGkind()

    # SETUP PROGRESS
    progress_env <- rlang::env()

    if (!control$verbose) cli::cli_progress_bar("Fitting models on actual data...", total = n_ids, .envir = progress_env)

    # LOOP LOGIC ----

    ret <- purrr::map(seq_len(n_ids), function(i) {

        id <- object[[id_text]][i]

        if (control$verbose) cli::cli_alert_info(stringr::str_glue("[{i}/{n_ids}] Starting Modeltime Table: ID {id}..."))

        res <- with_task_seed(seeds[[i]], rng_kind = rng_kind, nested_refit_id(
            x             = object$.modeltime_tables[[i]],
            d             = object$.actual_data[[i]],
            f             = object$.future_data[[i]],
            id            = id,
            id_text       = id_text,
            conf_interval = conf_interval,
            conf_method   = conf_method,
            verbose       = control$verbose
        ))

        # Finish ----

        if (control$verbose) cli::cli_alert_success(stringr::str_glue("[{i}/{n_ids}] Finished Modeltime Table: ID {id}"))
        if (control$verbose) cat("\n")

        if (!control$verbose) cli::cli_progress_update(.envir = progress_env)

        res
    })

    if (!control$verbose) cli::cli_progress_done(.envir = progress_env)

    nested_refit_results(object, ret, id_text, control, t1)
}

# Refit all models for one id on its actual data and forecast its future
# data. Used by the sequential and the parallel loop.
nested_refit_id <- function(x, d, f, id, id_text, conf_interval, conf_method, verbose = FALSE) {

    log <- nested_error_log(id_text, id)

    model_ids  <- x$.model_id
    model_list <- x$.model

    safe_fit <- purrr::safely(mdl_time_refit, otherwise = NULL, quiet = TRUE)

    if (length(model_list) == 0) {
        log$add(NA_integer_, NA_character_, "fit", "There are no models to refit for this id.")
    }

    # Refit each model ----
    refitted <- purrr::map(seq_along(model_list), function(k) {

        mod    <- model_list[[k]]
        mod_id <- model_ids[[k]]
        desc   <- get_model_description(mod)

        if (is.null(mod)) {
            log$add(
                mod_id, desc, "fit",
                "There is no model to refit. It failed to fit, or no best model was selected for this id."
            )
            return(NULL)
        }

        fit_list <- suppressMessages(suppressWarnings(safe_fit(mod, data = d)))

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

    # Convert to Modeltime Table -----
    ret <- tibble::tibble(
        .model = refitted
    ) %>%
        dplyr::mutate(.model_id = as.integer(model_ids)) %>%
        dplyr::mutate(.model_desc = purrr::map_chr(.model, .f = get_model_description)) %>%

        # Simplify Naming
        dplyr::mutate(.model_desc = gsub("[[:punct:][:digit:][:cntrl:]]", "", .model_desc)) %>%
        dplyr::mutate(.model_desc = gsub(" WITH.*$", "", .model_desc))

    # Add calibration
    tryCatch({
        ret <- ret %>%
            dplyr::bind_cols(x[c(".type", ".calibration_data")])
    }, error = function(e) {
        # If calibration does not exist, do nothing
    })

    # Update class
    class(ret) <- c("mdl_time_tbl", class(ret))

    # Future Forecast ----
    fcast_tbl <- NULL
    if (any(is_fit)) {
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
        mdl_time_tbl = ret,
        error_list   = log$get(),
        fcast_tbl    = fcast_tbl
    )
}

nested_refit_results <- function(object, results, id_text, control, t1) {

    # CONSOLIDATE RESULTS

    mdl_time_list <- results %>% purrr::map(purrr::pluck("mdl_time_tbl"))
    error_list    <- results %>% purrr::map(purrr::pluck("error_list"))
    fcast_list    <- results %>% purrr::map(purrr::pluck("fcast_tbl"))

    # FORMAT RESULTS ----

    nested_modeltime <- object %>%
        dplyr::mutate(.modeltime_tables = mdl_time_list)

    error_tbl <- bind_nested_errors(error_list, id_text, object[[id_text]])

    fcast_tbl <- fcast_list %>% dplyr::bind_rows()

    # FINISH TIMING ----
    t2 <- Sys.time()

    time_elapsed <- difftime(t2, t1, units = "auto") %>%
        utils::capture.output() %>%
        stringr::str_remove("Time difference of ")

    if (control$verbose) cli::cli_inform(stringr::str_glue("Finished in: {time_elapsed}."))

    # STRUCTURE ----

    attr(nested_modeltime, "error_tbl")           <- error_tbl
    attr(nested_modeltime, "future_forecast_tbl") <- fcast_tbl
    attr(nested_modeltime, "fit_column")          <- ".actual_data"
    attr(nested_modeltime, "time_elapsed")        <- time_elapsed

    warn_nested_errors(error_tbl)

    return(nested_modeltime)
}

