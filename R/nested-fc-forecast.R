

#' fcflow Nested Forecast
#'
#' Make a new forecast from a Nested Model Table.
#'
#' @param object A Nested Model Table
#' @param h The forecast horizon. Extends the "trained on" data "h" periods
#'  into the future.
#' @param include_actual Whether or not to include the ".actual_data" as part of the forecast.
#'  If FALSE, just returns the forecast predictions.
#' @param conf_interval An estimated confidence interval based on the calibration data.
#'  Defaults to the value logged by [fc_nested_fit()] (0.95 if none was logged).
#'  `NULL` returns forecasts without intervals.
#' @param conf_method Algorithm used to produce confidence intervals, `"conformal_default"` or
#'  `"conformal_split"` (see [fc_forecast()]). Defaults to the method logged by
#'  [fc_nested_fit()] (`"conformal_default"` if none was logged).
#' @param id_subset A sequence of ID's from the model table to subset the forecasting process.
#'  This can speed forecasts up.
#' @param control Used to control verbosity and parallel processing. See [control_nested_forecast()].
#'
#' @details
#'
#' This function is designed to help users that want to make new forecasts other than those
#' that are created during the logging process as part of the nested forecasting workflow.
#'
#' ## Logged Forecasts
#'
#' The logged forecasts can be extracted using:
#'
#' - [extract_nested_future_forecast()]: Extracts the future forecast created after refitting with `fc_nested_refit()`.
#' - [extract_nested_test_forecast()]: Extracts the test forecast created after initial fitting with `fc_nested_fit()`.
#'
#' The problem is that these forecasts are static. The user would need to redo the fitting, model selection,
#' and refitting process to obtain new forecasts. This is why `fc_nested_forecast()` exists. So you can create
#' a new forecast without retraining any models.
#'
#' ## Nested Forecasts
#'
#' The main arguments is
#' `h`, which is a horizon that specifies how far into the future to make the new forecast.
#'
#' - If `h = NULL`, the logged future forecast is returned. If `conf_interval` or `conf_method`
#'   differ from the logged settings, the forecast is made again on each id's `.future_data`
#'   with the new settings.
#' - If `h = 12`, a new forecast will be generated that extends each series 12-periods into the future.
#' - If `h = "2 years"`, a new forecast will be generated that extends each series 2-years into the future.
#'
#' A forecast with `h` does not use `.future_data`, so models that need external regressors
#' fail and are listed in the `"error_tbl"` attribute. Use `h = NULL` to forecast them.
#'
#' Use the `id_subset` to filter the Nested Model Table `object` to just the time series of interest.
#'
#' The `conf_interval` and `conf_method` default to the settings used in [fc_nested_fit()].
#'
#' Use the `control` argument to apply verbosity during the forecasting process and to run forecasts in parallel.
#' Generally, parallel is better if many forecasts are being generated.
#'
#' @export
fc_nested_forecast <- function(object, h = NULL, include_actual = TRUE,
                                      conf_interval = logged_conf_interval(object),
                                      conf_method = attr(object, "conf_method") %||% "conformal_default",
                                      id_subset = NULL,
                                      control = control_nested_forecast()) {

    # Checks
    # - identical() because objects without the attribute give NULL
    fit_column <- attr(object, "fit_column")
    if (!identical(fit_column, ".actual_data")) {
        rlang::abort("The object must be trained on `.actual_data`. Try using `fc_nested_refit()`.")
    }

    UseMethod("fc_nested_forecast", object)

}

# The interval level of the fit: NULL when it was fitted without intervals, and
# 0.95 for objects without the attribute
logged_conf_interval <- function(object) {
    if (isTRUE(attr(object, "no_conf_interval"))) return(NULL)
    attr(object, "conf_interval") %||% 0.95
}

#' @export
fc_nested_forecast.fc_nested_tbl <- function(object, h = NULL, include_actual = TRUE,
                                                      conf_interval = logged_conf_interval(object),
                                                      conf_method = attr(object, "conf_method") %||% "conformal_default",
                                                      id_subset = NULL,
                                                      control = control_nested_forecast()) {

    # Evaluate the defaults before `object` is subset
    force(conf_interval)
    force(conf_method)
    check_nested_conf_method(conf_method)

    logged_settings <- isTRUE(all.equal(conf_interval, logged_conf_interval(object))) &&
        identical(conf_method, attr(object, "conf_method") %||% "conformal_default")

    # New h is not used and the interval settings are the logged ones: return logged forecasts
    if (is.null(h) && logged_settings) {

        if (control$verbose) message("Returning logged future forecast. If new predictions are needed, set `h` for horizon.")
        return(extract_nested_future_forecast(object, .include_actual = include_actual, .id_subset = id_subset))

        # fit_column <- attr(object, "fit_column")
        #
        # if (fit_column == ".actual_data") {
        #     if (control$verbose) message("Returning logged future forecast. If new predictions are needed, set `h` for horizon.")
        #     return(extract_nested_future_forecast(object))
        # } else {
        #     if (control$verbose) message("Returning logged test forecast. If new predictions are needed, set `h` for horizon.")
        #     return(extract_nested_test_forecast(object))
        # }
    }

    if (!is.null(id_subset)) {

        id_text <- attr(object, "id")
        id_expr <- rlang::sym(id_text)

        object <- object %>%
            dplyr::filter(!! id_expr %in% .env$id_subset)
    }

    # Parallel or Sequential
    if ((control$cores > 1) && control$allow_par) {
        ret <- fc_nested_forecast_parallel(
            object         = object,
            # new_data       = new_data,
            h              = h,
            conf_interval  = conf_interval,
            conf_method    = conf_method,
            include_actual = include_actual,
            control        = control
        )
    } else {
        ret <- fc_nested_forecast_sequential(
            object         = object,
            # new_data       = new_data,
            h              = h,
            conf_interval  = conf_interval,
            conf_method    = conf_method,
            include_actual = include_actual,
            control        = control
        )
    }

    return(ret)

}

fc_nested_forecast_sequential <- function(object, h, include_actual, conf_interval, conf_method,
                                                 control) {

    t1 <- Sys.time()

    # HANDLE INPUTS ----

    id_text <- attr(object, "id")

    object <- object %>%
        dplyr::select(dplyr::all_of(id_text), ".actual_data", ".future_data", ".splits", ".model_tables")

    n_ids   <- nrow(object)

    # One seed per id, drawn as in the parallel path
    seeds    <- draw_task_seeds(n_ids)
    rng_kind <- RNGkind()

    # SETUP PROGRESS

    progress_env <- rlang::env()

    if (!control$verbose) cli::cli_progress_bar("Forecast predictions...", total = n_ids, .envir = progress_env)

    # LOOP LOGIC ----

    ret <- purrr::map(seq_len(n_ids), function(i) {

        id <- object[[id_text]][i]

        if (control$verbose) cli::cli_alert_info(stringr::str_glue("[{i}/{n_ids}] Starting Forecast: ID {id}..."))

        res <- with_task_seed(seeds[[i]], rng_kind = rng_kind, nested_forecast_id(
            x             = object$.model_tables[[i]],
            d             = if (include_actual) object$.actual_data[[i]] else NULL,
            f             = object$.future_data[[i]],
            id            = id,
            id_text       = id_text,
            h             = h,
            conf_interval = conf_interval,
            conf_method   = conf_method
        ))

        # Finish ----

        if (control$verbose) {
            if (!is.null(res$fcast_tbl)) {
                cli::cli_alert_success(stringr::str_glue("[{i}/{n_ids}] Finished Forecasting: ID {id}"))
            } else {
                cli::cli_alert_danger(stringr::str_glue("[{i}/{n_ids}] Forecasting Failed: ID {id}"))
            }

        }
        if (control$verbose) cat("\n")

        if (!control$verbose) cli::cli_progress_update(.envir = progress_env)

        res
    })

    if (!control$verbose) cli::cli_progress_done(.envir = progress_env)

    nested_forecast_results(object, ret, id_text, conf_interval, conf_method, control, t1)

}


fc_nested_forecast_parallel <- function(object, h, include_actual, conf_interval, conf_method,
                                               control) {

    t1 <- Sys.time()

    # HANDLE INPUTS ----

    id_text <- attr(object, "id")

    object <- object %>%
        dplyr::select(dplyr::all_of(id_text), ".actual_data", ".future_data", ".splits", ".model_tables")

    # Avoid shipping data to workers when it will be discarded
    actual_list <- if (include_actual) object$.actual_data else vector("list", nrow(object))
    future_list <- if (is.null(h)) object$.future_data else vector("list", nrow(object))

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
    nested_forecast_id <- nested_forecast_id
    with_task_seed     <- with_task_seed

    # BEGIN LOOP -----
    if (control$verbose) {
        t <- Sys.time()
        message(stringr::str_glue(" Beginning Parallel Loop | {round(t-t1, 3)} seconds"))
    }

    # Tasks seed themselves, so skip doFuture's check for undeclared RNG use
    local_task_seed_loop()

    ret <- foreach::foreach(
        x                   = object$.model_tables,
        d                   = actual_list,
        f                   = future_list,
        id                  = object[[id_text]],
        seed                = seeds,
        .inorder            = TRUE,
        .packages           = get_foreach_packages(control),
        .verbose            = FALSE
    ) %op% {

        with_task_seed(seed, rng_kind = rng_kind, nested_forecast_id(
            x             = x,
            d             = d,
            f             = f,
            id            = id,
            id_text       = id_text,
            h             = h,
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

    nested_forecast_results(object, ret, id_text, conf_interval, conf_method, control, t1)

}

# Forecast all models of one id. Used by the sequential and the parallel loop.
# Without `h`, the id's .future_data (`f`) is forecast.
nested_forecast_id <- function(x, d, f, id, id_text, h, conf_interval, conf_method) {

    log <- nested_error_log(id_text, id)

    is_fit <- !purrr::map_lgl(x$.model, is.null)

    model_ids   <- if (length(x$.model_id) > 0) x$.model_id else NA_integer_
    model_descs <- if (length(x$.model_desc) > 0) x$.model_desc else NA_character_

    fcast_tbl <- NULL

    if (!any(is_fit)) {
        log$add(model_ids, model_descs, "forecast", "There is no fitted model to forecast for this id.")
    } else if (is.null(h) && (is.null(f) || nrow(f) == 0)) {
        log$add(
            x$.model_id[is_fit], x$.model_desc[is_fit], "forecast",
            "This id has no `.future_data` to forecast. Set `h` for a new horizon."
        )
    } else {
        fcast_tbl <- nested_forecast_and_log(
            log           = log,
            object        = x,
            is_fit        = is_fit,
            stage         = "forecast",
            id_text       = id_text,
            id            = id,
            h             = h,
            new_data      = if (is.null(h)) f else NULL,
            actual_data   = d,
            conf_interval = conf_interval,
            conf_method   = conf_method
        )
    }

    list(fcast_tbl = fcast_tbl, error_list = log$get(), warning_list = log$get_warnings())
}

nested_forecast_results <- function(object, results, id_text, conf_interval, conf_method, control, t1) {

    # CONSOLIDATE RESULTS

    fcast_list <- results %>% purrr::map(purrr::pluck("fcast_tbl"))
    error_list <- results %>% purrr::map(purrr::pluck("error_list"))

    # FINALIZE RESULTS ----
    ret <- fcast_list %>% dplyr::bind_rows()

    error_tbl <- bind_nested_errors(error_list, id_text, object[[id_text]])

    warning_tbl <- bind_nested_warnings(results, id_text, object[[id_text]])

    # FINISH TIMING ----

    t2 <- Sys.time()

    time_elapsed <- difftime(t2, t1, units = "auto") %>%
        utils::capture.output() %>%
        stringr::str_remove("Time difference of ")

    if (control$verbose) cli::cli_inform(stringr::str_glue("Finished in: {time_elapsed}."))

    # STRUCTURE ----

    class(ret) <- c("fc_nested_forecast_tbl", class(ret))

    attr(ret, "conf_interval")       <- conf_interval
    attr(ret, "conf_method")         <- conf_method
    attr(ret, "error_tbl")           <- error_tbl
    attr(ret, "warning_tbl")         <- warning_tbl
    attr(ret, "fit_column")          <- attr(object, "fit_column")
    attr(ret, "time_elapsed")        <- time_elapsed

    if (nrow(attr(ret, "error_tbl")) > 0) {
        rlang::warn("Some .model_tables had errors during forecasting. Use `extract_nested_error_report()` to review errors.")
    }
    signal_nested_warnings(warning_tbl)

    return(ret)

}

#' @export
print.fc_nested_forecast_tbl <- function(x, ...) {

    # Collect inputs
    fit_col <- attr(x, 'fit_column')
    n_models_with_errors <- attr(x, "error_tbl") %>%
        nrow()
    conf_interval <- attr(x, 'conf_interval')
    conf_method   <- attr(x, 'conf_method')
    if (is.null(conf_method)) {conf_method <- "conformal_default"}

    cat("# Nested Forecast Results\n")
    cat("  ")
    cli::cli_text(cli::col_grey("Trained on: {fit_col} | Forecast Errors: [{n_models_with_errors}] | Conf Method: {conf_method} | Conf Interval: {conf_interval}"))
    # cli::cli_rule()
    y <- x
    class(y) <- class(y)[!(class(y) %in% c("fc_nested_forecast_tbl"))]
    print(y, ...)
    invisible(x)
}
