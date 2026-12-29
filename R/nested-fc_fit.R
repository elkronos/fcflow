

#' Fit models to nested time series
#'
#' @description
#' Fits one or more workflows to each time series in a nested data frame.
#' `fc_nested_fit()` does the following for each time series:
#'
#' 1. Fits each model to the training split.
#' 2. Measures the accuracy on the testing split and logs it. Get it with
#'    [extract_nested_test_accuracy()].
#' 3. Forecasts the testing split and logs the forecast. Get it with
#'    [extract_nested_test_forecast()].
#' 4. Logs each model that fails, with the stage that failed. Get the errors with
#'    [extract_nested_error_report()].
#'
#' @inheritParams fc_accuracy
#' @inheritParams fc_forecast
#' @param nested_data Nested time series data with train/test splits. See
#'  [split_nested_timeseries()].
#' @param ... Workflows to fit to each time series. If you name an argument, the name
#'  becomes the description of its model.
#' @param model_list An optional `list()` of workflows, fitted together with those in
#'  `...`. The names of the list become the descriptions of the models.
#' @param control Settings for printing and parallel processing. See
#'  [control_nested_fit()].
#' @param date_var The name of the date column of the rows, as a string. The models keep it.
#'  `NULL` (the default) keeps the choice made earlier, if any. See [fc_calibrate()].
#'
#' @return A Nested Model Table: the id, `.actual_data`, `.future_data` and `.splits`
#'  columns of `nested_data`, and a new column `.model_tables` with a Model Table of
#'  the fitted and calibrated models for each time series.
#'
#' @details
#'
#' ## Preparing the data
#'
#' Create `nested_data` with [extend_timeseries()], [nest_timeseries()] and
#' [split_nested_timeseries()]. If you nest the data by hand, see
#' [nest_timeseries()] for the rules on the id column.
#'
#' ## Supplying the models
#'
#' Pass workflows in `...`, in `model_list` or in both. If you name a model, as in
#' `fc_nested_fit(nested_data, ets = wflw_ets)` or `model_list = list(ets = wflw_ets)`,
#' the Model Tables, accuracy, forecasts and error report show the name in
#' `.model_desc`. A model without a name gets the description of the fitted model in
#' capital letters, without regressors, punctuation or digits: "ETS(M,AD,M)" becomes
#' "ETSMADM".
#'
#' You can also pass fitted parsnip models (`model_fit` objects) and objects of any
#' other class with its own `fc_model_refit()` method. Extension packages can register
#' such methods. The function stops when you supply no models, or an object without
#' such a method.
#'
#' @export
fc_nested_fit <- function(nested_data, ...,
                                 model_list = NULL,
                                 metric_set = default_forecast_accuracy_metric_set(),
                                 conf_interval = 0.95,
                                 conf_method = "conformal_default",
                                 control = control_nested_fit(),
                                 date_var = NULL) {


    # CHECKS ----
    check_date_var_arg(date_var)

    # TODO:
    # - Nested Data Structure
    # - Requires .splits column

    # Check model_list
    # - inherits() accepts list subclasses; a single workflow is not a list
    if (!is.null(model_list)) {
        if (!inherits(model_list, "list")) {
            rlang::abort("`model_list` must be a list. Try using a `list()` of tidymodels workflow objects.")
        }
    }

    model_list <- check_nested_model_list(append(list(...), model_list))

    # Wrong settings would otherwise show only after every model was fitted
    check_conf_settings(conf_interval, conf_method)
    check_nested_conf_method(conf_method)
    model_list <- set_named_dates(model_list, date_var)
    if (has_named_dates(model_list) && ".actual_data" %in% names(nested_data)) {
        check_named_dates(model_list, purrr::detect(nested_data$.actual_data, is.data.frame), "nested_data")
    }

    # Parallel or Sequential
    if ((control$cores > 1) && control$allow_par) {
        model_list <- pin_models(model_list)
        ret <- fc_nested_fit_parallel(
            nested_data,
            model_list    = model_list,
            metric_set    = metric_set,
            conf_interval = conf_interval,
            conf_method   = conf_method,
            control       = control
        )
    } else {
        ret <- fc_nested_fit_sequential(
            nested_data,
            model_list    = model_list,
            metric_set    = metric_set,
            conf_interval = conf_interval,
            conf_method   = conf_method,
            control       = control
        )
    }

    return(ret)

}

fc_nested_fit_parallel <- function(nested_data,
                                          model_list,
                                          metric_set = default_forecast_accuracy_metric_set(),
                                          conf_interval = 0.95,
                                          conf_method = "conformal_default",
                                          control = control_nested_fit()) {


    t1 <- Sys.time()

    # HANDLE INPUTS ----

    id_text <- nested_id_text(nested_data)

    nested_data <- nested_data %>%
        dplyr::ungroup() %>%
        dplyr::select(dplyr::all_of(c(id_text, ".actual_data", ".future_data", ".splits")))

    # One seed per id, drawn before the backend starts as in the sequential path
    seeds    <- draw_task_seeds(nrow(nested_data))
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
    nested_fit_id  <- nested_fit_id
    with_task_seed <- with_task_seed

    # BEGIN LOOP -----
    if (control$verbose) {
        t <- Sys.time()
        message(stringr::str_glue(" Beginning Parallel Loop | {round(t-t1, 3)} seconds"))
    }

    # Tasks seed themselves, so skip doFuture's check for undeclared RNG use
    local_task_seed_loop()

    ret <- foreach::foreach(
        x                   = nested_data$.splits,
        d                   = nested_data$.actual_data,
        id                  = nested_data[[id_text]],
        seed                = seeds,
        .inorder            = TRUE,
        .packages           = get_foreach_packages(control),
        .verbose            = FALSE
    ) %op% {

        with_task_seed(seed, rng_kind = rng_kind, options = fit_opts, nested_fit_id(
            x             = x,
            d             = d,
            id            = id,
            id_text       = id_text,
            model_list    = model_list,
            metric_set    = metric_set,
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

    nested_fit_results(
        nested_data   = nested_data,
        id_text       = id_text,
        results       = ret,
        model_list    = model_list,
        metric_set    = metric_set,
        conf_interval = conf_interval,
        conf_method   = conf_method,
        control       = control,
        t1            = t1
    )

}

fc_nested_fit_sequential <- function(nested_data,
                                            model_list,
                                            metric_set = default_forecast_accuracy_metric_set(),
                                            conf_interval = 0.95,
                                            conf_method = "conformal_default",
                                            control = control_nested_fit()) {

    t1 <- Sys.time()

    # HANDLE INPUTS ----

    id_text <- nested_id_text(nested_data)

    nested_data <- nested_data %>%
        dplyr::ungroup() %>%
        dplyr::select(dplyr::all_of(c(id_text, ".actual_data", ".future_data", ".splits")))

    n_ids   <- nrow(nested_data)

    # One seed per id, drawn as in the parallel path
    seeds    <- draw_task_seeds(n_ids)
    rng_kind <- RNGkind()

    # SETUP PROGRESS
    progress_env <- rlang::env()

    if (!control$verbose) cli::cli_progress_bar("Fitting models on training data...", total = n_ids, .envir = progress_env)

    # LOOP LOGIC ----

    ret <- purrr::map(seq_len(n_ids), function(i) {

        id <- nested_data[[id_text]][i]

        if (control$verbose) cli::cli_alert_info("[{i}/{n_ids}] Starting Model Table: ID {id}...")

        res <- with_task_seed(seeds[[i]], rng_kind = rng_kind, nested_fit_id(
            x             = nested_data$.splits[[i]],
            d             = nested_data$.actual_data[[i]],
            id            = id,
            id_text       = id_text,
            model_list    = model_list,
            metric_set    = metric_set,
            conf_interval = conf_interval,
            conf_method   = conf_method,
            verbose       = control$verbose
        ))

        # Finish ----

        if (control$verbose) cli::cli_alert_success("[{i}/{n_ids}] Finished Model Table: ID {id}")
        if (control$verbose) cat("\n")

        if (!control$verbose) cli::cli_progress_update(.envir = progress_env)

        res
    })

    if (!control$verbose) cli::cli_progress_done(.envir = progress_env)

    nested_fit_results(
        nested_data   = nested_data,
        id_text       = id_text,
        results       = ret,
        model_list    = model_list,
        metric_set    = metric_set,
        conf_interval = conf_interval,
        conf_method   = conf_method,
        control       = control,
        t1            = t1
    )

}

# Fit, calibrate, measure and forecast all models for one id. Used by the
# sequential and the parallel loop, so both log the same errors.
nested_fit_id <- function(x, d, id, id_text, model_list, metric_set,
                          conf_interval, conf_method, verbose = FALSE) {

    log <- nested_error_log(id_text, id)

    model_ids   <- seq_along(model_list)
    model_names <- model_list_names(model_list)
    model_descs <- dplyr::coalesce(model_names, unname(purrr::map_chr(model_list, get_model_description)))

    # Fit ----
    if (is.null(x)) {

        fitted <- vector("list", length(model_list))

        log$add(
            model_ids, model_descs, "fit",
            "This id has no train/test split. Check the warnings from `split_nested_timeseries()`."
        )

    } else {

        safe_fit   <- purrr::safely(fc_model_refit, otherwise = NULL, quiet = TRUE)
        train_data <- dplyr::slice(d, .env$x$idx_train)

        fitted <- purrr::map(model_ids, function(i) {

            fit_list <- suppress_nested_conditions(
                safe_fit(model_list[[i]], data = train_data),
                on_warning = function(w) log$warn(i, model_descs[[i]], "fit", w)
            )

            if (!is.null(fit_list$error)) {
                err <- nested_error_text(fit_list$error)
                log$add(i, model_descs[[i]], "fit", err)
                if (verbose) cli::cli_alert_danger("Model {i} Failed {model_descs[[i]]}: {err}")
            } else if (verbose) {
                cli::cli_alert_success("Model {i} Passed {model_descs[[i]]}.")
            }

            fit_list$result
        })
    }

    is_fit <- !purrr::map_lgl(fitted, is.null)

    # Convert to Model Table -----
    ret <- tibble::tibble(
        .model = fitted
    ) %>%
        tibble::rowid_to_column(var = ".model_id") %>%
        dplyr::mutate(.model_desc = nested_model_desc(.model, .env$model_names))

    class(ret) <- c("fc_tbl", class(ret))

    test_data <- if (is.null(x)) d[0, , drop = FALSE] else dplyr::slice(d, .env$x$idx_test)

    # Calibration and the test forecast predict test_data with the same
    # models: the forecast reuses the predictions of the calibration
    local_prediction_reuse()

    # Calibration ----
    if (any(is_fit)) {

        calibrated <- tryCatch(
            run_quietly(
                fc_calibrate(ret, test_data),
                on_warning = function(w) log$warn(NA, NA, "calibration", w)
            ),
            error = function(e) e
        )

        if (inherits(calibrated, "error")) {
            log$add(ret$.model_id[is_fit], ret$.model_desc[is_fit], "calibration", nested_error_text(calibrated))
        } else {
            ret <- calibrated
            log_failed_calibrations(log, ret, is_fit, test_data)
        }
    }

    # Test Accuracy ----
    # Problems are logged for calibrated models. The others have a row for
    # the stage that failed.
    log_accuracy <- function(model_id, text) {
        rows <- match(model_id, ret$.model_id)
        ok   <- if (".type" %in% names(ret)) !is.na(ret$.type[rows]) else rep(FALSE, length(rows))
        for (k in which(ok)) log$add(model_id[k], ret$.model_desc[rows[k]], "accuracy", text[k])
    }
    acc_tbl <- tryCatch(
        withCallingHandlers(
            run_quietly(
                fc_accuracy(ret, metric_set = metric_set),
                on_warning = function(w) log$warn(NA, NA, "accuracy", w)
            ),
            fc_accuracy_problem = function(cnd) log_accuracy(cnd$model_id, cnd$text)
        ) %>%
            tibble::add_column(!! id_text := id, .before = 1),
        error = function(e) {
            if (any(is_fit)) log_accuracy(ret$.model_id, rep(nested_error_text(e), nrow(ret)))
            NULL
        }
    )

    if (is.null(acc_tbl)) {
        acc_tbl <- tibble::tibble(
            !! id_text := id,
            .model_id   = ret$.model_id,
            .model_desc = "NULL"
        )
    }

    # Test Forecast ----
    fcast_tbl <- NULL
    if (any(is_fit)) {
        fcast_tbl <- nested_forecast_and_log(
            log           = log,
            object        = ret,
            is_fit        = is_fit,
            stage         = "test_forecast",
            id_text       = id_text,
            id            = id,
            new_data      = test_data,
            actual_data   = d,
            conf_interval = conf_interval,
            conf_method   = conf_method
        )
    }

    list(
        fc_tbl = ret,
        error_list   = log$get(),
        warning_list = log$get_warnings(),
        acc_tbl      = acc_tbl,
        fcast_tbl    = fcast_tbl
    )
}

# Descriptions of the models of a nested Model Table: the name a model was
# given in the model list (`model_names`, NA for none), else the description
# of the fitted model (NULL when the fit failed), shortened to letters
# without the regressors
nested_model_desc <- function(models, model_names = NULL) {
    desc <- short_model_desc(unname(purrr::map_chr(models, get_model_description)))
    if (is.null(model_names)) return(desc)
    dplyr::coalesce(model_names, desc)
}

# A model description shortened to letters without the regressors, as the
# nested model tables show it: "ETS(M,AD,M)" becomes "ETSMADM"
short_model_desc <- function(desc) {
    desc <- gsub("[[:punct:][:digit:][:cntrl:]]", "", desc)
    trimws(gsub(" WITH.*$", "", desc))
}

# The names given to the models of a nested fit (NA for none), named by
# .model_id. The model list in the "model_list_tbl" attribute keeps them.
nested_model_names <- function(object) {
    tbl <- attr(object, "model_list_tbl")
    if (is.null(tbl)) return(NULL)
    stats::setNames(model_list_names(tbl$.model), tbl$.model_id)
}

nested_fit_results <- function(nested_data, id_text, results, model_list, metric_set,
                               conf_interval, conf_method, control, t1) {

    model_list_tbl <- tibble::tibble(
        .model_id = seq_along(model_list),
        .model    = model_list
    )

    # CONSOLIDATE RESULTS

    fc_list <- results %>% purrr::map(purrr::pluck("fc_tbl"))
    error_list    <- results %>% purrr::map(purrr::pluck("error_list"))
    acc_list      <- results %>% purrr::map(purrr::pluck("acc_tbl"))
    fcast_list    <- results %>% purrr::map(purrr::pluck("fcast_tbl"))

    # FORMAT RESULTS ----

    fc_tables_list   <- tibble::tibble(.model_tables = fc_list)
    nested_fc_object <- nested_data %>% dplyr::bind_cols(fc_tables_list)

    error_tbl <- bind_nested_errors(error_list, id_text, nested_data[[id_text]])
    warning_tbl <- bind_nested_warnings(results, id_text, nested_data[[id_text]])
    acc_tbl   <- acc_list %>% dplyr::bind_rows()
    fcast_tbl <- fcast_list %>% dplyr::bind_rows()

    # FINISH TIMING ----
    t2 <- Sys.time()

    time_elapsed <- difftime(t2, t1, units = "auto") %>%
        utils::capture.output() %>%
        stringr::str_remove("Time difference of ")

    if (control$verbose) cli::cli_inform(stringr::str_glue("Finished in: {time_elapsed}."))

    # STRUCTURE ----

    class(nested_fc_object) <- c("fc_nested_tbl", class(nested_fc_object))

    attr(nested_fc_object, "id")                  <- id_text
    attr(nested_fc_object, "model_list_tbl")      <- model_list_tbl
    attr(nested_fc_object, "conf_interval")       <- conf_interval
    attr(nested_fc_object, "no_conf_interval")    <- is.null(conf_interval)
    attr(nested_fc_object, "conf_method")         <- conf_method
    attr(nested_fc_object, "metric_set")          <- metric_set
    attr(nested_fc_object, "error_tbl")           <- error_tbl
    attr(nested_fc_object, "warning_tbl")         <- warning_tbl
    attr(nested_fc_object, "accuracy_tbl")        <- acc_tbl
    attr(nested_fc_object, "test_forecast_tbl")   <- fcast_tbl
    attr(nested_fc_object, "best_selection_tbl")  <- NULL
    attr(nested_fc_object, "future_forecast_tbl") <- NULL
    attr(nested_fc_object, "fit_column")          <- ".splits"
    attr(nested_fc_object, "time_elapsed")        <- time_elapsed

    warn_nested_errors(error_tbl)
    signal_nested_warnings(warning_tbl)

    return(nested_fc_object)

}


# NESTED ERROR LOGGING ----

# A small logger for one id. Rows have the id, .model_id, .model_desc,
# .stage ("fit", "calibration", "accuracy", "test_forecast", "future_forecast" or
# "forecast") and .error_desc.
#
# Warnings go to a table of their own, with .warning_desc and .class. The same
# text is logged once per id: the test forecast repeats the calibration's.
nested_error_log <- function(id_text, id) {
    rows     <- list()
    warnings <- list()
    seen     <- character()
    list(
        warn = function(model_id, model_desc, stage, w) {
            # The error report has these
            if (inherits(w, "fc_models_failed")) return(invisible(NULL))
            text <- nested_error_text(w)
            key  <- paste(model_id, text)
            if (key %in% seen) return(invisible(NULL))
            seen <<- c(seen, key)
            warnings[[length(warnings) + 1]] <<- tibble::tibble(
                !! id_text := id,
                .model_id     = as.integer(model_id),
                .model_desc   = as.character(model_desc),
                .stage        = stage,
                .warning_desc = text,
                .class        = class(w)[1]
            )
            invisible(NULL)
        },
        get_warnings = function() dplyr::bind_rows(warnings),
        add = function(model_id, model_desc, stage, message) {
            if (length(model_id) == 0) return(invisible(NULL))
            rows[[length(rows) + 1]] <<- tibble::tibble(
                !! id_text := id,
                .model_id   = as.integer(model_id),
                .model_desc = as.character(model_desc),
                .stage      = stage,
                .error_desc = as.character(message)
            )
            invisible(NULL)
        },
        get = function() dplyr::bind_rows(rows)
    )
}

bind_nested_errors <- function(error_list, id_text, id_values) {
    empty <- tibble::tibble(
        !! id_text := id_values[0],
        .model_id   = integer(0),
        .model_desc = character(0),
        .stage      = character(0),
        .error_desc = character(0)
    )
    dplyr::bind_rows(c(list(empty), error_list))
}

# The warnings of all ids. `.class` stays in the table for signal_nested_warnings()
bind_nested_warnings <- function(results, id_text, id_values) {
    empty <- tibble::tibble(
        !! id_text := id_values[0],
        .model_id     = integer(0),
        .model_desc   = character(0),
        .stage        = character(0),
        .warning_desc = character(0),
        .class        = character(0)
    )
    dplyr::bind_rows(c(list(empty), purrr::map(results, "warning_list")))
}

# Warnings that say a result is wrong are signalled as one warning for all ids.
# Other warnings, such as those of a model fit, are only announced.
signal_nested_warnings <- function(warning_tbl) {

    warning_tbl <- warn_nested_date_guesses(warning_tbl)

    if (nrow(warning_tbl) == 0) return(invisible(NULL))

    what <- c(
        fc_forecast_dates          = "Forecasts are attached to the wrong dates, because dates are skipped, repeated or out of order.",
        fc_conformal_few_residuals = "Split conformal intervals cover less than requested, because there are too few test rows.",
        fc_outcome_step_skipped    = "Predictions and actual values can be on different scales, because recipe steps with `skip = TRUE` transform the outcome.",
        fc_outcome_scales          = "The models have the outcome on different scales, so their test metrics cannot be compared."
    )
    found <- intersect(names(what), warning_tbl$.class)
    if (length(found) > 0) {
        n_ids <- purrr::map_int(found, function(cl) length(unique(warning_tbl[[1]][warning_tbl$.class == cl])))
        lines <- paste0(what[found], " Ids: ", n_ids, ".")
        rlang::warn(c(
            "Some results of the nested models are not reliable:",
            stats::setNames(lines, rep("x", length(lines))),
            i = "Use `extract_nested_warning_report()` to review the warnings."
        ), class = "fc_nested_unreliable")
    } else {
        rlang::inform("Some models gave warnings. Use `extract_nested_warning_report()` to review them.")
    }
    invisible(NULL)
}

# One warning for the models of all ids whose date column is a guess. Returns the other rows.
warn_nested_date_guesses <- function(warning_tbl) {
    is_guess <- warning_tbl$.class %in% "fc_date_column_guessed"
    if (any(is_guess)) {
        lines <- unique(warning_tbl$.warning_desc[is_guess])
        more  <- length(lines) - 1
        rlang::warn(c(
            lines[1],
            "i" = if (more > 0) paste0("Other ids have ", more, " other warning(s) of this kind."),
            "i" = paste0(
                "Ids: ", length(unique(warning_tbl[[1]][is_guess])),
                ". Use `extract_nested_warning_report()` to review the warnings."
            )
        ), class = "fc_date_column_guessed")
    }
    warning_tbl[!is_guess, ]
}

nested_error_text <- function(e) {
    cli::ansi_strip(conditionMessage(e))
}

warn_nested_errors <- function(error_tbl) {
    if (nrow(error_tbl) > 0) {
        stages <- paste(unique(error_tbl$.stage), collapse = ", ")
        rlang::warn(stringr::str_glue(
            "Some models had errors ({stages}). Use `extract_nested_error_report()` to review errors."
        ))
    }
}

# Evaluate without printing, messages or warnings
run_quietly <- function(expr, on_warning = NULL) {
    res <- NULL
    utils::capture.output({
        res <- suppress_nested_conditions(expr, on_warning = on_warning)
    })
    res
}

# Evaluate with messages and warnings muffled. rlang messages and warnings
# are turned off instead: rlang counts a muffled condition with a frequency
# limit as shown, so the user's next direct call in the session would not
# show it. Examples are the constant regressor message of a fit and the
# pooled-MASE warning of fc_accuracy().
#
# `on_warning` is called with each warning. rlang then signals its warnings
# ("verbose"), also without counting them.
suppress_nested_conditions <- function(expr, on_warning = NULL) {
    rlang::local_options(
        rlib_message_verbosity = "quiet",
        rlib_warning_verbosity = if (is.null(on_warning)) "quiet" else "verbose"
    )
    suppressMessages(withCallingHandlers(expr, warning = function(w) {
        if (!is.null(on_warning)) on_warning(w)
        invokeRestart("muffleWarning")
    }))
}

# Calibration of single models can fail while others succeed. Their .type
# is NA; predict again to recover the message.
log_failed_calibrations <- function(log, object, is_fit, test_data) {
    failed <- which(is_fit & is.na(object$.type))
    for (k in failed) {
        msg <- tryCatch({
            run_quietly(calc_residuals(object$.model[[k]], test_data = test_data))
            "Calibration returned no residuals."
        }, error = function(e) nested_error_text(e))
        log$add(object$.model_id[k], object$.model_desc[k], "calibration", msg)
    }
    invisible(NULL)
}

# Forecast, then log fitted models that failed or are missing from the output
nested_forecast_and_log <- function(log, object, is_fit, stage, id_text, id, ...) {

    fcast <- tryCatch(
        suppress_nested_conditions(
            fc_forecast(object = object, ...),
            on_warning = function(w) log$warn(NA, NA, stage, w)
        ),
        error = function(e) e
    )

    if (inherits(fcast, "error")) {
        log$add(object$.model_id[is_fit], object$.model_desc[is_fit], stage, nested_error_text(fcast))
        return(NULL)
    }

    model_errors <- attr(fcast, "error_tbl")
    missing      <- is_fit & !object$.model_id %in% fcast$.model_id

    for (k in which(missing)) {
        msg <- "The model is missing from the forecast output."
        if (!is.null(model_errors) && object$.model_id[k] %in% model_errors$.model_id) {
            msg <- model_errors$.error_desc[match(object$.model_id[k], model_errors$.model_id)]
        }
        log$add(object$.model_id[k], object$.model_desc[k], stage, msg)
    }

    fcast %>%
        tibble::add_column(!! id_text := id, .before = 1)
}

# Nested fit refits each model with fc_model_refit(). It takes tidymodels
# workflows, fitted parsnip models and objects of any other class with its own
# fc_model_refit() method, such as ensembles from an extension package.
check_nested_model_list <- function(model_list) {

    if (length(model_list) == 0) {
        rlang::abort("No models were supplied. Pass tidymodels workflow objects in `...` or `model_list`.")
    }

    is_model <- purrr::map_lgl(model_list, has_fc_model_refit_method)

    if (!all(is_model)) {
        bad     <- which(!is_model)
        classes <- purrr::map_chr(model_list[bad], function(m) paste(class(m), collapse = "/"))
        bad_txt <- paste0(bad, " <", classes, ">", collapse = ", ")
        rlang::abort(stringr::str_glue(
            "All models must be tidymodels workflows, fitted parsnip models, or objects of a ",
            "class with its own `fc_model_refit()` method. These are not: {bad_txt}."
        ))
    }

    model_list
}

# TRUE if fc_model_refit() dispatches to a method other than the default one,
# which only raises an error
has_fc_model_refit_method <- function(object) {
    classes <- setdiff(class(object), "default")
    any(purrr::map_lgl(classes, function(cl) {
        !is.null(utils::getS3method("fc_model_refit", cl, optional = TRUE))
    }))
}

#' @export
print.fc_nested_tbl <- function(x, ...) {

    # Collect inputs
    fit_col <- attr(x, 'fit_column')
    n_models_with_errors <- attr(x, "error_tbl") %>%
        dplyr::pull(.model_id) %>%
        unique() %>%
        length()
    conf_interval <- attr(x, 'conf_interval')
    conf_method   <- attr(x, 'conf_method')
    if (is.null(conf_method)) {conf_method <- "conformal_default"}

    cat("# Nested Model Table\n")
    cat("  ")
    cli::cli_text(cli::col_grey("Trained on: {fit_col} | Forecast Errors: [{n_models_with_errors}] | Conf Method: {conf_method} | Conf Interval: {conf_interval}"))
    # cli::cli_rule()
    y <- x
    class(y) <- class(y)[!(class(y) %in% c("fc_nested_tbl"))]
    print(y, ...)
    invisible(x)
}






