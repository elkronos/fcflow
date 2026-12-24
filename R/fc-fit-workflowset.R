# FCFLOW FIT WORKFLOWSET ----

#' Fit a `workflowset` object to one or multiple time series
#'
#' This is a wrapper for `fit()` that takes a
#' `workflowset` object and fits each model on one or multiple
#' time series either sequentially or in parallel.
#'
#' @param object A workflow_set object, created with workflowsets::workflow_set().
#' @param data A `tibble` that contains data to fit the models.
#' @param control An object used to modify the fitting process. See [control_fit_workflowset()].
#' @param ... Not currently used.
#'
#' @details
#' Each workflow is fitted as it is in the set. A workflow with parameters marked with
#' `tune()` cannot be fitted, so `fc_fit_workflowset()` stops and names them. Tune the
#' set first (for example with `workflowsets::workflow_map()`), then fit a set of
#' workflows that hold the chosen values (see `tune::finalize_workflow()` and
#' `workflowsets::as_workflow_set()`).
#'
#' @seealso
#' [control_fit_workflowset()]
#'
#' @examplesIf rlang::is_installed("workflowsets")
#' library(parsnip)
#' library(recipes)
#' library(workflowsets)
#' library(dplyr)
#' library(lubridate)
#' library(timetk)
#'
#' data_set <- m4_monthly
#'
#' # SETUP WORKFLOWSETS
#'
#' rec1 <- recipe(value ~ date + id, data_set) %>%
#'     step_mutate(date_num = as.numeric(date)) %>%
#'     step_mutate(month_lbl = lubridate::month(date, label = TRUE)) %>%
#'     step_dummy(all_nominal(), one_hot = TRUE)
#'
#' mod1 <- linear_reg() %>% set_engine("lm")
#'
#' mod2 <- exp_smoothing() %>% set_engine("ets")
#'
#' wfsets <- workflowsets::workflow_set(
#'     preproc = list(rec1 = rec1),
#'     models  = list(
#'         mod1 = mod1,
#'         mod2 = mod2
#'     ),
#'     cross   = TRUE
#' )
#'
#' # FIT WORKFLOWSETS
#' # - Returns a Model Table with fitted workflowsets
#'
#' wfsets %>% fc_fit_workflowset(data_set)
#'
#' @return
#' A Model Table containing one or more fitted models.
#' @export
fc_fit_workflowset <- function(object, data, ..., control = control_fit_workflowset()) {

    if (!inherits(object, "workflow_set")){
        cli::cli_abort("object argument must be a `workflow_set` object created with {.fn workflowsets::workflow_set}.")
    }

    # A workflow with tune() placeholders cannot be fitted
    check_workflowset_tune_args(object)

    # Parallel or Sequential
    if ((control$cores > 1) && control$allow_par) {
        models <- fc_fit_workflowset_parallel(object, data = data, control = control, ...)
    } else {
        models <- fc_fit_workflowset_sequential(object, data = data, control = control, ...)
    }

    names(models) <- NULL

    .model_desc <- toupper(object$wflow_id)

    fc_table_obj <- models %>% as_fc_table_from_workflowset(.model_desc = .model_desc)

    return(fc_table_obj)

}

# Stop when workflows of the set have parameters marked with tune(). Each
# would otherwise fail to fit and leave a NULL model in the table.
check_workflowset_tune_args <- function(object, call = rlang::caller_env()) {

    ids <- as.character(object$wflow_id)

    tune_names <- purrr::map(ids, function(id) {
        wflw <- workflowsets::extract_workflow(object, id = id)
        recipes::tune_args(wflw)$id
    })

    has_tune <- lengths(tune_names) > 0
    if (!any(has_tune)) return(invisible(NULL))

    lines <- paste0(ids[has_tune], ": ", purrr::map_chr(tune_names[has_tune], paste, collapse = ", "))
    lines <- gsub("}", "}}", gsub("{", "{{", lines, fixed = TRUE), fixed = TRUE)

    cli::cli_abort(
        c(
            "These workflows have parameters marked with {.code tune()}, which cannot be fitted:",
            stats::setNames(lines, rep("*", length(lines))),
            i = paste(
                "Tune them first, then fit workflows that hold the chosen values: for example,",
                "pass the result of {.fn tune::select_best} to {.fn tune::finalize_workflow}",
                "and build a set of the finalized workflows with {.fn workflowsets::as_workflow_set}."
            )
        ),
        call = call
    )
}

fc_fit_workflowset_sequential <- function(object, data, control, ...) {

    t1 <- Sys.time()

    .models  <- object %>%
        dplyr::mutate(wflow_id = forcats::as_factor(wflow_id)) %>%
        dplyr::group_by(wflow_id) %>%
        dplyr::group_split()

    safe_fit <- purrr::safely(parsnip::fit, otherwise = NULL, quiet = TRUE)

    # One seed per model, drawn as in the parallel path
    seeds    <- draw_task_seeds(length(.models))
    rng_kind <- RNGkind()

    # Setup progress

    # BEGIN LOOP
    # if (control$verbose) {
    #     t <- Sys.time()
    #     message(stringr::str_glue("Beginning Sequential Loop | {round(t-t1, 3)} seconds"))
    # }

    models <- .models %>%
        purrr::imap(
            .f = function(obj, id) {

                if (control$verbose) {
                    cli::cli_alert_info(cli::col_grey("Fitting Model: {id}"))
                }

                mod <- workflowsets::extract_workflow(object, id = as.character(obj$wflow_id))

                ret <- with_task_warnings(
                    with_task_seed(seeds[[id]], rng_kind = rng_kind, safe_fit(mod, data = data))
                )
                signal_task_warnings(ret$warnings, id)

                res <- ret %>% purrr::pluck("result")

                if (!is.null(ret$error)) message(stringr::str_glue("Model {id} Error: {conditionMessage(ret$error)}"))

                if (control$verbose) {
                    if (is.null(res)) {
                        cli::cli_alert_danger(cli::col_grey("Model Failed Fitting: {id}"))
                    } else {
                        cli::cli_alert_success(cli::col_grey("Model Successfully Fitted: {id}"))
                    }
                }

                return(res)


            }
        )

    # PRINT TOTAL TIME
    if (control$verbose) {
        t <- Sys.time()
        message(stringr::str_glue("Total time | {round(t-t1, 3)} seconds"))
    }

    return(models)


}

fc_fit_workflowset_parallel <- function(object, data, control, ...) {

    t1 <- Sys.time()

    # Model List
    # - Keep wflow_id and info, in this order, so column 2 of each row is
    #   info whatever the column order of the workflow set
    .models  <- object %>%
        dplyr::select(dplyr::all_of(c("wflow_id", "info"))) %>%
        dplyr::mutate(wflow_id = forcats::as_factor(wflow_id)) %>%
        dplyr::group_by(wflow_id) %>%
        dplyr::group_split()

    # One seed per model, drawn before the backend starts as in the sequential path
    seeds    <- draw_task_seeds(length(.models))
    rng_kind <- RNGkind()
    # foreach exports objects from this frame only, so bind the helper here
    with_task_seed     <- with_task_seed
    with_task_warnings <- with_task_warnings

    # Parallel Detection
    is_par_setup <- foreach::getDoParWorkers() > 1

    # If parallel processing is not set up, set up parallel backend.
    # The teardown stops workers started here, also on error.
    par_setup_info <- setup_parallel_processing(control, is_par_setup, t1)
    on.exit(par_setup_info$teardown(), add = TRUE)

    # Setup Foreach
    `%op%` <- get_operator(allow_par = control$allow_par)

    # Setup Safe Modeling
    safe_fit <- purrr::safely(parsnip::fit, otherwise = NULL, quiet = FALSE)

    # BEGIN LOOP
    if (control$verbose) {
        t <- Sys.time()
        message(stringr::str_glue(" Beginning Parallel Loop | {round(t-t1, 3)} seconds"))
    }

    # Tasks seed themselves, so skip doFuture's check for undeclared RNG use
    local_task_seed_loop()

    ret <- foreach::foreach(
        this_model          = .models,
        seed                = seeds,
        .inorder            = TRUE,
        .packages           = get_foreach_packages(control),
        .verbose            = FALSE
    ) %op% {

        # Take the workflow by name: the set's columns can be in any order
        mod <- this_model$info[[1]]$workflow[[1]]

        mod <- with_task_warnings(with_task_seed(seed, rng_kind = rng_kind, safe_fit(mod, data)))

        list(res = mod$result, err = mod$error, warnings = mod$warnings)

    }

    # Collect models
    models <- ret %>% purrr::map(~ .x$res)

    # Collect errors
    error_messages <- ret %>% purrr::map(~ .x$err)
    purrr::iwalk(
        error_messages,
        function (e, id) {
            if (!is.null(e)) message(stringr::str_glue("Model {id} Error: {conditionMessage(e)}"))
        }
    )

    purrr::iwalk(ret, function(x, id) signal_task_warnings(x$warnings, id))

    # Finish Parallel Backend. Close clusters if we set up internally.
    finish_parallel_processing(
        control, par_setup_info$clusters_made, par_setup_info$cl, t1,
        teardown = par_setup_info$teardown, internal = par_setup_info$internal
    )

    if (control$verbose) {
        t <- Sys.time()
        message(stringr::str_glue(" Total time | {round(t-t1, 3)} seconds"))
    }


    return(models)

}

# CREATE MODEL GRID ----

#' Helper to make `parsnip` model specs from a `dials` parameter grid
#'
#' @param grid A tibble that forms a grid of parameters to adjust
#' @param f_model_spec A `parsnip` model specification function. It can be
#'  a function name (quoted or unquoted), a namespaced function such as
#'  `parsnip::boost_tree`, or a function object, including one defined locally.
#' @param engine_name A name of an engine to use. Gets passed to `parsnip::set_engine()`.
#' @param ... Static parameters that get passed to the f_model_spec
#' @param engine_params A `list` of additional parameters that can be passed to the
#'  engine via `parsnip::set_engine(...)`.
#'
#' @details
#'
#' This is a helper function that combines `dials` grids with
#' `parsnip` model specifications. The intent is to make it easier
#' to generate `workflowset` objects for forecast evaluations
#' with `fc_fit_workflowset()`.
#'
#' The process follows:
#'
#' 1. Generate a grid (hyperparemeter combination)
#' 2. Use `create_model_grid()` to apply the parameter combinations to
#'    a parsnip model spec and engine.
#'
#' The output contains ".model" column that can be used as a list
#' of models inside the `workflow_set()` function.
#'
#' @return
#' Tibble with a new colum named `.models`
#'
#'
#' @seealso
#' - [dials::grid_regular()]: For making parameter grids.
#' - [workflowsets::workflow_set()]: For creating a `workflowset` from the `.models` list stored in the ".models" column.
#' - [fc_fit_workflowset()]: For fitting a `workflowset` to forecast data.
#'
#' @examples
#'
#' library(dials)
#' library(parsnip)
#'
#' # Parameters that get optimized
#' grid_tbl <- grid_regular(
#'     learn_rate(),
#'     levels = 3
#' )
#'
#' # Generate model specs
#' grid_tbl %>%
#'     create_model_grid(
#'         f_model_spec = boost_tree,
#'         engine_name  = "xgboost",
#'         # Static boost_tree() args
#'         mode = "regression",
#'         # Static set_engine() args
#'         engine_params = list(
#'             max_depth = 5
#'         )
#'     )
#'
#' @export
create_model_grid <- function(grid, f_model_spec, engine_name, ..., engine_params = list()) {

    f_model_fn <- find_model_spec_fn(rlang::enquo(f_model_spec))

    model_list <- seq_len(nrow(grid)) %>%
        purrr::map(.f = function(x) {

            params <- grid %>%
                dplyr::slice(.env$x) %>%
                as.list() %>%
                append(list(...))

            do.call(f_model_fn, params)
        }) %>%
        purrr::map(.f = function(x) {
            x %>% parsnip::set_engine(engine = engine_name, !!! engine_params)
        })

    dplyr::bind_cols(grid, tibble::tibble(.models = model_list))

}


# HELPERS -----

# Finds the model spec function given to create_model_grid(): a bare or quoted
# name (looked up where the user called from, then in fcflow's namespace and
# the search path), a namespaced call such as parsnip::boost_tree, or a function
find_model_spec_fn <- function(f_quo, call = rlang::caller_env()) {

    f_expr <- rlang::quo_get_expr(f_quo)
    f_env  <- rlang::quo_get_env(f_quo)

    lookup <- function(f_name) {
        fn <- get0(f_name, envir = f_env, mode = "function")
        if (is.null(fn)) fn <- get0(f_name, envir = topenv(), mode = "function")
        fn
    }

    if (is.symbol(f_expr) || rlang::is_string(f_expr)) {
        fn <- lookup(rlang::as_string(f_expr))
        if (is.function(fn)) return(fn)
    }

    value <- rlang::eval_tidy(f_quo)
    if (rlang::is_string(value)) value <- lookup(value)

    if (!is.function(value)) {
        cli::cli_abort(
            "{.arg f_model_spec} must be a model specification function, such as {.fn parsnip::boost_tree}, or its name.",
            call = call
        )
    }

    value
}

as_fc_table_from_workflowset <- function(.l, .model_desc) {

    ret <- tibble::tibble(
        .model = .l
    ) %>%
        tibble::rowid_to_column(var = ".model_id")

    # CHECKS
    # validate_model_classes(ret, accept_classes = c("model_fit", "workflow", "fc_ensemble"))
    # validate_models_are_trained(ret)
    validate_models_are_not_null(ret, msg_main = "Some models failed during fitting: fc_fit_workflowset()")

    # CREATE FCFLOW OBJECT
    ret <- ret %>%
        dplyr::mutate(.model_desc = .env$.model_desc)

    class(ret) <- c("fc_tbl", class(ret))

    return(ret)
}
