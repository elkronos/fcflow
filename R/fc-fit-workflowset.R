# FCFLOW FIT WORKFLOWSET ----

#' Fit the workflows of a workflow set
#'
#' Fits each workflow in a `workflow_set` to your data, in sequence or in
#' parallel, and collects the fitted models in a Model Table.
#'
#' @param object A `workflow_set`, created with `workflowsets::workflow_set()`.
#' @param data A tibble with the data to fit the models to. It can hold several time
#'  series.
#' @param control Settings for printing and parallel processing. See
#'  [control_fit_workflowset()].
#' @param ... Not used.
#' @param date_var The name of the date column of the rows, as a string. The models keep it.
#'  `NULL` (the default) keeps the choice made earlier, if any. See [fc_calibrate()].
#'
#' @details
#' `fc_fit_workflowset()` does not tune. If a workflow has parameters marked with
#' `tune()`, it stops and names them. Tune the set first, for example with
#' `workflowsets::workflow_map()`. Then put the chosen values into the workflows
#' with `tune::finalize_workflow()` and build a new set with
#' `workflowsets::as_workflow_set()`.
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
#' # Workflow set: one recipe with two models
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
#' # Fit the workflows. The result is a Model Table.
#' wfsets %>% fc_fit_workflowset(data_set)
#'
#' @return
#' A Model Table with one row per workflow. `.model_desc` holds the workflow id in
#' upper case. A workflow that fails to fit has `NULL` in `.model`, and a message
#' gives the error.
#' @export
fc_fit_workflowset <- function(object, data, ..., control = control_fit_workflowset(), date_var = NULL) {

    check_date_var_arg(date_var)

    if (!inherits(object, "workflow_set")){
        cli::cli_abort("object argument must be a `workflow_set` object created with {.fn workflowsets::workflow_set}.")
    }

    # A workflow with tune() placeholders cannot be fitted
    check_workflowset_tune_args(object)

    object$info <- purrr::map(object$info, function(info) {
        info$workflow <- purrr::map(info$workflow, pin_model_args)
        info
    })

    # A wrong name would otherwise show only after every model was fitted
    if (!is.null(date_var)) {
        workflows <- purrr::map(as.character(object$wflow_id), function(id) workflowsets::extract_workflow(object, id = id))
        check_named_dates(set_named_dates(workflows, date_var), data, "data")
    }

    # Parallel or Sequential
    if ((control$cores > 1) && control$allow_par) {
        models <- fc_fit_workflowset_parallel(object, data = data, control = control, ...)
    } else {
        models <- fc_fit_workflowset_sequential(object, data = data, control = control, ...)
    }

    names(models) <- NULL
    models        <- set_named_dates(models, date_var)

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
    fit_opts <- fit_options()
    # foreach exports objects from this frame only, so bind the helpers here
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

        mod <- with_task_warnings(with_task_seed(seed, rng_kind = rng_kind, options = fit_opts, safe_fit(mod, data)))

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

#' Create model specs from a parameter grid
#'
#' Makes one `parsnip` model specification for each row of a `dials` grid.
#'
#' @param grid A tibble with one column per parameter and one row per combination.
#' @param f_model_spec A `parsnip` model specification function. It can be
#'  a function name (quoted or unquoted), a namespaced function such as
#'  `parsnip::boost_tree`, or a function object, including one you define yourself.
#' @param engine_name The name of the engine, passed to `parsnip::set_engine()`.
#' @param ... Arguments for `f_model_spec` that are the same for every model.
#' @param engine_params A `list` of arguments for the engine, passed to
#'  `parsnip::set_engine()`. They are the same for every model.
#'
#' @return
#' The `grid` with a new list column `.models` that holds the model specifications.
#' Use this column as the `models` of a workflow set.
#'
#' @seealso
#' - [dials::grid_regular()] makes parameter grids.
#' - [workflowsets::workflow_set()] creates a workflow set from the `.models` column.
#' - [fc_fit_workflowset()] fits the workflow set.
#'
#' @examples
#'
#' library(dials)
#' library(parsnip)
#'
#' # Parameters to vary
#' grid_tbl <- grid_regular(
#'     learn_rate(),
#'     levels = 3
#' )
#'
#' # Create the model specs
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
