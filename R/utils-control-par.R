
# PARALLEL START/STOP ----

.fc_parallel <- new.env(parent = emptyenv())
.fc_parallel$cluster <- NULL
.fc_parallel$created <- FALSE

#' Start and stop parallel processing
#'
#' `parallel_start()` starts workers that fcflow uses when you set
#' `allow_par = TRUE` in a [control function][control_fc]. They stay open until you
#' call `parallel_stop()`, which also returns to sequential processing.
#'
#' @param ... The number of workers, or other arguments for the function that starts the
#'  backend. See Details.
#' @param .method The backend to start:
#'
#'  - `"parallel"` (default) uses the `parallel` and `doParallel` packages.
#'  - `"spark"` uses the `sparklyr` package.
#'  - `"future"` uses the `future` package, and `doFuture` when it is installed.
#' @param .export_vars Names of variables to copy to the workers, such as those that the
#'  `transform` function of a [recursive()] model takes from your workspace. Used by
#'  `"parallel"` only. `"future"` finds the variables that its own calls name, but not
#'  those used inside a fitted model.
#' @param .packages Names of packages to load on the workers. Used by
#'  `"parallel"` only. `"future"` loads the packages it needs.
#'
#' @return `TRUE`, invisibly.
#'
#' @details
#' ## parallel (`.method = "parallel"`)
#' Passes `...` to `parallel::makeCluster()` and then:
#' 1. Sets your `.libPaths()` on the workers.
#' 2. If `future` is installed, sets a `future::cluster` plan on the same workers. `tune`
#'    2.0 and later uses `future` instead of `foreach`, so it runs on this cluster too.
#' 3. Exports `.export_vars` and loads `.packages`. It also attaches the variables
#'    to each worker's search path, where they stay available when a future clears the
#'    worker's global environment.
#' 4. Registers the cluster with `doParallel::registerDoParallel()`.
#'
#' If a step fails, `parallel_start()` stops the cluster, returns foreach to sequential
#' processing, restores the previous future plan and gives an error.
#'
#' ## future (`.method = "future"`)
#' Sets a `future::multisession` plan and registers it for foreach with
#' `doFuture::registerDoFuture()`. It works on all operating systems. Pass the number of
#' workers as the first argument. The default is the number of physical cores, or 2 if
#' that is unknown. If you ask for more workers than `parallelly::availableCores()`, you
#' get that number and a warning.
#'
#' Without `doFuture`, you get the plan and a warning. `tune` 2.0 and later uses the
#' plan, but fcflow's own loops do not: calls with `allow_par = TRUE` and `cores > 1`
#' start a `doParallel` cluster for the call, and other calls run sequentially.
#'
#' ## spark (`.method = "spark"`)
#' Connect with `sparklyr::spark_connect()` first and pass the connection in `...`, which goes
#' to `sparklyr::registerDoSpark()`. `.export_vars` and `.packages` are ignored with
#' a warning: install the packages on the Spark workers instead.
#'
#' @examples
#'
#' # Start 2 workers
#' parallel_start(2)
#'
#' # Return to sequential processing
#' parallel_stop()
#'
#'
#'
#' @name parallel_start


#' @export
#' @rdname parallel_start
parallel_start <- function(..., .method = c("parallel", "spark", "future"),
                           .export_vars = NULL, .packages = NULL) {

    # Exported variables are looked up where the user called from
    export_env <- parent.frame()

    meth <- tolower(.method[1])

    if (!meth %in% c("parallel","spark","future")) {
        rlang::abort("`.method` must be one of 'future', 'parallel', or 'spark'.")
    }

    if (meth == "future") {
        if (!has_future()) {
            rlang::abort("The 'future' package is required for `.method = 'future'`.")
        }
        # choose workers: first unnamed arg if numeric; else physical cores; else 2
        dots <- list(...)
        workers <- tryCatch(
            {
                if (length(dots) >= 1 && is.numeric(dots[[1]]) && length(dots[[1]]) == 1) {
                    as.integer(dots[[1]])
                } else if (requireNamespace("parallelly", quietly = TRUE)) {
                    parallelly::availableCores(logical = FALSE)
                } else {
                    2L
                }
            },
            error = function(e) 2L
        )
        workers <- limit_cores(workers, where = "parallel_start()")
        # set plan
        future::plan(future::multisession, workers = workers)
        if (has_dofuture()) {
            doFuture::registerDoFuture()
        } else {
            # Other packages, such as tune >= 2.0, use the plan without doFuture
            rlang::warn(paste(
                "`parallel_start()` set the future plan, but 'doFuture' is not installed,",
                "so the package's own foreach loops will not use it. Calls with `allow_par = TRUE`",
                "and `cores > 1` instead start a PSOCK cluster with 'doParallel' and stop it when",
                "the call ends, and other calls run sequentially.",
                "Install 'doFuture' to run these loops on the plan's workers."
            ))
        }
        # 'future' auto-exports globals and attaches needed packages from the calling env.
        # We keep .export_vars / .packages for API compatibility but they are not required here.
        return(invisible(TRUE))
    }

    if (meth == "parallel") {
        if (!requireNamespace("parallel", quietly = TRUE) ||
            !requireNamespace("doParallel", quietly = TRUE)) {
            rlang::abort("The 'parallel' and 'doParallel' packages are required for `.method = 'parallel'`.")
        }
        # If we previously created a cluster, stop it before creating a new one.
        # parallel_stop() also resets the future plan and the foreach backend,
        # so nothing points to the stopped cluster if a later step fails.
        if (isTRUE(.fc_parallel$created)) parallel_stop()

        # Step 1: Create the cluster and track it at once, so parallel_stop()
        #   can close it even when a later step fails
        cl <- parallel::makeCluster(...)
        .fc_parallel$cluster <- cl
        .fc_parallel$created <- TRUE
        old_plan <- NULL

        tryCatch({
            # Step 2: Set the library paths for each worker before loading packages
            parallel::clusterCall(cl, worker_set_libpaths(), .libPaths())
            # Step 3: Set the future plan for tune >= 2.0 before exporting. A
            #   non-persistent cluster future, including the one that starts
            #   the plan, clears the global environment of its worker. Older
            #   versions of future honor persistent = TRUE on the plan; current
            #   versions ignore it and clear the global environment after every
            #   cluster future, so step 4 also attaches the exported variables.
            if (requireNamespace("future", quietly = TRUE)) {
                old_plan <- future::plan(future::cluster, workers = cl, persistent = TRUE)
            }
            # Step 4: Export variables (if provided)
            if (!is.null(.export_vars)) {
                parallel::clusterExport(cl, varlist = .export_vars, envir = export_env)
                # Futures erase the workers' global environment but not the
                #   environments attached to their search path. Only the
                #   names are sent, so each worker attaches the values that
                #   clusterExport() put in its global environment.
                parallel::clusterCall(cl, worker_attach_exports(), .export_vars)
            }
            # Step 5: Load .packages (if provided)
            if (!is.null(.packages)) {
                parallel::clusterCall(cl, function(pkgs) {
                    lapply(pkgs, function(pkg) {
                        if (!requireNamespace(pkg, quietly = TRUE)) {
                            stop(paste("Package", pkg, "is not installed."))
                        }
                        library(pkg, character.only = TRUE)
                    })
                }, .packages)
            }
            # Step 6: Register the cluster with foreach
            doParallel::registerDoParallel(cl)
        }, error = function(e) {
            # Do not leave a future plan that points to the stopped cluster
            if (!is.null(old_plan)) try(future::plan(old_plan), silent = TRUE)
            stop_tracked_cluster()
            foreach::registerDoSEQ()
            rlang::abort("`parallel_start()` could not set up the cluster. The cluster was stopped.", parent = e)
        })

        return(invisible(TRUE))
    }

    if (meth == "spark") {
        if (!requireNamespace("sparklyr", quietly = TRUE)) {
            rlang::abort("The 'sparklyr' package is required for `.method = 'spark'`.")
        }
        if (!is.null(.export_vars) || !is.null(.packages)) {
            rlang::warn(paste(
                "`.export_vars` and `.packages` are ignored for `.method = 'spark'`.",
                "Install the packages your models need on the Spark workers."
            ))
        }
        sparklyr::registerDoSpark(...)
        return(invisible(TRUE))
    }
}


#' @export
#' @rdname parallel_start
parallel_stop <- function() {
    if (requireNamespace("future", quietly = TRUE)) {
        # best-effort reset; ignore errors if no plan was set
        try(future::plan(future::sequential), silent = TRUE)
    }
    # Stop any PSOCK cluster created by parallel_start(.method = "parallel")
    stop_tracked_cluster()
    if (requireNamespace("foreach", quietly = TRUE)) {
        foreach::registerDoSEQ()
    }
    invisible(TRUE)
}

# A function to send to workers. Its environment is the global environment,
# so serializing it does not also send the caller's frame.
worker_set_libpaths <- function() {
    f <- function(x) .libPaths(x)
    environment(f) <- globalenv()
    f
}

# Attaches the exported variables on a worker's search path, where cluster
# futures do not erase them. Takes the names of variables in the worker's
# global environment, so the attached values share memory with them.
worker_attach_exports <- function() {
    f <- function(vars) {
        base::attach(
            mget(vars, envir = globalenv()),
            name = "fcflow_export_vars", warn.conflicts = FALSE
        )
        invisible(NULL)
    }
    environment(f) <- globalenv()
    f
}

stop_tracked_cluster <- function() {
    if (isTRUE(.fc_parallel$created) && !is.null(.fc_parallel$cluster)) {
        try(parallel::stopCluster(.fc_parallel$cluster), silent = TRUE)
    }
    .fc_parallel$cluster <- NULL
    .fc_parallel$created <- FALSE
    invisible(NULL)
}


# USED TO SET UP THE PARALLEL BACKENDS IF NOT SET UP ALREADY
# Returns a list with `teardown`, a function that stops the workers started
# here and restores the foreach backend and future plan that were active
# before. Callers register it with `on.exit(par_setup_info$teardown(), add = TRUE)`
# right after setup. It runs at most once, so finish_parallel_processing()
# can also call it.
setup_parallel_processing <- function(control, is_par_setup, t1) {

    clusters_made <- FALSE
    internal      <- FALSE
    cl            <- NULL
    teardown      <- function() invisible(NULL)

    # already set up externally?
    if ((control$cores > 1) && control$allow_par && (!is_par_setup)) {

        internal   <- TRUE
        old_dopar  <- get_foreach_backend()

        if (use_future_backend() && future::nbrOfWorkers() > 1) {

            # A future plan with several workers is set but foreach cannot see
            # it. Bridge foreach to it and keep the plan and its workers:
            # replacing the plan would shut them down and restoring it would
            # start new ones on every call.
            internal <- FALSE

            if (control$verbose) {
                message(stringr::str_glue(" Using the existing future plan with {future::nbrOfWorkers()} workers..."))
            }

            teardown <- function() {
                restore_step(set_foreach_backend(old_dopar), "foreach backend")
            }

            setup_step(doFuture::registerDoFuture(), teardown)

        } else if (use_future_backend()) {

            if (control$verbose) {
                message(stringr::str_glue(" Starting future multisession backend with {control$cores} workers..."))
                message_per_call_backend()
            }

            old_plan <- future::plan(future::multisession, workers = control$cores)

            teardown <- function() {
                restore_step(set_foreach_backend(old_dopar), "foreach backend")
                # Restoring the previous plan shuts down the multisession workers
                restore_step(future::plan(old_plan), "future plan")
            }

            setup_step(doFuture::registerDoFuture(), teardown)

            if (control$verbose) {
                t <- Sys.time()
                message(stringr::str_glue(" Parallel Backend Setup (future) | {round(t - t1, 3)} seconds"))
            }

        } else {
            # Without doFuture a future plan is invisible to foreach, so use doParallel
            if (control$verbose) {
                message(stringr::str_glue(" Starting parallel backend (doParallel) with {control$cores} clusters (cores)..."))
                message_per_call_backend()
            }
            cl <- parallel::makeCluster(control$cores)
            clusters_made <- TRUE

            teardown <- function() {
                restore_step(set_foreach_backend(old_dopar), "foreach backend")
                restore_step(parallel::stopCluster(cl), "cluster")
            }

            setup_step({
                parallel::clusterCall(cl, worker_set_libpaths(), .libPaths())
                doParallel::registerDoParallel(cl)
            }, teardown)

            if (control$verbose) {
                t <- Sys.time()
                message(stringr::str_glue(" Parallel Backend Setup | {round(t - t1, 3)} seconds"))
            }
        }

    } else if (!is_par_setup) {
        # sequential
        if (control$verbose) message("Running sequential backend. If parallel was intended, set `allow_par = TRUE` and `cores > 1`.")
    } else {
        if (control$verbose) message(stringr::str_glue("Using existing parallel backend with {foreach::getDoParWorkers()} workers..."))
    }

    list(
        clusters_made = clusters_made,
        cl            = cl,
        internal      = internal,
        teardown      = run_once(teardown)
    )
}


# Verbose note for a backend that setup_parallel_processing() starts for one call
message_per_call_backend <- function() {
    message(paste(
        " These workers are stopped when the call ends, so each call that starts its own",
        "backend pays the worker start-up cost. For repeated calls, start the workers once",
        "with `parallel_start()` and close them with `parallel_stop()`."
    ))
}


# USED TO SHUT DOWN THE PARALLEL BACKENDS IF WE SET UP
finish_parallel_processing <- function(control, clusters_made, cl, t1,
                                       teardown = NULL, internal = clusters_made) {

    t <- Sys.time()

    if (is.function(teardown)) {
        teardown()
    } else if (clusters_made) {
        # Callers that do not pass the teardown from setup_parallel_processing()
        parallel::stopCluster(cl)
        foreach::registerDoSEQ()
    }

    if (isTRUE(control$shared_workers)) {
        # The calling function started the workers and reports on them
        return(invisible(NULL))
    }

    if (internal) {
        # We set up parallel processing internally and closed it above.
        if (control$verbose) {
            message(stringr::str_glue(" Finishing parallel backend. Closing workers. | {round(t-t1, 3)} seconds"))
        }
    } else if ((control$cores > 1) && control$allow_par) {
        if (control$verbose) {
            message(stringr::str_glue(" Finishing parallel backend. Clusters are remaining open. | {round(t-t1, 3)} seconds"))
            message(" Close clusters by running: `parallel_stop()`.")
        }
    } else {
        if (control$verbose) {
            message(stringr::str_glue(" Finishing sequential backend. | {round(t-t1, 3)} seconds"))
        }
    }

}

# USED TO SELECT EITHER SEQ OR PAR FOREACH OPERATOR
get_operator <- function(allow_par = TRUE) {
    if (use_dopar(allow_par)) {
        foreach::`%dopar%`
    } else {
        foreach::`%do%`
    }
}

# Packages for foreach's `.packages`. Only workers need them: with `%do%`,
# foreach would attach them to the user's session.
get_foreach_packages <- function(control) {
    if (use_dopar(control$allow_par)) control$packages else NULL
}

use_dopar <- function(allow_par = TRUE) {
    isTRUE(allow_par) && foreach::getDoParWorkers() > 1
}

use_future_backend <- function() {
    has_future() && has_dofuture()
}

has_future <- function() {
    requireNamespace("future", quietly = TRUE)
}

has_dofuture <- function() {
    requireNamespace("doFuture", quietly = TRUE)
}

# The registered foreach %dopar% backend, or NULL if none is registered
get_foreach_backend <- function() {
    globals <- foreach_globals()
    if (!exists("fun", envir = globals, inherits = FALSE)) return(NULL)
    list(
        fun  = get("fun", envir = globals, inherits = FALSE),
        data = if (exists("data", envir = globals, inherits = FALSE)) get("data", envir = globals, inherits = FALSE),
        info = if (exists("info", envir = globals, inherits = FALSE)) get("info", envir = globals, inherits = FALSE)
    )
}

set_foreach_backend <- function(backend) {
    if (is.null(backend)) {
        globals <- foreach_globals()
        vars    <- intersect(c("fun", "data", "info"), ls(globals, all.names = TRUE))
        rm(list = vars, envir = globals)
    } else if (is.null(backend$info)) {
        foreach::setDoPar(fun = backend$fun, data = backend$data)
    } else {
        foreach::setDoPar(fun = backend$fun, data = backend$data, info = backend$info)
    }
    invisible(NULL)
}

foreach_globals <- function() {
    get(".foreachGlobals", envir = asNamespace("foreach"), inherits = FALSE)
}

run_once <- function(f) {
    done <- FALSE
    function() {
        if (done) return(invisible(NULL))
        done <<- TRUE
        f()
        invisible(NULL)
    }
}

# Run a setup step; if it fails, undo what was set up so far and rethrow
setup_step <- function(expr, teardown) {
    tryCatch(expr, error = function(e) {
        teardown()
        rlang::abort("Could not set up the parallel backend.", parent = e)
    })
}

restore_step <- function(expr, what) {
    tryCatch(expr, error = function(e) {
        rlang::warn(paste0("Could not restore the previous ", what, ": ", conditionMessage(e)))
    })
}

# Reduce a requested number of cores to the number available
limit_cores <- function(cores, where = NULL) {
    available <- as.integer(parallelly::availableCores())
    if (!is.na(available) && cores > available) {
        rlang::warn(stringr::str_glue(
            "{if (!is.null(where)) paste0(where, ': ') else ''}",
            "{cores} cores were requested but only {available} are available. Using {available} cores."
        ))
        cores <- available
    }
    cores
}


# TASK SEEDS ----

# Each task (a model, or an id in the nested functions) runs with its own
# seed. The seeds are drawn from the session's RNG before the loop, so a run
# after set.seed() gives the same results sequentially and in parallel, with
# any number of workers.
draw_task_seeds <- function(n) {
    if (n < 1) return(integer(0))
    sample.int(.Machine$integer.max, size = n)
}

# Options of the main session that change a fit. A worker is a new R session
# with the defaults, so each parallel task gets them:
# - tk_time_scale_template: the period of `seasonal_period = "auto"`
# - contrasts, na.action: the model matrix of a formula and of step_dummy()
# - lubridate.week.start: the numbers of wday()
fit_options <- function() {
    names <- c("tk_time_scale_template", "contrasts", "na.action", "lubridate.week.start")
    opts  <- sapply(names, getOption, simplify = FALSE)

    # `contrasts` and `na.action` can name a function that only this session
    # has: one of the user, or of a package that is attached here
    fun_names <- as.character(unlist(purrr::keep(opts[c("contrasts", "na.action")], is.character)))
    attr(opts, "functions") <- purrr::compact(mget(
        setdiff(fun_names, getNamespaceExports("stats")),
        envir = globalenv(), mode = "function", inherits = TRUE, ifnotfound = list(NULL)
    ))
    opts
}

# Evaluate `expr` after set.seed(seed) with the main session's RNG kinds, then
# put back the RNG state that was there before, so the caller's stream (and
# future's check for RNG use on workers) sees no change. `options` are set
# while `expr` runs: see fit_options().
with_task_seed <- function(seed, expr, rng_kind = RNGkind(), options = list()) {
    genv     <- globalenv()
    if (length(options) > 0) {
        rlang::local_options(!!!options)
        missing_funs <- purrr::discard_at(
            attr(options, "functions"),
            function(name) purrr::map_lgl(name, exists, envir = genv, mode = "function")
        )
        rlang::local_bindings(!!!missing_funs, .env = genv)
    }
    had_seed <- exists(".Random.seed", envir = genv, inherits = FALSE)
    if (had_seed) old_seed <- get(".Random.seed", envir = genv, inherits = FALSE)

    on.exit({
        if (had_seed) {
            assign(".Random.seed", old_seed, envir = genv)
        } else if (exists(".Random.seed", envir = genv, inherits = FALSE)) {
            rm(".Random.seed", envir = genv)
        }
    }, add = TRUE)

    suppressWarnings(do.call(set.seed, task_seed_args(seed, rng_kind)))

    expr
}

# Runs `expr` (a task that returns a list, as purrr::safely() does) and adds
# the warnings it gave as `warnings`. Workers of a doParallel cluster drop
# warnings, so tasks return them and signal_task_warnings() gives them in the
# main session.
with_task_warnings <- function(expr) {
    caught <- list()
    ret <- withCallingHandlers(expr, warning = function(w) {
        caught[[length(caught) + 1]] <<- list(
            message = conditionMessage(w),
            class   = setdiff(class(w), c("simpleWarning", "rlang_warning", "warning", "condition"))
        )
        invokeRestart("muffleWarning")
    })
    ret$warnings <- unique(caught)
    ret
}

signal_task_warnings <- function(warnings, label) {
    for (w in warnings) {
        rlang::warn(paste0("Model ", label, ": ", w$message), class = w$class, call = NULL)
    }
    invisible(NULL)
}

# Arguments of set.seed() for a seed and the kinds from RNGkind(). R 4.7.0 adds
# a fourth kind, for rbinom(). A worker with an older R has no such argument.
task_seed_args <- function(seed, rng_kind, accepted = names(formals(set.seed))) {
    kinds <- as.list(rng_kind)
    names(kinds) <- c("kind", "normal.kind", "sample.kind", "binom.kind")[seq_along(kinds)]
    c(list(seed = seed), kinds[names(kinds) %in% accepted])
}

# Turn off doFuture's check for undeclared random numbers until the calling
# function exits. Each task runs in with_task_seed(), but finalizers that run
# during gc(), such as xgboost's, can still write .Random.seed on a worker
# between tasks. doFuture would then warn that the results might be invalid.
# Declaring `.options.future = list(seed = TRUE)` instead would make future
# draw seeds from the session's stream, which the sequential path does not do.
local_task_seed_loop <- function(frame = parent.frame()) {
    rlang::local_options(doFuture.rng.onMisuse = "ignore", .frame = frame)
}


# CONTROL REFIT ----


#' Control printing and parallel processing
#'
#' @description Each function creates the `control` argument of one fcflow function:
#'
#' - `control_refit()`: for [fc_refit()]
#' - `control_fit_workflowset()`: for [fc_fit_workflowset()]
#' - `control_nested_fit()`: for [fc_nested_fit()]
#' - `control_nested_refit()`: for [fc_nested_refit()]
#' - `control_nested_forecast()`: for [fc_nested_forecast()]
#'
#' @param allow_par Set to `TRUE` to allow parallel processing. Default: `FALSE`.
#' @param cores The number of cores to use with `allow_par = TRUE`. Default: `1`. Use
#'  `-1` for all physical cores. A number above `parallelly::availableCores()` is
#'  reduced to that number with a warning. If a parallel backend is registered when
#'  you call the control function, its number of workers replaces `cores`, with a
#'  warning if you asked for another number above 1.
#' @param packages Names of additional packages to load on the parallel workers. You
#'  must have them installed; your own session does not attach them. The workers
#'  load these packages without being asked:
#'
#'  - The packages attached in your session.
#'
#'  - `fcflow`, `parsnip`, `workflows`, `dplyr`, `lubridate`, `timetk`, `rsample`, `recipes` and `yardstick`.
#'
#' @param verbose Set to `TRUE` to print progress and timing. Default: `FALSE`.
#'
#' @return
#' A list with the control settings.
#'
#' @details
#'
#' __Parallel backend__
#'
#' With `allow_par = TRUE`, fcflow looks for workers in this order:
#'
#' 1. The registered foreach backend, for example from [parallel_start()], if it has
#'    more than one worker.
#' 2. With `cores > 1`, a `future` plan with more than one worker that you set yourself, for
#'    example with `future::plan(future::multisession)`. This needs `doFuture`.
#'    fcflow uses the plan's number of workers instead of `cores`.
#' 3. With `cores > 1`, workers it starts for the call: a `future::multisession` plan when
#'    `future` and `doFuture` are installed, otherwise a `doParallel` cluster.
#'
#' fcflow stops the workers it started when the call ends, also on error, and restores the
#' previous foreach backend and future plan. Workers you started yourself stay open.
#'
#' Starting workers can take several seconds, so short calls, such as nested forecasts,
#' can run slower in parallel. If you make many calls, start the workers once with
#' [parallel_start()] and close them with [parallel_stop()].
#'
#' __Reproducibility__
#'
#' Call `set.seed()` first to get the same results from sequential and parallel runs. Each
#' model (or each id in the nested functions) runs with its own seed, drawn from
#' your session's random number generator before the loop starts. Because of these seeds, the
#' loops turn off the random number check of `doFuture` (option `doFuture.rng.onMisuse`)
#' while they run.
#'
#' The workers also use these options of your session, which can change a fit: `contrasts`,
#' `na.action`, `lubridate.week.start` and `tk_time_scale_template` (see
#' [timetk::set_tk_time_scale_template()]). Set other options and environment variables, such
#' as the time zone `TZ`, before you start the workers.
#'
#' @seealso
#' - Parallel processing: [parallel_start()], [parallel_stop()]
#' - Functions that take a `control` argument: [fc_refit()], [fc_fit_workflowset()],
#'   [fc_nested_fit()], [fc_nested_refit()], [fc_nested_forecast()]
#'
#' @examples
#'
#' # The default: no parallel processing
#' control_refit()
#'
#' # Allow parallel processing on all physical cores
#' control_refit(allow_par = TRUE, cores = -1)
#'
#' # Print progress and timing
#' control_refit(verbose = TRUE)
#'
#' # Load another package on the workers. temporal_hierarchy() needs thief.
#' if (requireNamespace("thief", quietly = TRUE)) {
#'     control_refit(allow_par = TRUE, packages = "thief")
#' }
#'
#' @name control_fc



#' @export
#' @rdname control_fc
control_refit <- function(verbose = FALSE,
                          allow_par = FALSE,
                          cores = 1,
                          packages = NULL) {

    ret <- control_fc_objects(
        verbose   = verbose,
        allow_par = allow_par,
        cores     = cores,
        packages  = packages,
        func      = "control_refit"
    )

    class(ret) <- c("control_refit")

    return(ret)
}

#' @export
print.control_refit <- function(x, ...) {
    pretty_print_list(x, header = "refit control object")
    invisible(x)
}

# CONTROL  WORKFLOWSET -----

#' @export
#' @rdname control_fc
control_fit_workflowset <- function(verbose = FALSE,
                                    allow_par = FALSE,
                                    cores = 1,
                                    packages = NULL) {

    ret <- control_fc_objects(
        verbose   = verbose,
        allow_par = allow_par,
        cores     = cores,
        packages  = packages,
        func      = "control_fit_workflowset"
    )

    class(ret) <- c("control_fit_workflowset")

    return(ret)

}

#' @export
print.control_fit_workflowset <- function(x, ...) {
    pretty_print_list(x, header = "workflowset control object")
    invisible(x)
}

# CONTROL NESTED FIT ----


#' @export
#' @rdname control_fc
control_nested_fit <- function(verbose = FALSE,
                               allow_par = FALSE,
                               cores = 1,
                               packages = NULL) {

    ret <- control_fc_objects(
        verbose   = verbose,
        allow_par = allow_par,
        cores     = cores,
        packages  = packages,
        func      = "control_nested_fit"
    )

    class(ret) <- c("control_nested_fit")

    return(ret)
}



#' @export
print.control_nested_fit <- function(x, ...) {
    pretty_print_list(x, header = "nested fit control object")
    invisible(x)
}

# CONTROL NESTED REFIT ----


#' @export
#' @rdname control_fc
control_nested_refit <- function(verbose = FALSE,
                                 allow_par = FALSE,
                                 cores = 1,
                                 packages = NULL) {

    ret <- control_fc_objects(
        verbose   = verbose,
        allow_par = allow_par,
        cores     = cores,
        packages  = packages,
        func      = "control_nested_refit"
    )

    class(ret) <- c("control_nested_refit")

    return(ret)
}



#' @export
print.control_nested_refit <- function(x, ...) {
    pretty_print_list(x, header = "nested refit control object")
    invisible(x)
}

# CONTROL NESTED FORECAST ----


#' @export
#' @rdname control_fc
control_nested_forecast <- function(verbose = FALSE,
                                 allow_par = FALSE,
                                 cores = 1,
                                 packages = NULL) {

    ret <- control_fc_objects(
        verbose   = verbose,
        allow_par = allow_par,
        cores     = cores,
        packages  = packages,
        func      = "control_nested_forecast"
    )

    class(ret) <- c("control_nested_forecast")

    return(ret)
}



#' @export
print.control_nested_forecast <- function(x, ...) {
    pretty_print_list(x, header = "nested forecast control object")
    invisible(x)
}

# CONTROL (generic) ----


control_fc_objects <- function(
    verbose = FALSE,
    allow_par = FALSE,
    cores = 1,
    packages = NULL,
    func = NULL
) {

    where <- if (is.null(func)) NULL else paste0(func, "()")

    val_class_and_single(verbose, "logical", where)
    val_class_and_single(allow_par, "logical", where)
    val_class_and_single(cores, "numeric", where)

    if (allow_par) {
        required_pkgs <- c(utils::packageName(), "parsnip", "workflows", "dplyr",
                           "lubridate", "timetk",
                           "rsample", "recipes", "yardstick")

        namespace_pkgs <- search() %>%
            stringr::str_subset(pattern = "^package:") %>%
            stringr::str_remove("package:")

        # Workers start with these attached
        default_pkgs <- c("base", "stats", "graphics", "grDevices", "utils", "datasets", "methods")

        packages <- c(required_pkgs, namespace_pkgs, packages) %>%
            unique() %>%
            setdiff(default_pkgs)

        # Only check that the packages can be loaded. The workers attach them
        # through foreach's `.packages`; the user's search path is left alone.
        load_namespace(packages, full_load = character(0))

    }

    if (!allow_par) {
        cores <- 1
    } else {
        cores_available <- parallelly::availableCores(logical = FALSE) # Detect Physical Cores

        foreach_workers <- foreach::getDoParWorkers() # Detect how many workers currently set up

        if (foreach_workers > 1) {
            # WORKERS ALREADY SET UP
            cores_requested <- cores
            cores <- foreach_workers
            if ((cores_requested > 1) && (cores != cores_requested)) {
                rlang::warn(stringr::str_glue("Detected parallel backend with {cores} cores but user requested {cores_requested} cores. Using {cores} cores."))
            }
        } else {
            if (!is.na(cores_available)) {
                # NUMBER OF CORES DETERMINED
                if (cores < 1) cores <- cores_available
            } else {
                # UNKNOWN NUMBER OF CORES
                if (cores < 1) {
                    rlang::warn(
                        stringr::str_glue("{if (!is.null(func)) paste0(func, ': ') }`allow_par` is TRUE but unknown number of `cores`. Setting `cores = 1`.")
                    )
                    cores <- 1
                }

            }

            # parallelly refuses to start far more workers than cores
            if (check_class_integer(cores)) cores <- limit_cores(cores, where = where)
        }

    }

    class_cores <- check_class_integer(cores)
    if (!class_cores) {
        rlang::abort(
            stringr::str_glue("{if (!is.null(func)) paste0(func, ': ') }Argument 'cores' should be a single integer value")
        )
    }

    list(
        allow_par = allow_par,
        cores     = cores,
        verbose   = verbose,
        packages  = packages
    )

}






# UTILITIES ----


val_class_and_single <- function (x, cls = "numeric", where = NULL) {
    cl <- match.call()
    fine <- check_class_and_single(x, cls)
    cls <- paste(cls, collapse = " or ")
    if (!fine) {
        msg <- glue::glue("Argument '{deparse(cl$x)}' should be a single {cls} value")
        if (!is.null(where)) {
            msg <- glue::glue(msg, " in `{where}`")
        }
        rlang::abort(msg)
    }
    invisible(NULL)
}


check_class_and_single <- function (x, cls = "numeric") {
    if (length(x) != 1 || !is.atomic(x) || is.na(x)) return(FALSE)
    # parallel::detectCores() and parallelly::availableCores() return integers
    if ("numeric" %in% cls && is.numeric(x)) return(TRUE)
    inherits(x, cls)
}


check_class_integer <- function(x){
    is.finite(x) && x %% 1 == 0
}


#' Load the packages that parallel workers need
#'
#' An internal helper of the control functions.
#'
#' @param x A character vector of package names. The function stops when it cannot
#'  load one of them.
#' @param full_load A character vector of the packages in `x` to attach to the session.
#'  The function ignores errors for these.
#'
#' @return `TRUE`, invisibly.
#'
#' @keywords internal
#' @export
load_namespace <- function(x, full_load) {
    if (length(x) == 0) {
        return(invisible(TRUE))
    }

    x_full <- x[x %in% full_load]
    x <- x[!(x %in% full_load)]

    loaded <- purrr::map_lgl(x, isNamespaceLoaded)
    x <- x[!loaded]

    if (length(x) > 0) {
        did_load <- purrr::map_lgl(x, requireNamespace, quietly = TRUE)
        if (any(!did_load)) {
            bad <- x[!did_load]
            msg <- paste0("'", bad, "'", collapse = ", ")
            stop(paste("These packages could not be loaded:", msg), call. = FALSE)
        }
    }

    if (length(x_full) > 0) {
        purrr::map(x_full,
                   ~ try(suppressPackageStartupMessages(attachNamespace(.x)), silent = TRUE))
    }

    invisible(TRUE)
}


pretty_print_list <- function(x, header=NULL, justify="left", sep=":") {

    if (!is.list(x) || is.null(names(x)))
        stop("x must be a list containing named objects")
    if (!is.null(header) && (!is.character(header) || length(header) > 1))
        stop("header must be a single character string")
    if (!is.character(justify) || length(justify) > 1)
        stop("justify must be a single character string")
    if (!is.character(sep) || length(sep) > 1)
        stop("sep must be a single character string")

    justify <- match.arg(justify, c("none","left","right","decimal"))

    if (!is.null(header))
        cat(header,"\n", rep("-",nchar(header)),"\n",sep="")

    # prune list of NULL values.
    # if x <- list("some really large name"=NULL, cat="dog")
    # the spearator will be spaced way too far to the right
    # due to the influence of the first entry name. thus,
    # we eliminate any such NULL entries altogether to
    # avoid this problem
    x <- x[!unlist(lapply(x, is.null))]

    if (!length(x))
        return(invisible(NULL))

    categories <- format(names(x), justify=justify)

    # Cat Print
    for (i in seq(along=categories)){
        if (!is.null(x[[i]]))
            cat(categories[i], sep, x[[i]], "\n", sep=" ")
    }

    invisible(NULL)
}
