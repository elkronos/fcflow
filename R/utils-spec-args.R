# ARGUMENT VALUES OF MODEL SPECIFICATIONS ----
#
# parsnip stores the arguments of a specification as quosures and evaluates
# them in each fit. After `for (p in 1:3) arima_reg(non_seasonal_ar = p)`, all
# three fitted models hold the expression `p`, so a refit would give them all
# the last value of `p`. fcflow pins an argument: the quosure is replaced by one
# that holds the value the model was trained with.
#
# - fcflow's own specifications are pinned by their translate() methods, which
#   parsnip calls in each fit.
# - Every specification that fcflow itself fits is pinned before the fit, and
#   before it goes to a parallel worker, which does not have the user's variables.
# - For other parsnip models, fit by the user, the refit takes the values that
#   the engine recorded in the fitted model (recorded_engine_args()).

# A quosure that prints as `expr` and evaluates to `value`. The expression stays,
# in an environment of its own where the variable, or the function that the
# expression calls, gives the value. So `p` finds `p <- value`, and `x$p` finds
# `$` <- function(...) value.
#
# A vector or matrix can describe the training rows, so its environment also
# keeps `arg`, the quosure it was made from: see follow_rows().
pinned_quo <- function(arg, value) {
    expr <- name <- rlang::quo_get_expr(arg)
    held <- value
    while (is.call(name)) {
        name <- name[[1]]
        held <- rlang::new_function(rlang::pairlist2(... = ), call("quote", held), baseenv())
    }
    if (!is.symbol(name)) {
        # The expression calls a function that was inserted with `!!`
        expr <- name <- quote(value)
        held <- value
    }
    env <- pinned_env(rlang::set_names(list(held), as.character(name)), baseenv())
    if (is.atomic(value) && NROW(value) > 1) attr(env, "fc_pinned") <- arg
    rlang::new_quosure(expr, env)
}

# The attribute marks the environment as pinned
pinned_env <- function(values, parent) {
    env <- list2env(values, parent = parent)
    attr(env, "fc_pinned") <- TRUE
    env
}

# The quosure that a pinned vector was made from, or NULL
pinned_from <- function(arg) {
    from <- if (rlang::is_quosure(arg)) attr(rlang::quo_get_env(arg), "fc_pinned", exact = TRUE)
    if (rlang::is_quosure(from)) from
}

# TRUE when evaluating the argument again can give another value: a quosure
# that is not a constant, not pinned and not a tune() placeholder. A formula or
# a function that is written in the argument is the same each time.
is_unpinned_arg <- function(arg) {
    if (!rlang::is_quosure(arg) || rlang::quo_is_missing(arg)) return(FALSE)
    expr <- rlang::quo_get_expr(arg)
    (is.symbol(expr) || is.call(expr)) && !rlang::is_call(expr, c("tune", "~", "function")) &&
        is.null(attr(rlang::quo_get_env(arg), "fc_pinned", exact = TRUE))
}

# TRUE when the argument uses a data descriptor of parsnip, such as .cols(),
# itself or in a function that it calls. parsnip follows functions in the same
# way when it decides whether to describe the data (parsnip:::has_any_descrs):
# into functions outside packages, and functions of attached packages but no deeper.
uses_descriptor <- function(arg) {
    todo <- list(list(expr = rlang::quo_get_expr(arg), env = rlang::quo_get_env(arg)))
    seen <- list()
    while (length(todo) > 0) {
        expr <- todo[[1]]$expr
        env  <- todo[[1]]$env
        todo <- todo[-1]
        if (calls_descriptor(expr)) return(TRUE)
        if (isNamespace(env)) next
        for (fn in called_functions(expr, env)) {
            if (any(vapply(seen, identical, logical(1), fn))) next
            seen <- c(seen, fn)
            todo <- c(todo, list(list(
                expr = as.call(c(quote(`{`), as.list(formals(fn)), body(fn))), env = environment(fn)
            )))
        }
    }
    FALSE
}

calls_descriptor <- function(expr) {
    if (!is.call(expr) && !is.pairlist(expr)) return(FALSE)
    descriptors <- c(".cols", ".preds", ".obs", ".lvls", ".facts", ".x", ".y", ".dat")
    rlang::is_call(expr, descriptors) ||
        any(vapply(as.list(expr), function(x) !missing(x) && calls_descriptor(x), logical(1)))
}

# The R functions whose names are in the expression, by name
called_functions <- function(expr, env) {
    names <- all.names(expr, unique = TRUE)
    fns   <- lapply(rlang::set_names(names), get0, envir = env, mode = "function")
    Filter(function(fn) typeof(fn) == "closure", fns)
}

pin_arg <- function(arg) {

    # An argument that fails to evaluate stays, and the fit reports its error
    tryCatch({
        if (uses_descriptor(arg)) {
            # Descriptors describe the data of each fit, so the expression stays
            # and only its variables and the user's functions are pinned
            expr <- rlang::quo_get_expr(arg)
            env  <- rlang::quo_get_env(arg)
            vars <- Filter(function(v) exists(v, envir = env), all.vars(expr))
            fns  <- Filter(function(fn) !isNamespace(environment(fn)), called_functions(expr, env))
            values <- utils::modifyList(mget(vars, envir = env, inherits = TRUE), fns, keep.null = TRUE)
            rlang::new_quosure(expr, pinned_env(values, env))
        } else {
            value <- rlang::eval_tidy(arg)
            if (rlang::is_missing(value) || rlang::is_call(value, "tune")) arg else pinned_quo(arg, value)
        }
    }, error = function(e) arg)
}

pin_spec_args <- function(spec) {
    for (part in c("args", "eng_args")) {
        for (i in which(vapply(spec[[part]], is_unpinned_arg, logical(1)))) {
            spec[[part]][[i]] <- pin_arg(spec[[part]][[i]])
        }
    }
    spec
}

# `spec` with the values that `trained`, a parsnip fit of it, was trained with
# on `n_rows` rows, for a refit on `new_rows` rows
restore_spec_args <- function(spec, trained, new_rows = NULL, n_rows = n_training_rows(trained)) {

    args <- c(spec$args, spec$eng_args)
    if (!any(vapply(args, function(arg) is_unpinned_arg(arg) || !is.null(pinned_from(arg)), logical(1)))) {
        return(spec)
    }

    recorded <- recorded_engine_args(trained, n_rows)
    # The engine's names of the main arguments, as in translate()
    key <- parsnip::get_from_env(paste0(class(trained$spec)[1], "_args"))
    key <- key[key$engine == trained$spec$engine, ]

    for (part in c("args", "eng_args")) {
        for (i in which(vapply(spec[[part]], rlang::is_quosure, logical(1)))) {
            arg         <- spec[[part]][[i]]
            name        <- names(spec[[part]])[i]
            engine_name <- if (part == "args") key$original[match(name, key$parsnip)] else name
            if (is_unpinned_arg(arg) && isTRUE(name %in% names(trained$spec[[part]]))) {
                arg <- restore_arg(arg, trained$spec[[part]][[name]], recorded, engine_name)
            }
            spec[[part]][[i]] <- follow_rows(arg, name, n_rows, new_rows)
        }
    }
    spec
}

# `used` is the argument in the trained specification, and `recorded` holds the
# values of the engine's call
restore_arg <- function(arg, used, recorded, engine_name) {
    if (rlang::is_quosure(used) && !identical(used, arg)) return(used)
    # The value describes the training data, and the refit has other data
    if (uses_descriptor(arg)) return(arg)
    # parsnip evaluated it, as it does for the penalty of glmnet
    if (!rlang::is_quosure(used)) return(pinned_quo(arg, used))
    if (engine_name %in% names(recorded)) pinned_quo(arg, recorded[[engine_name]]) else arg
}

# A vector with one value per training row, such as `case.weights` of ranger,
# does not fit other rows. When the refit has another number of rows and the
# variable too, it was updated with the data and the refit uses it.
follow_rows <- function(arg, name, n_rows, new_rows) {
    from <- pinned_from(arg)
    if (is.null(from) || is.null(n_rows)) return(arg)
    value <- rlang::eval_tidy(arg)
    if (NROW(value) != n_rows) return(arg)
    now <- tryCatch(rlang::eval_tidy(from), error = function(e) NULL)
    if (is.null(now) || !is.atomic(now) || identical(now, value)) return(arg)
    if (NROW(now) != n_rows && !isTRUE(new_rows == n_rows)) return(from)
    rlang::warn(c(
        paste0("`", name, "` has one value per training row, and its variable changed since the model was trained."),
        i = "The refit uses the values from the training. To use other values, fit the model again."
    ))
    arg
}

# The argument values that can be read from a fitted parsnip model, by their
# engine name. parsnip puts the values in the engine call, so engines that keep
# their call hold them. Not every value is there: see "Parameters" in ?fc_refit.
recorded_engine_args <- function(trained, n_rows = NULL) {

    fit      <- trained$fit
    fit_args <- trained$spec$method$fit$args
    fun      <- unname(trained$spec$method$fit$func["fun"]) %||% ""

    call <- if (isS4(fit)) {
        if (methods::.hasSlot(fit, "kcall")) fit@kcall
    } else {
        attr(fit, "call", exact = TRUE) %||% (if (is.list(fit)) fit[["call", exact = TRUE]])
    }

    # Only the call that parsnip made: a wrapper can call another function
    # with arguments of the same name and another meaning
    called <- if (is.call(call)) rlang::call_name(call) %||% "" else ""
    known  <- c(fun, switch(fun, xgb_train = "xgb.train", ksvm = ".local"))
    values <- list()
    if (called %in% known || startsWith(called, paste0(fun, "."))) {
        values <- as.list(call)[-1]
        if (identical(fun, "xgb_train")) {
            # parsnip::xgb_train() collects its arguments in `params`, which is not the
            # user's `params`, turns the number of sampled columns into a proportion
            # and limits min_n to the number of rows
            values <- c(values[names(values) != "params"], as.list(values$params))
            values <- values[!startsWith(names(values), "colsample")]
            values$min_child_weight <- undo_data_limit(
                values$min_child_weight, trained$spec$args$min_n, limit = n_rows
            )
        }
        values <- values[!vapply(values, is.language, logical(1))]
    }

    # parsnip limits these to the size of the data, inside the engine call
    for (name in names(fit_args)) {
        arg <- fit_args[[name]]
        if (rlang::is_quosure(arg) || !rlang::is_call(arg, c("min_rows", "min_cols"))) next
        arg <- arg[[2]]
        if (!is.language(arg)) {
            # parsnip evaluated it, as it does for rpart
            values[[name]] <- arg
            next
        }
        # ranger and randomForest record the result
        value <- if (is.list(fit)) fit[[name, exact = TRUE]]
        if (!is.numeric(value) || length(value) != 1 || !is_unpinned_arg(arg)) next
        limit <- switch(name,
            min.node.size = fit$num.samples,
            mtry          = fit$num.independent.variables %||% nrow(fit$importance)
        )
        values[[name]] <- undo_data_limit(value, arg, limit)
    }
    values
}

# When a recorded value is the limit that the training data set, the argument was
# the limit or more. Its current value is taken if it agrees with that.
undo_data_limit <- function(value, arg, limit) {
    if (!isTRUE(value == limit)) return(value)
    now <- tryCatch(rlang::eval_tidy(arg), error = function(e) NULL)
    if (is.numeric(now) && length(now) == 1) max(value, now, na.rm = TRUE) else value
}

# The number of rows that a parsnip model fit with a formula was trained on.
# parsnip keeps the data in the environment of the formula, except for engines
# that take a formula, such as lm and rpart.
n_training_rows <- function(trained) {
    terms <- trained$preproc$terms
    if (is.null(terms) && is.list(trained$fit)) {
        n_rows <- NROW(trained$fit[["residuals", exact = TRUE]] %||% trained$fit[["where", exact = TRUE]])
        return(if (n_rows > 0) n_rows)
    }
    data  <- if (!is.null(terms)) rlang::f_env(terms)$data
    if (!is.data.frame(data)) return(NULL)
    tryCatch(nrow(stats::model.frame(terms, data)), error = function(e) NULL)
}

# A model or workflow ready to fit: with the values it was trained with, if it
# was, and with the current values of its other arguments. `data` is the data of
# the fit, or NULL when it is not known yet.
pin_model_args <- function(object, data = NULL) {
    if (inherits(object, "workflow")) {
        spec    <- object$fit$actions$model$spec
        trained <- object$fit$fit
        if (!inherits(spec, "model_spec")) return(object)
        if (inherits(trained, "model_fit")) {
            spec <- restore_spec_args(spec, trained, nrow(data), n_rows = nrow(object$pre$mold$predictors))
        }
        object$fit$actions$model$spec <- pin_spec_args(spec)
    } else if (inherits(object, "model_fit") && inherits(object$spec, "model_spec")) {
        object$spec <- pin_spec_args(restore_spec_args(object$spec, object, nrow(data)))
    }
    object
}

# For a list of models, before they go to workers. A model that fails here stays,
# and its own fit reports the error.
pin_models <- function(models, data = NULL) {
    lapply(models, function(model) tryCatch(pin_model_args(model, data), error = function(e) model))
}
