# HELPERS ----

m750_p2 <- timetk::m4_monthly %>% dplyr::filter(id == "M750")

lm_fit_p2 <- function(f, data = m750_p2) {
    parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        fit(f, data = data)
}

# Number of fitted models (workflows and parsnip fits) in an object. Looks
# into lists, into function environments and into environments that are not
# package, namespace or global environments.
count_fitted_models <- function(x) {
    seen <- list()
    walk <- function(x) {
        if (inherits(x, c("workflow", "model_fit"))) return(1L)
        if (is.function(x)) return(walk(environment(x)))
        if (is.environment(x)) {
            if (isNamespace(x) || environmentName(x) != "" ||
                identical(x, globalenv()) || identical(x, emptyenv())) {
                return(0L)
            }
            for (s in seen) if (identical(s, x)) return(0L)
            seen[[length(seen) + 1L]] <<- x
            return(sum(vapply(as.list(x, all.names = TRUE), walk, integer(1))))
        }
        if (is.list(x)) return(sum(vapply(x, walk, integer(1))))
        0L
    }
    walk(x)
}

# A foreach backend that reports two workers and the backend name `name`, so
# fcflow runs its parallel loop and picks the loop for that backend, and
# runs the tasks in this session. It records
# - `exported`: the objects of the calling frame that the loop body uses,
#   found with foreach::getexports() as doParallel does. doParallel sends
#   them to every worker once per loop.
# - `tasks`: the values each task is given, recorded as the task starts.
local_recording_backend <- function(record, name = "p2_recording", frame = parent.frame()) {

    old <- get_foreach_backend()
    withr::defer(set_foreach_backend(old), envir = frame)

    record$exported <- NULL
    record$tasks    <- list()

    record_task <- function(env) {
        vals <- as.list(env, all.names = TRUE)
        # The body adds its own variables after the first task
        if (length(record$tasks) > 0) vals <- vals[names(record$tasks[[1]])]
        record$tasks[[length(record$tasks) + 1L]] <- vals
    }

    foreach::setDoPar(
        fun = function(obj, expr, envir, data) {
            exported <- new.env()
            foreach::getexports(expr, exported, envir)
            record$exported <- as.list(exported, all.names = TRUE)

            task_expr <- bquote({ .(record_task)(environment()); .(expr) })
            do.call(foreach::`%do%`, list(obj, task_expr), envir = new.env(parent = envir))
        },
        data = NULL,
        info = function(data, item) {
            switch(item, workers = 2L, name = name, version = "1", NULL)
        }
    )
}

# control_refit() for the recording backend. The packages are left out: the
# tasks run in this session, which must not attach the workers' packages.
control_refit_recording <- function() {
    ctrl <- control_refit(allow_par = TRUE, cores = 2)
    ctrl$packages <- NULL
    ctrl
}

preds_p2 <- function(model_tbl, new_data = m750_p2) {
    purrr::map(model_tbl$.model, ~ predict(.x, new_data)$.pred)
}


# P2-7: THE REFIT LOOP DEPENDS ON THE BACKEND ----

# Coefficients of each refit lm model
coefs_p2 <- function(model_tbl) {
    purrr::map(model_tbl$.model, ~ stats::coef(parsnip::extract_fit_engine(.x)))
}

formulas_p2 <- list(
    value ~ date,
    value ~ splines::ns(as.numeric(date), df = 3),
    value ~ 1,
    value ~ date,
    value ~ splines::ns(as.numeric(date), df = 2),
    value ~ 1
)

# lm models whose formulas keep the global environment, which serialize()
# never writes
lm_fits_global <- function(formulas) {
    lapply(formulas, function(f) {
        environment(f) <- globalenv()
        lm_fit_p2(f)
    })
}

test_that("P2-7: doParallel clusters run main's refit loop, doFuture a task per model", {

    skip_on_cran()

    old <- get_foreach_backend()
    withr::defer(set_foreach_backend(old))

    fake_backend <- function(name, workers = 2L) {
        foreach::setDoPar(
            fun  = function(obj, expr, envir, data) stop("not run"),
            data = NULL,
            info = function(data, item) {
                switch(item, workers = workers, name = name, version = "1", NULL)
            }
        )
    }

    # doFuture and the fork backends: a task per model
    for (name in c("doFuture", "doParallelMC", "doMC")) {
        fake_backend(name)
        expect_true(refit_model_tasks(allow_par = TRUE))
        expect_false(refit_model_tasks(allow_par = FALSE))
    }

    # doParallel with a cluster and any other backend: main's loop
    for (name in c("doParallelSNOW", "doSNOW", "doMPI", "doRedis")) {
        fake_backend(name)
        expect_false(refit_model_tasks(allow_par = TRUE))
    }

    # One worker: the loop runs with %do%
    fake_backend("doFuture", workers = 1L)
    expect_false(refit_model_tasks(allow_par = TRUE))

    model_tbl <- do.call(fc_table, lm_fits_global(formulas_p2))
    set.seed(123)
    refit_seq <- fc_refit(model_tbl, m750_p2)

    # doParallel with a cluster: the model list goes to each worker once, and
    # each task is a model position and its seed, so doParallel gives each
    # model to the next free worker
    record <- new.env()
    local_recording_backend(record, name = "doParallelSNOW")
    set.seed(123)
    refit_snow <- fc_refit(model_tbl, m750_p2, control = control_refit_recording())

    expect_identical(record$exported$models, model_tbl$.model)
    expect_equal(count_fitted_models(record$exported), 6L)
    expect_equal(length(record$tasks), 6L)
    expect_equal(vapply(record$tasks, count_fitted_models, integer(1)), rep(0L, 6))
    expect_equal(vapply(record$tasks, function(task) task$i, integer(1)), 1:6)
    expect_equal(preds_p2(refit_snow), preds_p2(refit_seq))

    # doFuture: nothing that goes with every task holds a model, and each
    # task holds its own model
    record <- new.env()
    local_recording_backend(record, name = "doFuture")
    set.seed(123)
    refit_future <- fc_refit(model_tbl, m750_p2, control = control_refit_recording())

    expect_true(length(record$exported) > 0)
    expect_equal(count_fitted_models(record$exported), 0L)
    expect_equal(length(record$tasks), 6L)
    expect_equal(vapply(record$tasks, count_fitted_models, integer(1)), rep(1L, 6))
    # Each model travels in an environment of its own, which doFuture does
    # not scan for globals. count_fitted_models() looks into environments, so
    # it counts a model passed by itself the same way.
    expect_true(all(vapply(
        record$tasks, function(task) is.environment(task$model_env), logical(1)
    )))
    expect_identical(lapply(record$tasks, function(task) task$model_env$model), model_tbl$.model)
    expect_equal(preds_p2(refit_future), preds_p2(refit_seq))
    expect_equal(refit_future$.model_desc, refit_seq$.model_desc)
})

test_that("P2-7: fork backends refit a model per task, other backends run main's loop", {

    model_tbl <- do.call(fc_table, lm_fits_global(formulas_p2))
    set.seed(123)
    refit_seq <- fc_refit(model_tbl, m750_p2)

    for (name in c("doParallelMC", "doMC", "p2_recording")) {
        record <- new.env()
        local_recording_backend(record, name = name)

        set.seed(123)
        refit_par <- fc_refit(model_tbl, m750_p2, control = control_refit_recording())

        models_per_task <- if (name == "p2_recording") 0L else 1L
        expect_equal(count_fitted_models(record$exported), 6L * (1L - models_per_task))
        expect_equal(length(record$tasks), 6L)
        expect_equal(
            vapply(record$tasks, count_fitted_models, integer(1)),
            rep(models_per_task, 6)
        )
        expect_equal(preds_p2(refit_par), preds_p2(refit_seq))
    }
})

test_that("P2-7: parallel refit keeps ids, failed models and their messages", {

    data_extra <- m750_p2 %>% dplyr::mutate(extra = seq_len(dplyr::n()))

    # .model_id 2, 3 and 4 at list positions 1, 2 and 3. Model 3 needs a
    # column that the refit data lacks.
    model_tbl <- fc_table(
        lm_fit_p2(value ~ date),
        lm_fit_p2(value ~ date),
        lm_fit_p2(value ~ date + extra, data = data_extra),
        lm_fit_p2(value ~ 1)
    ) %>%
        dplyr::filter(.model_id != 1)

    run_refit <- function(control) {
        msgs <- character()
        set.seed(123)
        res <- withCallingHandlers(
            fc_refit(model_tbl, m750_p2, control = control),
            message = function(m) {
                msgs <<- c(msgs, conditionMessage(m))
                invokeRestart("muffleMessage")
            }
        )
        list(res = res, msgs = msgs)
    }

    # The failure report is printed
    utils::capture.output(out_seq <- run_refit(control_refit()))

    for (name in c("doParallelSNOW", "doFuture")) {
        record <- new.env()
        local_recording_backend(record, name = name)

        utils::capture.output(out_par <- run_refit(control_refit_recording()))

        expect_equal(length(record$tasks), 3L)
        expect_equal(out_par$res$.model_id, c(2L, 3L, 4L))
        expect_null(out_par$res$.model[[2]])
        expect_false(is.null(out_par$res$.model[[1]]))
        expect_false(is.null(out_par$res$.model[[3]]))

        expect_true(any(grepl("Model 3 Error", out_par$msgs)))
        expect_false(any(grepl("Model 2 Error|Model 4 Error", out_par$msgs)))
        expect_equal(
            grep("^Model [0-9]+ Error", out_par$msgs, value = TRUE),
            grep("^Model [0-9]+ Error", out_seq$msgs, value = TRUE)
        )

        expect_equal(out_par$res$.model_id, out_seq$res$.model_id)
        expect_equal(
            preds_p2(out_par$res[c(1, 3), ]),
            preds_p2(out_seq$res[c(1, 3), ])
        )
    }
})

test_that("P2-7: each model keeps its own seed with either loop", {

    # The formula draws a noise column, so each refit depends on its seed
    model_tbl <- do.call(fc_table, lm_fits_global(
        rep(list(value ~ date + I(stats::rnorm(length(date)))), 5)
    ))

    set.seed(123)
    refit_seq <- fc_refit(model_tbl, m750_p2)

    for (name in c("doParallelSNOW", "doFuture")) {
        record <- new.env()
        local_recording_backend(record, name = name)

        set.seed(123)
        refit_par <- fc_refit(model_tbl, m750_p2, control = control_refit_recording())

        expect_equal(length(record$tasks), 5L)
        expect_identical(coefs_p2(refit_par), coefs_p2(refit_seq))
    }

    # The models draw different numbers
    coefs <- coefs_p2(refit_seq)
    expect_false(isTRUE(all.equal(coefs[[1]], coefs[[2]])))
    expect_false(isTRUE(all.equal(coefs[[1]], coefs[[3]])))
})

test_that("P2-7: parallel refit of one model and of an empty table", {

    one_tbl <- fc_table(lm_fit_p2(value ~ date))
    set.seed(123)
    one_seq <- fc_refit(one_tbl, m750_p2)

    empty_tbl <- one_tbl[0, ]
    empty_seq <- tryCatch(
        fc_refit(empty_tbl, m750_p2),
        error = function(e) e
    )

    for (name in c("doParallelSNOW", "doFuture")) {
        record <- new.env()
        local_recording_backend(record, name = name)

        set.seed(123)
        one_par <- fc_refit(one_tbl, m750_p2, control = control_refit_recording())

        expect_equal(length(record$tasks), 1L)
        expect_equal(preds_p2(one_par), preds_p2(one_seq))

        empty_par <- tryCatch(
            fc_refit(empty_tbl, m750_p2, control = control_refit_recording()),
            error = function(e) e
        )

        if (inherits(empty_seq, "error")) {
            expect_s3_class(empty_par, "error")
            expect_equal(conditionMessage(empty_par), conditionMessage(empty_seq))
        } else {
            expect_equal(nrow(empty_par), 0L)
            expect_equal(names(empty_par), names(empty_seq))
        }
    }
})

test_that("P2-7: parallel refit of a model that stores a call with ..1", {

    skip_if_quick()
    skip_on_cran()
    skip_if_not_installed("future")
    skip_if_not_installed("doFuture")

    parallel_stop()
    withr::defer(parallel_stop())

    # step_mutate_at() keeps its purrr lambda, a formula that contains ..1.
    # Recent versions of future fail to look ..1 up when doFuture scans an
    # iterated model from a frame whose `...` is empty.
    rec <- recipes::recipe(value ~ date, m750_p2) %>%
        recipes::step_mutate(date_num = as.numeric(date)) %>%
        recipes::step_mutate_at(date_num, fn = ~ ..1 / 1000) %>%
        recipes::step_rm(date)

    wflw <- workflows::workflow() %>%
        workflows::add_recipe(rec) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        fit(m750_p2)

    stored_fn <- workflows::extract_recipe(wflw)$steps[[2]]$fn
    expect_true("..1" %in% all.names(stored_fn))

    model_tbl <- fc_table(wflw, wflw)

    set.seed(123)
    refit_par <- fc_refit(
        model_tbl, m750_p2,
        control = control_refit(allow_par = TRUE, cores = 2)
    )
    set.seed(123)
    refit_seq <- fc_refit(model_tbl, m750_p2)

    expect_false(any(purrr::map_lgl(refit_par$.model, is.null)))
    expect_equal(preds_p2(refit_par), preds_p2(refit_seq))
})

test_that("P2-7: parallel refit on doParallel workers matches sequential", {

    skip_on_cran()

    parallel_stop()
    withr::defer(parallel_stop())

    # Models 4 and 5 draw a noise column, so their refits depend on the seed
    model_tbl <- fc_table(
        lm_fit_p2(value ~ date),
        lm_fit_p2(value ~ 1),
        lm_fit_p2(value ~ splines::ns(as.numeric(date), df = 3)),
        lm_fit_p2(value ~ date + I(stats::rnorm(length(date)))),
        lm_fit_p2(value ~ date + I(stats::rnorm(length(date))))
    )

    parallel_start(2, .method = "parallel")
    expect_equal(foreach::getDoParName(), "doParallelSNOW")
    expect_false(refit_model_tasks(allow_par = TRUE))

    set.seed(123)
    refit_par <- fc_refit(
        model_tbl, m750_p2,
        control = control_refit(allow_par = TRUE, cores = 2)
    )
    parallel_stop()

    set.seed(123)
    refit_seq <- fc_refit(model_tbl, m750_p2)

    expect_equal(preds_p2(refit_par[1:3, ]), preds_p2(refit_seq[1:3, ]))
    expect_identical(coefs_p2(refit_par), coefs_p2(refit_seq))
    expect_false(isTRUE(all.equal(coefs_p2(refit_seq)[[4]], coefs_p2(refit_seq)[[5]])))
})


# P2-8: FITTED OBJECTS WITHOUT EXTRA COPIES OF THE TRAINING DATA ----

# TRUE when a data frame or matrix with at least `n` rows can be reached from
# `x` through lists, attributes, functions and environments other than
# package, namespace and global environments (quosures and formulas keep
# their environments in attributes)
holds_rows <- function(x, n) {
    seen  <- list()
    found <- FALSE
    walk <- function(x) {
        if (found) return(invisible())
        if (is.environment(x)) {
            if (isNamespace(x) || environmentName(x) != "" ||
                identical(x, globalenv()) || identical(x, emptyenv())) {
                return(invisible())
            }
            for (s in seen) if (identical(s, x)) return(invisible())
            seen[[length(seen) + 1L]] <<- x
            for (v in ls(x, all.names = TRUE)) walk(get(v, envir = x))
            walk(parent.env(x))
            return(invisible())
        }
        if (is.data.frame(x) || is.matrix(x)) {
            if (NROW(x) >= n) found <<- TRUE
        }
        if (is.symbol(x)) return(invisible())
        if (rlang::is_quosure(x)) {
            walk(rlang::quo_get_env(x))
            walk(rlang::quo_get_expr(x))
            return(invisible())
        }
        if (is.function(x)) walk(environment(x))
        for (a in attributes(x)) walk(a)
        if (is.list(x) || is.pairlist(x) || is.call(x)) {
            for (i in seq_along(x)) {
                el <- x[[i]]
                if (!is.symbol(el)) walk(el)
            }
        }
        invisible()
    }
    walk(x)
    found
}

m750_x_p2 <- m750_p2 %>%
    dplyr::mutate(
        month = lubridate::month(date, label = TRUE),
        x1    = as.numeric(date) %% 7
    )

round_trip_p2 <- function(x) {
    path <- tempfile(fileext = ".rds")
    on.exit(unlink(path))
    saveRDS(x, path)
    readRDS(path)
}

# smooth 4.5 and later keep a C++ object (adamCpp) in each ADAM fit, and
# forecast.adam() calls it. Its pointer does not survive saveRDS(), so a
# reloaded ADAM fit cannot forecast with these smooth versions, on main as
# well. For such fits, check the part that P2-8 slims: the stored xreg recipe
# bakes new data the same way after the reload.
expect_adam_round_trip_p2 <- function(fit, new_data, preds) {
    rds <- round_trip_p2(fit)
    if (is.null(fit$fit$models$model_1$adamCpp)) {
        expect_identical(predict(rds, new_data), preds)
    } else {
        expect_identical(
            bake_xreg_recipe(rds$fit$extras$xreg_recipe, new_data, format = "tbl"),
            bake_xreg_recipe(fit$fit$extras$xreg_recipe, new_data, format = "tbl")
        )
    }
}

test_that("P2-8: fitted models keep the xreg recipe without the training data", {

    train <- m750_x_p2[1:280, ]
    test  <- m750_x_p2[281:306, ]

    fit_arima <- arima_reg(
        seasonal_period = 12, non_seasonal_ar = 1, non_seasonal_differences = 1,
        non_seasonal_ma = 1, seasonal_ar = 0, seasonal_differences = 0, seasonal_ma = 0
    ) %>%
        parsnip::set_engine("arima") %>%
        fit(value ~ date + month + x1, data = train)

    stored <- fit_arima$fit$extras$xreg_recipe

    expect_s3_class(stored, "recipe")
    expect_equal(nrow(stored$template), 0L)
    expect_false(holds_rows(stored, nrow(train)))

    # Without its training data the recipe cannot be juiced, and says so
    # instead of returning zero rows
    expect_false(stored$retained)
    expect_error(recipes::juice(stored), "retain = TRUE")
    expect_error(recipes::bake(stored, new_data = NULL), "retain = TRUE")
    expect_warning(
        expect_null(juice_xreg_recipe(stored)),
        "Failed to process regressors"
    )

    # The stored recipe bakes the regressors the model was fitted on
    predictors <- train %>% dplyr::select(-value)
    expect_equal(
        bake_xreg_recipe(stored, predictors, format = "matrix"),
        juice_xreg_recipe(create_xreg_recipe(predictors), format = "matrix")
    )

    # Predictions and refits from the slimmer model, also after saveRDS()
    preds <- predict(fit_arima, test)
    fit_rds <- round_trip_p2(fit_arima)
    expect_identical(predict(fit_rds, test), preds)

    refit_tbl <- fc_table(fit_rds) %>% fc_refit(m750_x_p2)
    refit_new <- refit_tbl$.model[[1]]
    expect_equal(nrow(refit_new$fit$extras$xreg_recipe$template), 0L)
    expect_equal(nrow(predict(refit_new, test)), nrow(test))
})

test_that("P2-8: the zero-row template bakes like the full one", {

    predictors <- tibble::tibble(
        date  = seq(as.Date("2020-01-01"), by = "month", length.out = 24),
        shop  = rep(c("a", "b", "c"), 8),
        promo = factor(rep(c("no", "yes"), 12)),
        x1    = c(NA, stats::rnorm(23))
    )
    full <- create_xreg_recipe(predictors, prepare = TRUE)
    slim <- drop_recipe_training_data(full)

    expect_equal(nrow(slim$template), 0L)
    expect_equal(names(slim$template), names(full$template))
    expect_false(slim$retained)
    expect_true(full$retained)

    # Character columns become factors from the template's column types; new
    # levels, NA values and zero rows bake the same way
    new_data <- tibble::tibble(
        date  = seq(as.Date("2022-01-01"), by = "month", length.out = 4),
        shop  = c("a", "d", NA, "c"),
        promo = factor(c("yes", NA, "no", "no"), levels = c("no", "yes")),
        x1    = c(1, NA, 3, 4)
    )
    suppressWarnings({
        baked_full <- bake_xreg_recipe(full, new_data, format = "tbl")
        baked_slim <- bake_xreg_recipe(slim, new_data, format = "tbl")
    })
    expect_identical(baked_slim, baked_full)
    expect_identical(
        bake_xreg_recipe(slim, new_data[0, ], format = "matrix"),
        bake_xreg_recipe(full, new_data[0, ], format = "matrix")
    )

    # create_xreg_recipe() still returns a recipe that can be juiced
    expect_equal(nrow(juice_xreg_recipe(full)), nrow(predictors))

    # No regressors: nothing to trim
    expect_null(drop_recipe_training_data(NULL))
})

test_that("P2-8: create_xreg_recipe() steps keep no environment with the data", {

    predictors <- m750_x_p2 %>% dplyr::select(-value)

    # Selectors resolve when the unprepped recipe is prepped later
    # Steps keep their quosures in `terms`, step_mutate() in `inputs`
    spec <- create_xreg_recipe(predictors, prepare = FALSE)
    expect_true(any(purrr::map_lgl(spec$steps, ~ inherits(.x, "step_mutate"))))
    for (step in spec$steps) {
        for (q in c(step$terms, step$inputs)) expect_identical(rlang::quo_get_env(q), baseenv())
    }
    expect_false(holds_rows(spec$steps, nrow(predictors)))

    prepped <- recipes::prep(spec)
    expect_identical(
        juice_xreg_recipe(prepped),
        juice_xreg_recipe(create_xreg_recipe(predictors, prepare = TRUE))
    )

    # Ordered factors still become regular factors before dummy encoding
    no_dummies <- create_xreg_recipe(predictors, dummy_encode = FALSE)
    month_col  <- juice_xreg_recipe(no_dummies)$month
    expect_s3_class(month_col, "factor")
    expect_false(is.ordered(month_col))
})

test_that("P2-8: recursive recipe transforms keep only the prepped recipe", {

    horizon <- 6
    ext <- m750_p2 %>%
        dplyr::select(date, value) %>%
        timetk::future_frame(date, .length_out = horizon, .bind_data = TRUE)

    recipe_lag <- recipes::recipe(value ~ date, data = ext) %>%
        recipes::step_lag(value, lag = 1:horizon)

    lagged   <- recipe_lag %>% recipes::prep() %>% recipes::juice()
    full     <- tidyr::drop_na(lagged)
    future   <- dplyr::filter(lagged, is.na(value))

    fit_rec <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        fit(value ~ ., data = full) %>%
        recursive(transform = recipe_lag, train_tail = utils::tail(full, horizon))

    closure_env <- environment(fit_rec$spec$transform)
    expect_false(exists(".transform", envir = closure_env, inherits = FALSE))
    expect_equal(nrow(closure_env$.recipe$template), 0L)
    expect_error(recipes::juice(closure_env$.recipe), "retain = TRUE")

    preds   <- predict(fit_rec, future)
    fit_rds <- round_trip_p2(fit_rec)
    expect_identical(predict(fit_rds, future), preds)
    expect_equal(nrow(predict(fit_rds, future[0, ])), 0L)

    # A prepped recipe from the user is copied, not changed
    prepped <- recipes::prep(recipe_lag)
    fit_prepped <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        fit(value ~ ., data = full) %>%
        recursive(transform = prepped, train_tail = utils::tail(full, horizon))
    expect_equal(nrow(prepped$template), nrow(ext))
    expect_identical(predict(fit_prepped, future), preds)

    # Refit keeps the slim transform
    refit_tbl <- fc_table(fit_rds) %>% fc_refit(full)
    refit_env <- environment(refit_tbl$.model[[1]]$spec$transform)
    expect_equal(nrow(refit_env$.recipe$template), 0L)

    # Function transforms still need their function
    lag_fun <- function(data) {
        data %>% timetk::tk_augment_lags(value, .lags = 1:horizon)
    }
    fit_fun <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        fit(value ~ ., data = full %>% dplyr::rename_with(~ gsub("lag_", "value_lag", .x))) %>%
        recursive(transform = lag_fun, train_tail = utils::tail(full, horizon))
    expect_true(exists(".transform", envir = environment(fit_fun$spec$transform), inherits = FALSE))
})

test_that("P2-8: arima_boost stores the ARIMA call with the series and without the function", {

    skip_if_not_installed("xgboost")

    train <- m750_x_p2[1:280, ]
    test  <- m750_x_p2[281:306, ]

    set.seed(123)
    fit_ab <- arima_boost(
        seasonal_period = 12, non_seasonal_ar = 1, non_seasonal_differences = 1,
        non_seasonal_ma = 1, seasonal_ar = 0, seasonal_differences = 1, seasonal_ma = 1,
        trees = 20, learn_rate = 0.1
    ) %>%
        parsnip::set_engine("arima_xgboost", nthread = 1) %>%
        fit(value ~ date + month + x1, data = train)

    arima_fit <- fit_ab$fit$models$model_1

    expect_identical(arima_fit$series, "outcome")
    expect_identical(arima_fit$call[[1]], quote(forecast::Arima))

    # The call holds the training series once, as `y`, and no function
    expect_identical(arima_fit$call$y, arima_fit$x)
    expect_identical(as.numeric(arima_fit$call$y), train$value)
    expect_identical(
        names(which(lengths(as.list(arima_fit$call)) >= nrow(train))),
        "y"
    )
    expect_false(any(vapply(as.list(arima_fit$call), is.function, logical(1))))
    expect_false(holds_rows(arima_fit$call, 2))

    # Same model as a direct call to Arima() on the series
    direct <- forecast::Arima(
        stats::ts(train$value, frequency = 12),
        order = c(1, 1, 1), seasonal = c(0, 1, 1)
    )
    expect_equal(stats::coef(arima_fit), stats::coef(direct))

    printed <- utils::capture.output(print(fit_ab))
    expect_true(any(grepl("Series: outcome", printed, fixed = TRUE)))
    expect_false(any(grepl("structure(", printed, fixed = TRUE)))

    preds <- predict(fit_ab, test)
    expect_identical(predict(round_trip_p2(fit_ab), test), preds)
})

test_that("P2-8: update() on the arima_xgboost ARIMA refits on the training series", {

    skip_if_not_installed("xgboost")

    train <- m750_x_p2[1:120, ]

    set.seed(123)
    fit_ab <- arima_boost(
        seasonal_period = 12, non_seasonal_ar = 1, non_seasonal_differences = 1,
        non_seasonal_ma = 1, seasonal_ar = 0, seasonal_differences = 1, seasonal_ma = 1,
        trees = 20, learn_rate = 0.1
    ) %>%
        parsnip::set_engine("arima_xgboost", nthread = 1) %>%
        fit(value ~ date + x1, data = train)
    arima_fit <- parsnip::extract_fit_engine(fit_ab)$models$model_1

    set.seed(123)
    fit_auto <- arima_boost(seasonal_period = 12, trees = 20, learn_rate = 0.1) %>%
        parsnip::set_engine("auto_arima_xgboost", nthread = 1) %>%
        fit(value ~ date + x1, data = train)
    auto_fit <- parsnip::extract_fit_engine(fit_auto)$models$model_1

    # Neither call names the series that only existed during the fit
    expect_false("outcome" %in% all.names(arima_fit$call))
    expect_false("outcome" %in% all.names(auto_fit$call))
    expect_identical(arima_fit$series, "outcome")

    # update() fits the same model again on the training series (before
    # P2-8 the stored call held the series too): the model of a direct call
    # to Arima() on that series
    direct <- forecast::Arima(
        stats::ts(train$value, frequency = 12),
        order = c(1, 1, 1), seasonal = c(0, 1, 1)
    )
    refit <- update(arima_fit)
    expect_identical(stats::coef(refit), stats::coef(arima_fit))
    expect_identical(as.numeric(stats::fitted(refit)), as.numeric(stats::fitted(arima_fit)))
    expect_identical(refit$sigma2, arima_fit$sigma2)
    expect_identical(refit$loglik, arima_fit$loglik)
    expect_equal(stats::coef(refit), stats::coef(direct))
    expect_equal(as.numeric(stats::fitted(refit)), as.numeric(stats::fitted(direct)))

    # A series named `outcome` in the workspace is not used
    outcome <- stats::ts(rev(train$value), frequency = 12)
    expect_identical(stats::coef(update(arima_fit)), stats::coef(arima_fit))
    expect_identical(stats::coef(eval(stats::getCall(arima_fit))), stats::coef(arima_fit))

    # update() with a changed argument refits that model on the training series
    refit_ml <- update(arima_fit, method = "ML")
    direct_ml <- forecast::Arima(
        stats::ts(train$value, frequency = 12),
        order = c(1, 1, 1), seasonal = c(0, 1, 1), method = "ML"
    )
    expect_equal(stats::coef(refit_ml), stats::coef(direct_ml))

    # With a Box-Cox lambda the call holds the series before the transform,
    # so update() transforms it once, as the fit did
    set.seed(123)
    fit_lambda <- arima_boost(
        seasonal_period = 12, non_seasonal_ar = 1, non_seasonal_differences = 1,
        non_seasonal_ma = 1, seasonal_ar = 0, seasonal_differences = 1, seasonal_ma = 1,
        trees = 20, learn_rate = 0.1
    ) %>%
        parsnip::set_engine("arima_xgboost", nthread = 1, lambda = 0) %>%
        fit(value ~ date + x1, data = train)
    arima_lambda <- parsnip::extract_fit_engine(fit_lambda)$models$model_1
    expect_identical(as.numeric(arima_lambda$call$y), train$value)
    refit_lambda <- update(arima_lambda)
    expect_identical(stats::coef(refit_lambda), stats::coef(arima_lambda))
    expect_identical(as.numeric(stats::fitted(refit_lambda)), as.numeric(stats::fitted(arima_lambda)))
})

test_that("P2-8: ADAM models with the slim xreg recipe predict the same after saveRDS()", {

    skip_if_quick()
    skip_if_not_installed("smooth")

    train <- m750_x_p2[1:280, ]
    test  <- m750_x_p2[281:306, ]

    fit_adam <- adam_reg(seasonal_period = 12, ets_model = "ANN") %>%
        parsnip::set_engine("adam") %>%
        fit(value ~ date, data = train)
    expect_true(length(utils::capture.output(print(fit_adam))) > 0)

    preds <- predict(fit_adam, test)
    expect_adam_round_trip_p2(fit_adam, test, preds)

    # Combined models
    fit_comb <- adam_reg(seasonal_period = 12, ets_model = "CNN") %>%
        parsnip::set_engine("adam") %>%
        fit(value ~ date, data = train)
    expect_equal(nrow(predict(fit_comb, test)), nrow(test))

    # Order selection hands the data on to auto.adam() during the fit
    fit_sel <- adam_reg(seasonal_period = 12, ets_model = "ANN", select_order = TRUE) %>%
        parsnip::set_engine("adam") %>%
        fit(value ~ date, data = train)
    expect_equal(nrow(predict(fit_sel, test)), nrow(test))

    # auto_adam with a regressor
    fit_auto <- adam_reg(seasonal_period = 12) %>%
        parsnip::set_engine("auto_adam") %>%
        fit(value ~ date + x1, data = train)
    preds_auto <- predict(fit_auto, test)
    expect_adam_round_trip_p2(fit_auto, test, preds_auto)
})

test_that("P2-8: update() on the ADAM engine refits on the data in its call", {

    skip_if_not_installed("smooth")

    train <- m750_p2[1:60, ]

    fit_adam <- adam_reg(seasonal_period = 12, ets_model = "ANN") %>%
        parsnip::set_engine("adam") %>%
        fit(value ~ date, data = train)
    engine <- parsnip::extract_fit_engine(fit_adam)$models$model_1

    # The stored call holds the training data, so update() and
    # eval(getCall()) fit the same model again
    expect_true(is.data.frame(engine$call$data))
    expect_equal(as.numeric(stats::fitted(update(engine))), as.numeric(stats::fitted(engine)))
    expect_equal(
        as.numeric(stats::fitted(eval(stats::getCall(engine)))),
        as.numeric(stats::fitted(engine))
    )

    # A workspace object named `data` is not used
    data <- data.frame(..y = rev(train$value) * 2)
    expect_equal(as.numeric(stats::fitted(update(engine))), as.numeric(stats::fitted(engine)))
})

test_that("P2-8: the best-model report is a plain tibble with every id", {

    make_tbl <- function(id) {
        tbl <- tibble::tibble(
            .model_id         = 1:2,
            .model            = list(paste0("m1_", id), paste0("m2_", id)),
            .model_desc       = c("M1", "M2"),
            .type             = "Test",
            .calibration_data = list(paste0("c1_", id), paste0("c2_", id))
        )
        class(tbl) <- c("fc_tbl", class(tbl))
        tbl
    }

    # "A" has no usable metric
    ids <- c("C", "A", "B")
    obj <- tibble::tibble(id = ids, .model_tables = lapply(ids, make_tbl))
    attr(obj, "id") <- "id"
    acc <- tibble::tibble(
        id          = rep(ids, each = 2),
        .model_id   = rep(1:2, 3),
        .model_desc = rep(c("M1", "M2"), 3),
        .type       = "Test",
        rmse        = c(1, 3, NA, NA, 2, 1)
    )
    attr(obj, "accuracy_tbl")      <- acc
    attr(obj, "test_forecast_tbl") <- tibble::tibble(id = ids, .model_id = 1L, .value = 1)
    class(obj) <- c("fc_nested_tbl", class(obj))

    expect_warning(
        best <- fc_nested_select_best(obj, metric = "rmse", filter_test_forecasts = FALSE),
        "did not have a best local model"
    )
    report <- extract_nested_best_model_report(best)

    expect_identical(class(report), c("tbl_df", "tbl", "data.frame"))
    expect_setequal(names(attributes(report)), c("names", "row.names", "class"))

    expected <- tibble::tibble(
        id          = ids,
        .model_id   = c(1L, NA, 2L),
        .model_desc = c("M1", NA, "M2"),
        .type       = c("Test", NA, "Test"),
        rmse        = c(1, NA, 1)
    )
    expect_identical(report, expected)

    # Saved once: the logs stay attributes of the nested table only
    expect_false(holds_rows(attributes(report)[c("names", "class")], 1))
    expect_null(attr(report, "test_forecast_tbl"))
})
