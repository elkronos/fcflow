context("P2: PARALLEL REFIT TRANSFER AND STORED TRAINING DATA")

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

# A foreach backend that reports two workers, so modeltime runs its parallel
# loop, and runs the tasks in this session. It records
# - `exported`: the objects of the calling frame that the loop body uses,
#   found with foreach::getexports() as doParallel does. doParallel sends
#   them to every worker, and doFuture to every chunk of tasks.
# - `tasks`: the values each task is given, recorded as the task starts.
local_recording_backend <- function(record, frame = parent.frame()) {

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
            switch(item, workers = 2L, name = "p2_recording", version = "1", NULL)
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


# P2-7: EACH MODEL GOES ONLY TO THE WORKER THAT REFITS IT ----

test_that("P2-7: parallel refit sends each model with its own task only", {

    record <- new.env()
    local_recording_backend(record)

    model_tbl <- modeltime_table(
        lm_fit_p2(value ~ date),
        lm_fit_p2(value ~ splines::ns(as.numeric(date), df = 3)),
        lm_fit_p2(value ~ 1)
    )

    set.seed(123)
    refit_par <- modeltime_refit(model_tbl, m750_p2, control = control_refit_recording())

    # Nothing that goes to every worker holds a model
    expect_true(length(record$exported) > 0)
    expect_equal(count_fitted_models(record$exported), 0L)

    # Each task carries exactly one model, in table order
    expect_equal(vapply(record$tasks, count_fitted_models, integer(1)), c(1L, 1L, 1L))

    set.seed(123)
    refit_seq <- modeltime_refit(model_tbl, m750_p2)

    expect_equal(preds_p2(refit_par), preds_p2(refit_seq))
    expect_equal(refit_par$.model_desc, refit_seq$.model_desc)
})

test_that("P2-7: parallel refit keeps ids, failed models and their messages", {

    record <- new.env()
    local_recording_backend(record)

    data_extra <- m750_p2 %>% dplyr::mutate(extra = seq_len(dplyr::n()))

    # .model_id 2, 3 and 4 at list positions 1, 2 and 3. Model 3 needs a
    # column that the refit data lacks.
    model_tbl <- modeltime_table(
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
            modeltime_refit(model_tbl, m750_p2, control = control),
            message = function(m) {
                msgs <<- c(msgs, conditionMessage(m))
                invokeRestart("muffleMessage")
            }
        )
        list(res = res, msgs = msgs)
    }

    # The failure report is printed
    utils::capture.output(out_par <- run_refit(control_refit_recording()))
    utils::capture.output(out_seq <- run_refit(control_refit()))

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
})

test_that("P2-7: parallel refit of one model and of an empty table", {

    record <- new.env()
    local_recording_backend(record)

    one_tbl <- modeltime_table(lm_fit_p2(value ~ date))

    set.seed(123)
    one_par <- modeltime_refit(one_tbl, m750_p2, control = control_refit_recording())
    set.seed(123)
    one_seq <- modeltime_refit(one_tbl, m750_p2)

    expect_equal(length(record$tasks), 1L)
    expect_equal(preds_p2(one_par), preds_p2(one_seq))

    empty_tbl <- one_tbl[0, ]
    empty_par <- tryCatch(
        modeltime_refit(empty_tbl, m750_p2, control = control_refit_recording()),
        error = function(e) e
    )
    empty_seq <- tryCatch(
        modeltime_refit(empty_tbl, m750_p2),
        error = function(e) e
    )

    if (inherits(empty_seq, "error")) {
        expect_s3_class(empty_par, "error")
        expect_equal(conditionMessage(empty_par), conditionMessage(empty_seq))
    } else {
        expect_equal(nrow(empty_par), 0L)
        expect_equal(names(empty_par), names(empty_seq))
    }
})

test_that("P2-7: parallel refit of a model that stores a call with ..1", {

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

    model_tbl <- modeltime_table(wflw, wflw)

    set.seed(123)
    refit_par <- modeltime_refit(
        model_tbl, m750_p2,
        control = control_refit(allow_par = TRUE, cores = 2)
    )
    set.seed(123)
    refit_seq <- modeltime_refit(model_tbl, m750_p2)

    expect_false(any(purrr::map_lgl(refit_par$.model, is.null)))
    expect_equal(preds_p2(refit_par), preds_p2(refit_seq))
})

test_that("P2-7: parallel refit on doParallel workers matches sequential", {

    skip_on_cran()

    parallel_stop()
    withr::defer(parallel_stop())

    model_tbl <- modeltime_table(
        lm_fit_p2(value ~ date),
        lm_fit_p2(value ~ 1),
        lm_fit_p2(value ~ splines::ns(as.numeric(date), df = 3))
    )

    parallel_start(2, .method = "parallel")
    expect_equal(foreach::getDoParName(), "doParallelSNOW")

    set.seed(123)
    refit_par <- modeltime_refit(
        model_tbl, m750_p2,
        control = control_refit(allow_par = TRUE, cores = 2)
    )
    parallel_stop()

    set.seed(123)
    refit_seq <- modeltime_refit(model_tbl, m750_p2)

    expect_equal(preds_p2(refit_par), preds_p2(refit_seq))
})
