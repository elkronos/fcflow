# A parallel worker is a new R session with the default options. Options that
# change a fit gave another model there than in a sequential run.

po_data <- withr::with_seed(1, data.frame(
    date  = seq(as.Date("2024-01-01"), by = "day", length.out = 80),
    g     = factor(sample(c("a", "b", "c"), 80, TRUE)),
    value = 100 + (0:79 %% 14) * 3 + stats::rnorm(80)
))
po_control <- function(fun, parallel) fun(allow_par = parallel, cores = if (parallel) 2 else 1)
po_local_options <- function(frame = parent.frame()) {
    template <- timetk::get_tk_time_scale_template()
    template$frequency[template$time_scale == "day"] <- "2 weeks"
    withr::local_options(
        tk_time_scale_template = template,
        contrasts              = c("contr.sum", "contr.poly"),
        lubridate.week.start   = 1,
        .local_envir           = frame
    )
}

test_that("with_task_seed() sets the options for its task only", {
    before <- options()[c("contrasts", "na.action")]
    seen   <- fcflow:::with_task_seed(1, getOption("contrasts"), options = list(contrasts = c("contr.sum", "contr.poly")))
    expect_identical(seen, c("contr.sum", "contr.poly"))
    expect_identical(options()[c("contrasts", "na.action")], before)
})

test_that("parallel workers use the options of the session that change a fit", {
    skip_on_cran()
    skip_if_not_installed("doParallel")

    # The workers start before the options are set
    parallel_start(2)
    withr::defer(parallel_stop())
    po_local_options()

    # fc_refit()
    snaive <- naive_reg(seasonal_period = "auto") %>% parsnip::set_engine("snaive")
    lm_mod <- parsnip::linear_reg() %>% parsnip::set_engine("lm")
    fits   <- suppressMessages(fc_table(
        parsnip::fit(snaive, value ~ date, po_data[1:60, ]),
        parsnip::fit(lm_mod, value ~ g + lubridate::wday(date), po_data[1:60, ])
    ))
    refit <- lapply(c(FALSE, TRUE), function(p) {
        suppressMessages(fc_refit(fits, po_data, control = po_control(control_refit, p)))
    })
    expect_match(refit[[2]]$.model_desc[1], "SNAIVE [14]", fixed = TRUE)
    expect_identical(refit[[2]]$.model_desc, refit[[1]]$.model_desc)
    expect_equal(coef(refit[[2]]$.model[[2]]$fit), coef(refit[[1]]$.model[[2]]$fit))

    # The nested functions
    nested <- tibble::tibble(id = c("a", "b"), data = list(po_data, po_data)) %>%
        tidyr::unnest(data) %>%
        dplyr::select(id, date, value) %>%
        extend_timeseries(id, date, .length_future = 14) %>%
        nest_timeseries(id, .length_future = 14) %>%
        split_nested_timeseries(.length_test = 14)
    wflw <- workflows::workflow() %>%
        workflows::add_model(snaive) %>%
        workflows::add_recipe(recipes::recipe(value ~ date, extract_nested_train_split(nested)))
    results <- lapply(c(FALSE, TRUE), function(p) {
        suppressMessages({
            fit   <- fc_nested_fit(nested, wflw, control = po_control(control_nested_fit, p))
            refit <- fc_nested_refit(fit, control = po_control(control_nested_refit, p))
            fcast <- fc_nested_forecast(refit, h = 14, control = po_control(control_nested_forecast, p))
        })
        list(extract_nested_test_forecast(fit)$.value, extract_nested_future_forecast(refit)$.value, fcast$.value)
    })
    expect_equal(results[[2]], results[[1]])
})

test_that("fc_fit_workflowset() workers use the options of the session", {
    skip_on_cran()
    skip_if_not_installed("doParallel")
    skip_if_not_installed("workflowsets")

    parallel_start(2)
    withr::defer(parallel_stop())
    po_local_options()

    lm_mod <- parsnip::linear_reg() %>% parsnip::set_engine("lm")
    set <- workflowsets::workflow_set(
        preproc = list(dummy = recipes::recipe(value ~ date + g, po_data) %>%
            recipes::step_dummy(g) %>% recipes::step_rm(date)),
        models  = list(lm = lm_mod)
    )
    coefs <- lapply(c(FALSE, TRUE), function(p) {
        # recipes deprecates options(contrasts) for step_dummy()
        table <- suppressWarnings(fc_fit_workflowset(set, po_data, control = po_control(control_fit_workflowset, p)))
        coef(workflows::extract_fit_engine(table$.model[[1]]))
    })
    expect_equal(coefs[[2]], coefs[[1]])
})

test_that("workers of a future plan use the options of the session", {
    skip_on_cran()
    skip_if_not_installed("doFuture")
    skip_if_not_installed("future")

    parallel_start(2, .method = "future")
    withr::defer(parallel_stop())
    po_local_options()

    fit    <- parsnip::fit(parsnip::linear_reg() %>% parsnip::set_engine("lm"), value ~ g, po_data[1:60, ])
    refits <- lapply(c(FALSE, TRUE), function(p) {
        fc_refit(fc_table(fit, fit), po_data, control = po_control(control_refit, p))$.model[[1]]
    })
    expect_equal(coef(refits[[2]]$fit), coef(refits[[1]]$fit))
})

test_that("workers find a contrasts function that only the session has", {
    skip_on_cran()
    skip_if_not_installed("doParallel")

    parallel_start(2)
    withr::defer(parallel_stop())
    rlang::local_bindings(po_contr = function(n, ...) stats::contr.sum(n) * 2, .env = globalenv())
    withr::local_options(contrasts = c("po_contr", "contr.poly"))

    fit    <- parsnip::fit(parsnip::linear_reg() %>% parsnip::set_engine("lm"), value ~ g, po_data[1:60, ])
    refits <- lapply(c(FALSE, TRUE), function(p) {
        fc_refit(fc_table(fit, fit), po_data, control = po_control(control_refit, p))$.model[[1]]
    })
    expect_equal(coef(refits[[2]]$fit), coef(refits[[1]]$fit))
})
