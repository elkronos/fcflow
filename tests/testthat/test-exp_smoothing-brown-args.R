# ---- BROWN ENGINE: ARGUMENTS OF EXP_SMOOTHING() ----
#
# exp_smoothing() arguments that contradict Brown's model (a season,
# multiplicative components, damping, a separate trend weight) abort through
# check_args() on every fitting path. parsnip would otherwise drop them
# without a message, because the brown engine registers only smooth_level.

brown_in_data <- function(n = 36, start = "2015-01-01", by = "month", seed = 3) {
    set.seed(seed)
    tibble::tibble(
        date  = seq(as.Date(start), by = by, length.out = n),
        value = 50 + 1.5 * seq_len(n) + stats::rnorm(n, sd = 2)
    )
}

brown_in_fit <- function(spec, data, path) {
    switch(path,
        fit     = fit(spec, value ~ date, data = data),
        fit_xy  = parsnip::fit_xy(spec, x = data[, "date"], y = data$value),
        formula_workflow = workflows::workflow() %>%
            workflows::add_model(spec) %>%
            workflows::add_formula(value ~ date) %>%
            fit(data),
        recipe_workflow = workflows::workflow() %>%
            workflows::add_model(spec) %>%
            workflows::add_recipe(recipes::recipe(value ~ date, data = data)) %>%
            fit(data)
    )
}

brown_in_alpha <- function(model_fit) {
    bridge <- if (inherits(model_fit, "workflow")) model_fit$fit$fit$fit else model_fit$fit
    bridge$models$model_1$alpha
}


# CONTRADICTING ARGUMENTS ----

test_that("exp_smoothing() arguments that contradict Brown's model abort on every fitting path", {

    data <- brown_in_data()

    contradicting <- list(
        list(seasonal_period = 12),
        list(seasonal_period = "1 year"),
        list(error = "multiplicative"),
        list(trend = "multiplicative"),
        list(trend = "none"),
        list(trend = "additive_damped"),
        list(season = "additive"),
        list(season = "multiplicative"),
        list(damping = "damped"),
        list(damping = 0.9),
        list(smooth_trend = 0.1),
        list(smooth_seasonal = 0.1)
    )

    for (args in contradicting) {
        spec <- rlang::exec(exp_smoothing, !!!args) %>% parsnip::set_engine("brown")
        for (path in c("fit", "fit_xy", "formula_workflow", "recipe_workflow")) {
            info <- paste(names(args), "=", deparse(args[[1]]), "through", path)
            expect_error(brown_in_fit(spec, data, path), class = "fc_brown_args", info = info)
        }
        expect_error(fit(spec, value ~ date, data = data), names(args), fixed = TRUE)
    }

    # All conflicts are listed at once
    spec <- exp_smoothing(season = "additive", smooth_trend = 0.2) %>% parsnip::set_engine("brown")
    err  <- tryCatch(fit(spec, value ~ date, data = data), error = function(e) e)
    expect_s3_class(err, "fc_brown_args")
    expect_match(conditionMessage(err), "season", fixed = TRUE)
    expect_match(conditionMessage(err), "smooth_trend", fixed = TRUE)
})

test_that("unset, 'auto' and arguments that describe Brown's model are accepted", {

    data <- brown_in_data()
    ref  <- exp_smoothing() %>% parsnip::set_engine("brown") %>% fit(value ~ date, data = data)

    consistent <- list(
        list(seasonal_period = "auto", error = "auto", trend = "auto", season = "auto", damping = "auto"),
        list(seasonal_period = "none"),
        list(seasonal_period = 1),
        list(error = "additive", trend = "additive", season = "none", damping = "none"),
        list(error = "Additive", trend = "ADDITIVE", season = "None"),
        list(damping = 1)
    )
    for (args in consistent) {
        spec <- rlang::exec(exp_smoothing, !!!args) %>% parsnip::set_engine("brown")
        info <- paste(names(args), collapse = ", ")
        for (path in c("fit", "fit_xy", "recipe_workflow")) {
            model_fit <- brown_in_fit(spec, data, path)
            expect_identical(brown_in_alpha(model_fit), ref$fit$models$model_1$alpha, info = paste(info, path))
        }
    }
})

test_that("the contradiction check leaves the other exp_smoothing() engines alone", {

    data <- brown_in_data(48)
    spec <- exp_smoothing(seasonal_period = 12, error = "additive", trend = "none", season = "additive") %>%
        parsnip::set_engine("ets")
    expect_s3_class(fit(spec, value ~ date, data = data)$fit, "ets_fit_impl")

    spec <- exp_smoothing(smooth_level = 0.2) %>% parsnip::set_engine("croston")
    expect_s3_class(fit(spec, value ~ date, data = data)$fit, "croston_fit_impl")
})


# ENGINE ARGUMENTS ----

test_that("engine arguments that brown does not use warn once on every fitting path", {

    data <- brown_in_data()
    ref  <- exp_smoothing() %>% parsnip::set_engine("brown", init = "first") %>% fit(value ~ date, data = data)
    spec <- exp_smoothing() %>% parsnip::set_engine("brown", init = "first", inti_k = 5, damped = TRUE)

    for (path in c("fit", "fit_xy", "recipe_workflow")) {
        warnings  <- list()
        model_fit <- withCallingHandlers(
            brown_in_fit(spec, data, path),
            warning = function(w) {
                warnings[[length(warnings) + 1]] <<- w
                invokeRestart("muffleWarning")
            }
        )
        expect_length(warnings, 1)
        expect_s3_class(warnings[[1]], "fc_unused_engine_args")
        expect_s3_class(warnings[[1]], "fc_unused_dots")
        expect_match(conditionMessage(warnings[[1]]), "`inti_k`", fixed = TRUE)
        expect_match(conditionMessage(warnings[[1]]), "`damped`", fixed = TRUE)
        # The arguments it uses still apply
        expect_identical(brown_in_alpha(model_fit), brown_in_alpha(ref), info = path)
    }

    # The engine arguments it takes do not warn
    spec <- exp_smoothing() %>%
        parsnip::set_engine("brown", period = 12, init = "regression", init_k = 4, lead = 2)
    for (path in c("fit", "fit_xy", "recipe_workflow")) {
        expect_no_warning(brown_in_fit(spec, data, path))
    }
})


# UNATTACHED PACKAGE ----

test_that("brown fits, predicts and checks its arguments when the package is loaded but not attached", {

    skip_on_cran()

    # The child process loads the installed package (see test-registry.R)
    libs <- .libPaths()
    skip_if_not(
        any(file.exists(file.path(libs, "fcflow", "DESCRIPTION"))),
        "the package is not installed in a library"
    )

    script <- withr::local_tempfile(fileext = ".R")
    writeLines(c(
        paste0(".libPaths(", paste(deparse(libs), collapse = ""), ")"),
        "suppressPackageStartupMessages(loadNamespace('fcflow'))",
        "stopifnot(!'package:fcflow' %in% search())",
        "data <- data.frame(",
        "    date  = seq(as.Date('2020-01-01'), by = 'month', length.out = 30),",
        "    value = 100 + 2 * seq_len(30) + sin(seq_len(30))",
        ")",
        "spec <- parsnip::set_engine(fcflow::exp_smoothing(), 'brown')",
        "fit  <- parsnip::fit(spec, value ~ date, data = data[1:26, ])",
        "pred <- predict(fit, data[27:30, ])",
        "stopifnot(nrow(pred) == 4, !anyNA(pred$.pred))",
        "bad <- parsnip::set_engine(fcflow::exp_smoothing(season = 'additive'), 'brown')",
        "err <- tryCatch(parsnip::fit(bad, value ~ date, data = data), error = function(e) e)",
        "stopifnot(inherits(err, 'fc_brown_args'))",
        "cat('brown ok\\n')"
    ), script)

    out <- suppressWarnings(system2(
        file.path(R.home("bin"), "Rscript"),
        c("--vanilla", shQuote(script)),
        stdout = TRUE, stderr = TRUE
    ))
    expect_true(any(out == "brown ok"), info = paste(out, collapse = "\n"))
})
