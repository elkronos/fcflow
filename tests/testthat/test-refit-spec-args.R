# fc_refit() keeps the argument values a model was trained with, also when the
# arguments came from variables that changed since

d_args <- timetk::m4_monthly %>%
    dplyr::filter(id == "M750") %>%
    dplyr::select(date, value)
train_args <- d_args[1:270, ]

quiet_args <- function(x) suppressMessages(suppressWarnings(x))

arima_fit_of <- function(model) {
    if (inherits(model, "workflow")) model <- workflows::extract_fit_parsnip(model)
    model$fit$models$model_1
}
ar_order <- function(model) arima_fit_of(model)$arma[1]

arima_wflw <- function(spec) {
    workflows::workflow() %>%
        workflows::add_recipe(recipes::recipe(value ~ date, train_args)) %>%
        workflows::add_model(spec)
}

refit_models <- function(..., data = d_args) {
    quiet_args(fc_refit(as_fc_table(list(...)), data))$.model
}

test_that("a refit keeps arguments from a loop variable (model_fit and workflow)", {
    fits <- list()
    for (p in 1:3) {
        spec <- arima_reg(
            non_seasonal_ar = p, non_seasonal_differences = 1, non_seasonal_ma = 0, seasonal_period = 12
        ) %>% parsnip::set_engine("arima")
        fits[[p]]     <- quiet_args(parsnip::fit(spec, value ~ date, train_args))
        fits[[p + 3]] <- quiet_args(parsnip::fit(arima_wflw(spec), train_args))
    }
    tbl   <- as_fc_table(fits)
    refit <- quiet_args(fc_refit(tbl, d_args))
    expect_equal(vapply(refit$.model, ar_order, numeric(1)), c(1, 2, 3, 1, 2, 3))
    expect_equal(vapply(refit$.model, function(m) length(arima_fit_of(m)$x), 1L), rep(nrow(d_args), 6))

    # A second refit, and a refit of saved models
    path <- withr::local_tempfile()
    saveRDS(refit, path)
    again <- quiet_args(fc_refit(readRDS(path), d_args))
    expect_equal(vapply(again$.model, ar_order, numeric(1)), c(1, 2, 3, 1, 2, 3))
})

test_that("a refit keeps engine arguments, NULL values and removed variables", {
    drift <- TRUE
    q     <- 2
    none  <- NULL
    fit <- arima_reg(non_seasonal_ar = q, non_seasonal_differences = 1) %>%
        parsnip::set_engine("arima", include.drift = drift, lambda = none) %>%
        parsnip::fit(value ~ date, train_args) %>%
        quiet_args()
    drift <- FALSE
    none  <- 0
    rm(q)
    refit <- arima_fit_of(refit_models(fit)[[1]])
    expect_named(stats::coef(refit), c("ar1", "ar2", "drift"))
    expect_null(refit$lambda)
})

test_that("calibration on resamples and nested refits keep the arguments", {
    skip_if_not_installed("rsample")

    p   <- 1
    wf  <- arima_wflw(
        arima_reg(non_seasonal_ar = p, non_seasonal_differences = 1) %>% parsnip::set_engine("arima")
    )
    fit <- quiet_args(parsnip::fit(wf, train_args))

    resamples <- timetk::time_series_cv(
        d_args, date_var = date, initial = 240, assess = 12, skip = 12, slice_limit = 2, cumulative = TRUE
    ) %>% quiet_args()
    before <- quiet_args(fc_calibrate(fc_table(fit), resamples))

    nested <- d_args %>%
        dplyr::mutate(id = "A") %>%
        extend_timeseries(.id_var = id, .date_var = date, .length_future = 12) %>%
        nest_timeseries(.id_var = id, .length_future = 12) %>%
        split_nested_timeseries(.length_test = 12) %>%
        quiet_args()
    nested_fit <- quiet_args(fc_nested_fit(nested, wf))

    p <- 3
    after <- quiet_args(fc_calibrate(fc_table(fit), resamples))
    expect_equal(after$.calibration_data, before$.calibration_data)

    nested_refit <- quiet_args(fc_nested_refit(nested_fit))
    expect_equal(ar_order(nested_refit$.model_tables[[1]]$.model[[1]]), 1)
})

test_that("a recursive model keeps its arguments", {
    skip_if_not_installed("glmnet")

    lags <- function(data) {
        dplyr::mutate(data, lag_1 = dplyr::lag(value, 1), lag_2 = dplyr::lag(value, 2))
    }
    train <- tidyr::drop_na(lags(train_args))
    pen <- 1
    mix <- 0.5
    fit <- parsnip::linear_reg(penalty = pen, mixture = mix) %>%
        parsnip::set_engine("glmnet") %>%
        parsnip::fit(value ~ lag_1 + lag_2, train) %>%
        recursive(transform = lags, train_tail = utils::tail(train, 2)) %>%
        quiet_args()
    pen <- 1000
    mix <- 1
    refit <- refit_models(fit, data = tidyr::drop_na(lags(d_args)))[[1]]
    expect_s3_class(refit, "recursive")
    expect_equal(rlang::eval_tidy(refit$spec$args$penalty), 1)
    expect_equal(refit$fit$call$alpha, 0.5)
})

test_that("data descriptors describe the refit data, with the variables of the fit", {
    k   <- 100
    fit <- window_reg(window_size = .obs() %/% k) %>%
        parsnip::set_engine("window_function", window_function = mean) %>%
        parsnip::fit(value ~ date, train_args) %>%
        quiet_args()
    k <- 10
    for (i in 1:2) {
        fit  <- refit_models(fit)[[1]]
        pred <- quiet_args(predict(fit, future_frame(d_args, .date_var = date, .length_out = 1)))
        expect_equal(pred$.pred, mean(utils::tail(d_args$value, 3)))
    }
})

test_that("specifications print as before, and tune() placeholders stay", {
    p    <- 2
    spec <- arima_reg(non_seasonal_ar = p, non_seasonal_ma = tune::tune()) %>% parsnip::set_engine("arima")
    out  <- parsnip::translate(spec)
    expect_output(print(out), "non_seasonal_ar = p", fixed = TRUE)
    expect_equal(rlang::eval_tidy(out$args$non_seasonal_ar), 2)
    expect_identical(out$args$non_seasonal_ma, spec$args$non_seasonal_ma)

    # Expressions print as they were written, and hold their value
    nm   <- list(a = 2)
    spec <- arima_reg(non_seasonal_ar = nm$a, seasonal_ar = if (p > 1) 1 else 0) %>%
        parsnip::set_engine("arima", lambda = stats::median(1:3))
    vals <- parsnip::translate(spec)
    printed <- paste(capture.output(print(vals)), collapse = " ")
    expect_match(printed, "p = nm$a", fixed = TRUE)
    expect_match(printed, "lambda = stats::median(1:3)", fixed = TRUE)
    expect_no_match(printed, "`", fixed = TRUE)
    nm <- list(a = 9)
    p  <- 0
    expect_equal(rlang::eval_tidy(vals$args$non_seasonal_ar), 2)
    expect_equal(rlang::eval_tidy(vals$args$seasonal_ar), 1)
    expect_equal(rlang::eval_tidy(vals$eng_args$lambda), 2)

    new <- update(out, non_seasonal_ar = 1)
    expect_equal(rlang::eval_tidy(new$args$non_seasonal_ar), 1)
})

test_that("a refit takes the arguments of other engines from the fitted model", {
    skip_if_not_installed("ranger")
    skip_if_not_installed("xgboost")

    d     <- dplyr::mutate(d_args, x = seq_along(value), z = x %% 12)
    train <- d[1:270, ]
    fits  <- list()
    # 3 columns, so mtry = 3 is all of them
    for (i in 3:2) {
        rf  <- parsnip::rand_forest("regression", mtry = i, trees = 10 * i, min_n = 7 * i) %>%
            parsnip::set_engine("ranger", max.depth = i, seed = 1)
        xgb <- parsnip::boost_tree("regression", trees = i, tree_depth = i, min_n = 7 * i, learn_rate = i / 10) %>%
            parsnip::set_engine("xgboost", lambda = i)
        wf  <- workflows::workflow() %>% workflows::add_formula(value ~ .) %>% workflows::add_model(xgb)
        fits <- c(fits, list(
            parsnip::fit(rf, value ~ ., train),
            parsnip::fit(xgb, value ~ ., train),
            parsnip::fit(wf, train)
        ))
    }
    refit <- do.call(refit_models, c(fits, list(data = d)))

    rf_args <- c("mtry", "num.trees", "min.node.size", "max.depth")
    for (k in c(1, 4)) expect_equal(refit[[k]]$fit[rf_args], fits[[k]]$fit[rf_args])

    xgb_call <- function(model) {
        if (inherits(model, "workflow")) model <- workflows::extract_fit_parsnip(model)
        call <- attr(model$fit, "call") %||% model$fit$call
        c(call$params[c("eta", "max_depth", "min_child_weight", "lambda")], call["nrounds"])
    }
    for (k in c(2, 3, 5, 6)) expect_equal(xgb_call(refit[[k]]), xgb_call(fits[[k]]))
})

test_that("an ordinary variable refits without warnings and a data limit is not kept", {
    skip_if_not_installed("ranger")
    n   <- 290
    fit <- parsnip::rand_forest("regression", min_n = n, trees = 5) %>%
        parsnip::set_engine("ranger", seed = 1) %>%
        parsnip::fit(value ~ date, train_args) %>%
        quiet_args()
    expect_equal(fit$fit$min.node.size, 270)
    expect_no_warning(refit <- fc_refit(fc_table(fit), d_args))
    expect_equal(refit$.model[[1]]$fit$min.node.size, 290)
})

test_that("models of a workflow set and of a nested fit keep any argument", {
    skip_if_not_installed("workflowsets")
    skip_if_not_installed("randomForest")

    # randomForest does not record min_n, but fcflow fits these models itself
    size <- 5
    spec <- parsnip::rand_forest("regression", min_n = size, trees = 3) %>% parsnip::set_engine("randomForest")
    set  <- workflowsets::workflow_set(list(f = value ~ date), list(rf = spec))
    tbl  <- quiet_args(fc_fit_workflowset(set, train_args))
    size <- 200
    args <- workflows::extract_spec_parsnip(quiet_args(fc_refit(tbl, d_args))$.model[[1]])$args
    expect_equal(rlang::eval_tidy(args$min_n), 5)
})

test_that("a refit takes min_n of rpart, the cost of kernlab and the mixture of glmnet from the fit", {
    skip_if_not_installed("rpart")
    skip_if_not_installed("kernlab")
    skip_if_not_installed("glmnet")

    d     <- dplyr::mutate(d_args, x = seq_along(value), z = x %% 12)
    v     <- 0.5
    n     <- 40
    specs <- list(
        parsnip::decision_tree("regression", min_n = n, cost_complexity = v) %>% parsnip::set_engine("rpart"),
        parsnip::svm_rbf("regression", cost = v) %>% parsnip::set_engine("kernlab"),
        parsnip::linear_reg(penalty = v, mixture = v) %>% parsnip::set_engine("glmnet")
    )
    fits <- lapply(specs, function(spec) {
        workflows::workflow() %>%
            workflows::add_formula(value ~ x + z) %>%
            workflows::add_model(spec) %>%
            parsnip::fit(d[1:270, ])
    })
    v <- 1
    n <- 80
    refit <- lapply(do.call(refit_models, c(fits, list(data = d))), workflows::extract_fit_parsnip)
    expect_equal(refit[[1]]$fit$control$minsplit, 40)
    expect_equal(refit[[1]]$fit$control$cp, 0.5)
    expect_equal(refit[[2]]$fit@param$C, 0.5)
    expect_equal(refit[[3]]$fit$call$alpha, 0.5)
    expect_equal(rlang::eval_tidy(refit[[3]]$spec$args$penalty), 0.5)
})

test_that("a refit of xgboost works with a `params` list, and with min_n above the row count", {
    skip_if_not_installed("xgboost")

    d     <- dplyr::mutate(d_args, x = seq_along(value), z = x %% 12)
    train <- d[1:120, ]
    n     <- 150
    more  <- list(lambda = 3, max_bin = 32)
    specs <- list(
        parsnip::boost_tree("regression", trees = 3) %>%
            parsnip::set_engine("xgboost", params = list(lambda = 3, max_bin = 32)),
        parsnip::boost_tree("regression", trees = 3, min_n = n) %>%
            parsnip::set_engine("xgboost", params = more)
    )
    fits <- lapply(specs, function(spec) list(
        parsnip::fit(spec, value ~ x + z, train),
        workflows::workflow() %>%
            workflows::add_formula(value ~ x + z) %>%
            workflows::add_model(spec) %>%
            parsnip::fit(train)
    )) %>% quiet_args() %>% purrr::flatten()

    params_of <- function(model) {
        if (inherits(model, "workflow")) model <- workflows::extract_fit_parsnip(model)
        (attr(model$fit, "call") %||% model$fit$call)$params
    }
    expect_equal(params_of(fits[[3]])$min_child_weight, 120)

    refit <- do.call(refit_models, c(fits, list(data = d)))
    for (i in 1:4) expect_equal(params_of(refit[[i]])[c("lambda", "max_bin")], more)
    for (i in 3:4) expect_equal(params_of(refit[[i]])$min_child_weight, 150)

    # A smaller value now cannot be the one that was limited
    n     <- 5
    refit <- do.call(refit_models, c(fits, list(data = d)))
    for (i in 3:4) expect_equal(params_of(refit[[i]])$min_child_weight, 120)
})

test_that("mtry above the number of predictors grows with the predictors of the refit", {
    skip_if_not_installed("ranger")
    skip_if_not_installed("randomForest")

    # The groups b and c start after the training data, so their dummy variables do too
    d <- dplyr::mutate(d_args, x = seq_along(value), group = factor(ifelse(x <= 270, "a", c("b", "c"))))
    m <- 2
    for (engine in c("ranger", "randomForest")) {
        fit <- workflows::workflow() %>%
            workflows::add_recipe(
                recipes::recipe(value ~ x + group, d) %>%
                    recipes::step_dummy(group) %>%
                    recipes::step_zv(recipes::all_predictors())
            ) %>%
            workflows::add_model(
                parsnip::rand_forest("regression", mtry = m, trees = 5) %>% parsnip::set_engine(engine)
            ) %>%
            parsnip::fit(d[1:270, ]) %>%
            quiet_args()
        expect_equal(workflows::extract_fit_engine(fit)$mtry, 1)
        refit <- refit_models(fit, data = d)[[1]]
        expect_equal(workflows::extract_fit_engine(refit)$mtry, 2)
    }
})

test_that("a data descriptor inside a function describes the data of each fit", {
    skip_if_not_installed("ranger")
    skip_if_not_installed("glmnet")

    d     <- dplyr::mutate(d_args, x = seq_along(value), z = x %% 12)
    size  <- function(n = .obs()) n %/% 10
    leaf  <- function() max(5, size())
    rf    <- parsnip::rand_forest("regression", min_n = leaf(), trees = 5) %>%
        parsnip::set_engine("ranger", seed = 1)
    form  <- workflows::workflow() %>% workflows::add_formula(value ~ x + z)
    win   <- window_reg(window_size = leaf()) %>%
        parsnip::set_engine("window_function", window_function = mean)
    glm   <- parsnip::linear_reg(penalty = .obs() / 10) %>% parsnip::set_engine("glmnet")
    fits  <- quiet_args(list(
        parsnip::fit(rf, value ~ x + z, d[1:200, ]),
        parsnip::fit(workflows::add_model(form, rf), d[1:200, ]),
        parsnip::fit(win, value ~ date, d[1:200, ]),
        parsnip::fit(workflows::add_model(form, glm), d[1:200, ])
    ))
    expect_equal(fits[[1]]$fit$min.node.size, 20)
    refit <- refit_models(fits[[1]], fits[[2]], fits[[3]], fits[[4]], data = d)
    expect_equal(refit[[1]]$fit$min.node.size, 30)
    expect_equal(workflows::extract_fit_engine(refit[[2]])$min.node.size, 30)
    pred <- quiet_args(predict(refit[[3]], future_frame(d, .date_var = date, .length_out = 1)))
    expect_equal(pred$.pred, mean(utils::tail(d$value, 30)))
    expect_equal(rlang::eval_tidy(workflows::extract_fit_parsnip(refit[[4]])$spec$args$penalty), 30.6)

    # Each series of a nested fit has its own number of rows, also when the
    # workflow was trained before
    nested <- dplyr::bind_rows(dplyr::mutate(d, id = "A"), dplyr::mutate(d[1:80, ], id = "B")) %>%
        extend_timeseries(.id_var = id, .date_var = date, .length_future = 12) %>%
        nest_timeseries(.id_var = id, .length_future = 12) %>%
        split_nested_timeseries(.length_test = 12) %>%
        quiet_args()
    nested_fit <- quiet_args(fc_nested_fit(nested, fits[[2]]))
    sizes <- purrr::map_dbl(nested_fit$.model_tables, function(tbl) {
        workflows::extract_fit_engine(tbl$.model[[1]])$min.node.size
    })
    expect_equal(sizes, c(29, 6))
})

test_that("a helper without a descriptor is pinned, also with a lambda that uses .x", {
    p    <- 1
    pick <- function() purrr::map_dbl(c(1, 2, 3), ~ .x)[p]
    fit  <- arima_reg(non_seasonal_ar = pick(), non_seasonal_differences = 1) %>%
        parsnip::set_engine("arima") %>%
        parsnip::fit(value ~ date, train_args) %>%
        quiet_args()
    p <- 3
    expect_equal(ar_order(refit_models(fit)[[1]]), 1)
})

test_that("engine arguments with one value per row follow the refit data", {
    skip_if_not_installed("ranger")

    d     <- dplyr::mutate(d_args, x = seq_along(value), z = x %% 12)
    w     <- rep(c(1, 0), c(100, 170))
    rf    <- parsnip::rand_forest("regression", trees = 5) %>%
        parsnip::set_engine("ranger", case.weights = w, seed = 1, keep.inbag = TRUE)
    lm    <- parsnip::linear_reg() %>% parsnip::set_engine("lm", offset = w)
    nn    <- nnetar_reg(non_seasonal_ar = 1, hidden_units = 1, num_networks = 1) %>%
        parsnip::set_engine("nnetar", subset = w == 1)
    form  <- workflows::workflow() %>% workflows::add_formula(value ~ x + z)
    fits  <- quiet_args(list(
        parsnip::fit(rf, value ~ x + z, d[1:270, ]),
        parsnip::fit(workflows::add_model(form, rf), d[1:270, ]),
        parsnip::fit(lm, value ~ x + z, d[1:270, ]),
        parsnip::fit(nn, value ~ date, d[1:270, ])
    ))
    in_bag <- function(model) {
        if (inherits(model, "workflow")) model <- workflows::extract_fit_parsnip(model)
        which(Reduce(`+`, model$fit$inbag.counts) > 0)
    }
    used <- function(model, arg) rlang::eval_tidy(model$spec$eng_args[[arg]])

    # Other values of the same length: the refit keeps those of the training
    w <- rev(w)
    expect_warning(refit <- fc_refit(as_fc_table(fits[1:2]), d[1:270, ]), "one value per training row")
    for (i in 1:2) expect_true(all(in_bag(refit$.model[[i]]) <= 100))

    # Other values of another length, but the data has the same rows
    w <- rep(1, 306)
    expect_warning(refit <- fc_refit(as_fc_table(fits[1:2]), d[1:270, ]), "one value per training row")
    for (i in 1:2) expect_true(all(in_bag(refit$.model[[i]]) <= 100))

    # Updated to the rows of the refit data
    w     <- rep(c(0, 1), c(270, 36))
    refit <- do.call(refit_models, c(fits, list(data = d)))
    for (i in 1:2) expect_true(all(in_bag(refit[[i]]) > 270))
    expect_equal(used(refit[[3]], "offset"), w)
    expect_equal(used(refit[[4]], "subset"), w == 1)
})

test_that("parallel refits and fits use the same values as sequential ones", {
    skip_if_not_installed("ranger")
    skip_if_not_installed("randomForest")
    skip_if_not_installed("workflowsets")

    # Workers do not have the variables of the global environment
    spec <- rlang::eval_bare(quote({
        fc_test_min_n <- 250
        parsnip::rand_forest("regression", min_n = fc_test_min_n, trees = 5)
    }), globalenv())
    withr::defer(suppressWarnings(rm("fc_test_min_n", envir = globalenv())))
    ranger <- parsnip::set_engine(spec, "ranger", seed = 1)
    forest <- parsnip::set_engine(spec, "randomForest")
    wf     <- workflows::workflow() %>% workflows::add_formula(value ~ date) %>% workflows::add_model(forest)
    tbl    <- as_fc_table(quiet_args(list(
        parsnip::fit(ranger, value ~ date, d_args[1:200, ]),
        parsnip::fit(forest, value ~ date, d_args[1:200, ]),
        parsnip::fit(wf, d_args[1:200, ])
    )))
    set    <- workflowsets::workflow_set(list(f = value ~ date), list(rf = forest))
    nested <- dplyr::mutate(d_args, id = "A") %>%
        extend_timeseries(.id_var = id, .date_var = date, .length_future = 12) %>%
        nest_timeseries(.id_var = id, .length_future = 12) %>%
        split_nested_timeseries(.length_test = 12) %>%
        quiet_args()

    parallel_start(2)
    withr::defer(parallel_stop())
    refit      <- quiet_args(fc_refit(tbl, d_args, control = control_refit(allow_par = TRUE, cores = 2)))
    set_fit    <- quiet_args(fc_fit_workflowset(
        set, d_args, control = control_fit_workflowset(allow_par = TRUE, cores = 2)
    ))
    nested_fit <- quiet_args(fc_nested_fit(
        nested, wf, control = control_nested_fit(allow_par = TRUE, cores = 2)
    ))
    nested_refit <- quiet_args(fc_nested_refit(
        nested_fit, control = control_nested_refit(allow_par = TRUE, cores = 2)
    ))

    expect_equal(refit$.model[[1]]$fit$min.node.size, 250)
    min_n <- function(model) {
        if (inherits(model, "workflow")) model <- workflows::extract_spec_parsnip(model) else model <- model$spec
        rlang::eval_tidy(model$args$min_n)
    }
    models <- c(
        refit$.model, set_fit$.model, nested_fit$.model_tables[[1]]$.model, nested_refit$.model_tables[[1]]$.model
    )
    expect_equal(vapply(models, function(model) if (is.null(model)) NA else min_n(model), numeric(1)), rep(250, 6))
})

test_that("a model trained with an earlier version refits with the current values", {
    p    <- 1
    spec <- arima_reg(non_seasonal_ar = p, non_seasonal_differences = 1) %>% parsnip::set_engine("arima")
    fit  <- quiet_args(parsnip::fit(spec, value ~ date, train_args))
    wf   <- quiet_args(parsnip::fit(arima_wflw(spec), train_args))
    # Such a model holds the variable, not its value
    fit$spec$args         <- spec$args
    wf$fit$fit$spec$args  <- spec$args
    p <- 2
    refit <- refit_models(fit, wf)
    expect_equal(vapply(refit, ar_order, numeric(1)), c(2, 2))
})

test_that("a removed variable that has the name of a function does not replace row values", {
    skip_if_not_installed("ranger")

    d       <- dplyr::mutate(d_args, x = seq_along(value), z = x %% 12)
    weights <- rep(c(1, 0), c(100, 170))
    fit     <- parsnip::rand_forest("regression", trees = 5) %>%
        parsnip::set_engine("ranger", case.weights = weights, seed = 1, keep.inbag = TRUE) %>%
        parsnip::fit(value ~ x + z, d[1:270, ])
    rm(weights)
    refit   <- refit_models(fit, data = d[1:270, ])[[1]]
    expect_true(all(which(Reduce(`+`, refit$fit$inbag.counts) > 0) <= 100))
    expect_equal(rlang::eval_tidy(refit$spec$eng_args$case.weights), rep(c(1, 0), c(100, 170)))
})
