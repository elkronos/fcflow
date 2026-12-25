# Regression tests for defects found in a full review. Expected values come
# from hand calculations or from the engine packages, not from fcflow.

library(dplyr)

review_lags <- function(x) dplyr::mutate(x, l1 = dplyr::lag(value, 1), l12 = dplyr::lag(value, 12))

# A model that, like xgboost, predicts from missing lags without an error
review_na_tolerant <- function(data) {
    parsnip::decision_tree(mode = "regression", min_n = 5, cost_complexity = 0) %>%
        parsnip::set_engine("rpart") %>%
        parsnip::fit(value ~ l1 + l12, data)
}

# Recursion by hand: the lags of each step come from all rows known so far
review_hand_recursion <- function(model, history, h) {
    y <- history
    for (i in seq_len(h)) {
        n  <- length(y)
        at <- function(k) if (n - k + 1 >= 1) y[n - k + 1] else NA_real_
        y  <- c(y, predict(model, tibble::tibble(l1 = at(1), l12 = at(12)))$.pred)
    }
    utils::tail(y, h)
}

review_series <- function(n, seed, level = 100) {
    set.seed(seed)
    tibble::tibble(
        date  = seq(as.Date("2015-01-01"), by = "month", length.out = n + 24),
        value = c(level + 20 * sin(2 * pi * seq_len(n) / 12) + rnorm(n), rep(NA, 24))
    )
}

# RECURSION ----

test_that("recursion uses all known rows when train_tail is shorter than a lag", {
    skip_if_not_installed("rpart")

    all_rows <- review_lags(review_series(80, 5))
    model    <- review_na_tolerant(all_rows[1:80, ])
    # The first chunk is predicted from the lags in new_data, so they must
    # come from the same short history
    short    <- review_lags(all_rows[76:104, ])
    rec      <- recursive(model, review_lags, short[1:5, ])
    expect_equal(
        predict(rec, short[6:29, ])$.pred,
        review_hand_recursion(model, all_rows$value[76:80], 24)
    )
})

test_that("panel recursion keeps the history of ids with a short tail", {
    skip_if_not_installed("rpart")

    lag_panel <- function(x) x %>% group_by(id) %>% review_lags() %>% ungroup()
    long  <- review_series(80, 5) %>% mutate(id = "long")
    young <- review_series(5, 6, 60) %>% mutate(id = "young")
    panel <- lag_panel(bind_rows(long, young))
    model <- review_na_tolerant(filter(panel, !is.na(value)))
    future <- filter(panel, is.na(value))

    for (n_tail in c(24, 5)) {
        tail_rows <- panel_tail(filter(panel, !is.na(value)), id, n_tail)
        rec   <- recursive(model, lag_panel, tail_rows, id = "id")
        if (n_tail == 24) {
            expect_no_warning(preds <- future %>% mutate(.pred = predict(rec, future)$.pred))
        } else {
            # Five rows are all that id young has, but not id long
            expect_warning(
                preds <- future %>% mutate(.pred = predict(rec, future)$.pred),
                "for id long used missing lags"
            )
        }
        expect_equal(
            preds$.pred[preds$id == "young"],
            review_hand_recursion(model, young$value[1:5], 24)
        )
        if (n_tail == 24) {
            expect_equal(
                preds$.pred[preds$id == "long"],
                review_hand_recursion(model, long$value[1:80], 24)
            )
        }
    }
})

test_that("recursive workflows ignore columns that the recipe does not use", {
    set.seed(1)
    with_month <- function(x) {
        mutate(x, l1 = lag(value, 1), mo = factor(format(date, "%m"), ordered = TRUE))
    }
    data <- with_month(tibble::tibble(
        date  = seq(as.Date("2015-01-01"), by = "month", length.out = 60),
        value = c(100 + cumsum(rnorm(48)), rep(NA, 12))
    ))
    train <- data[2:48, ]
    lm_spec <- parsnip::linear_reg() %>% parsnip::set_engine("lm")
    wflw <- workflows::workflow(recipes::recipe(value ~ l1, train), lm_spec) %>% parsnip::fit(train)
    preds <- predict(recursive(wflw, with_month, utils::tail(train, 3)), data[49:60, ])$.pred

    b <- coef(stats::lm(value ~ l1, train))
    expected <- Reduce(function(y, i) b[[1]] + b[[2]] * y, 1:12, data$value[48], accumulate = TRUE)[-1]
    expect_equal(preds, expected)
})

test_that("recursive() checks id", {
    data  <- review_lags(review_series(40, 1))[1:40, ]
    model <- parsnip::linear_reg() %>% parsnip::set_engine("lm") %>% parsnip::fit(value ~ l1, data)
    expect_error(recursive(model, review_lags, data, id = "nope"), "not a column of `train_tail`")
    expect_error(recursive(model, review_lags, data, id = c("a", "b")), "quoted character string")
})

# OUTCOME SCALE ----

test_that("outcome steps with skip = TRUE that change the scale give a warning", {
    m750  <- timetk::m4_monthly %>% ungroup() %>% filter(id == "M750") %>% select(date, value)
    train <- m750[1:280, ]
    test  <- m750[281:306, ]
    fit_rec <- function(rec) {
        workflows::workflow(rec, parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>% parsnip::fit(train)
    }
    rec <- recipes::recipe(value ~ date, train)
    transforms <- list(
        recipes::step_log(rec, value, skip = TRUE),
        recipes::step_normalize(rec, value, skip = TRUE),
        recipes::step_mutate(rec, value = sqrt(value), skip = TRUE)
    )
    for (r in transforms) {
        tbl <- fc_table(fit_rec(r))
        expect_warning(fc_calibrate(tbl, test), class = "fc_outcome_step_skipped")
        expect_warning(fc_forecast(tbl, new_data = test, actual_data = m750), class = "fc_outcome_step_skipped")
        # No actual rows, no mixed scales
        expect_no_warning(fc_forecast(tbl, new_data = test))
    }
    kept <- list(
        recipes::step_log(rec, value, skip = FALSE),
        recipes::step_naomit(rec, value, skip = TRUE),
        recipes::step_normalize(rec, recipes::all_numeric_predictors(), skip = FALSE)
    )
    for (r in kept) expect_no_warning(fc_calibrate(fc_table(fit_rec(r)), test))
})

# INTERVALS BY ID ----

test_that("intervals by id name the ids without calibration rows and match ids of other types", {
    set.seed(3)
    panel <- tidyr::expand_grid(
        id = 1:3, date = seq(as.Date("2020-01-01"), by = "month", length.out = 24)
    ) %>% mutate(value = id * 10 + rnorm(n(), sd = id))
    model <- parsnip::linear_reg() %>% parsnip::set_engine("lm") %>% parsnip::fit(value ~ date, panel)

    some <- fc_table(model) %>% fc_calibrate(filter(panel, id != 3), id = "id")
    expect_warning(
        fc <- fc_forecast(some, new_data = panel, conf_by_id = TRUE),
        "intervals are NA for 'id': 3", class = "fc_id_not_calibrated"
    )
    expect_true(all(is.na(fc$.conf_lo[fc$id == 3])))
    expect_false(anyNA(fc$.conf_lo[fc$id != 3]))

    calib  <- fc_table(model) %>% fc_calibrate(panel, id = "id")
    as_int <- fc_forecast(calib, new_data = panel, conf_by_id = TRUE)
    as_chr <- fc_forecast(calib, new_data = mutate(panel, id = as.character(id)), conf_by_id = TRUE)
    expect_equal(as_chr$.conf_hi, as_int$.conf_hi)
})

test_that("calibration failures give their reasons", {
    d <- tibble::tibble(date = as.Date("2020-01-01") + 0:29, x = rnorm(30), value = rnorm(30))
    m <- parsnip::linear_reg() %>% parsnip::set_engine("lm") %>% parsnip::fit(value ~ x, d)
    expect_error(
        suppressMessages(utils::capture.output(fc_calibrate(fc_table(m), select(d, -x)))),
        "Model 1 .*object 'x' not found"
    )
})

# RESIDUAL TESTS ----

test_that("the Durbin-Watson statistic is not biased by missing residuals", {
    set.seed(1)
    x <- rnorm(200)
    e <- x - mean(x)
    expect_equal(durbin_watson_test(x), sum(diff(e)^2) / sum(e^2))

    with_na <- replicate(200, {
        x <- rnorm(200)
        x[sample(200, 60)] <- NA
        durbin_watson_test(x)
    })
    expect_equal(mean(with_na), 2, tolerance = 0.03)
})

test_that("fc_residuals_test() checks lag and fitdf", {
    res <- tibble::tibble(
        .model_id = 1L, .model_desc = "A", .type = "Test",
        .index = as.Date("2020-01-01") + 0:49, .actual = 0, .prediction = 0,
        .residuals = rnorm(50)
    )
    expect_error(fc_residuals_test(res, lag = 1, fitdf = 1), "must be larger than `fitdf`")
    expect_error(fc_residuals_test(res, lag = 0), "`lag` must be one whole number")
    expect_error(fc_residuals_test(res, lag = 1:2), "`lag` must be one whole number")
    expect_equal(
        fc_residuals_test(res, lag = 3, fitdf = 1)$ljung_box,
        stats::Box.test(res$.residuals, lag = 3, fitdf = 1, type = "Ljung-Box")$p.value
    )
})

test_that("fc_residuals() names an id column that clashes with its result", {
    d <- tibble::tibble(date = as.Date("2020-01-01") + 0:29, .type = "a", value = rnorm(30))
    m <- parsnip::linear_reg() %>% parsnip::set_engine("lm") %>% parsnip::fit(value ~ date, d)
    calib <- fc_table(m) %>% fc_calibrate(d, id = ".type")
    expect_error(fc_residuals(calib), "Rename it before calibrating")
})

# REFIT AND PARALLEL ----

test_that("fc_refit() warns when a ranger model loses its case weights", {
    skip_if_not_installed("ranger")
    d <- tibble::tibble(date = as.Date("2020-01-01") + 0:49, x = rnorm(50), value = rnorm(50))
    m <- parsnip::rand_forest("regression", trees = 5) %>%
        parsnip::set_engine("ranger", seed = 1) %>%
        parsnip::fit(value ~ x, d, case_weights = hardhat::importance_weights(1:50))
    expect_warning(fc_refit(fc_table(m), d), class = "fc_refit_drops_weights")
})

test_that("a model that fails to refit keeps its description", {
    d <- tibble::tibble(date = as.Date("2020-01-01") + 0:29, value = rnorm(30))
    m <- parsnip::linear_reg() %>% parsnip::set_engine("lm") %>% parsnip::fit(value ~ date, d)
    utils::capture.output(
        ret <- suppressMessages(suppressWarnings(fc_refit(fc_table(m), mutate(d, value = NA_real_))))
    )
    expect_equal(ret$.model_desc, "LM")
})

test_that("warnings of refits and workflow sets name the model, also from workers", {
    skip_if_quick()
    skip_if_not_installed("workflowsets")
    d <- tibble::tibble(date = as.Date("2020-01-01") + 0:29, x = c(-1, 1:29), value = rnorm(30))
    lm_spec <- parsnip::linear_reg() %>% parsnip::set_engine("lm")
    set <- workflowsets::workflow_set(
        list(plain = value ~ date, root = recipes::recipe(value ~ x, d) %>% recipes::step_sqrt(x)),
        list(lm = lm_spec)
    )
    warned <- function(expr) {
        msgs <- character()
        withCallingHandlers(expr, warning = function(w) {
            msgs <<- c(msgs, conditionMessage(w))
            invokeRestart("muffleWarning")
        })
        grep("NaN", msgs, value = TRUE)
    }
    withr::defer(parallel_stop())
    for (parallel in c(FALSE, TRUE)) {
        if (parallel) parallel_start(2)
        cores <- if (parallel) 2 else 1
        expect_match(
            warned(tbl <- fc_fit_workflowset(set, d, control = control_fit_workflowset(allow_par = parallel, cores = cores))),
            "^Model 2: "
        )
        expect_match(
            warned(fc_refit(tbl, d, control = control_refit(allow_par = parallel, cores = cores))),
            "^Model 2: "
        )
    }
})

test_that("a failed parallel_start() leaves no stopped workers registered", {
    skip_if_quick()
    withr::defer(parallel_stop())
    for (bad in list(list(type = "junk"), list(.packages = "notapkg"))) {
        parallel_start(2)
        expect_error(suppressWarnings(rlang::exec(parallel_start, 2, !!!bad)))
        expect_equal(foreach::getDoParWorkers(), 1)
        if (rlang::is_installed("future")) expect_equal(future::value(future::future(1 + 1)), 2)
    }
})

test_that("parallel_start() exports variables of the calling function", {
    skip_if_quick()
    withr::defer(parallel_stop())
    caller <- function() {
        review_local_value <- 3
        parallel_start(2, .export_vars = "review_local_value")
    }
    caller()
    `%dopar%` <- foreach::`%dopar%`
    out <- foreach::foreach(i = 1:2) %dopar% get("review_local_value")
    expect_equal(unlist(out), c(3, 3))
})

test_that("missing residuals at the ends do not change the Durbin-Watson statistic", {
    set.seed(1)
    x <- rnorm(30)
    e <- x - mean(x)
    by_hand <- sum(diff(e)^2) / sum(e^2)
    expect_equal(durbin_watson_test(c(rep(NA, 12), x, NA)), by_hand)
})

test_that("an unused column with missing values does not repeat the transform", {
    calls     <- 0
    transform <- function(x) {
        calls <<- calls + 1
        review_lags(x)
    }
    full  <- review_lags(review_series(60, 1))
    train <- full[13:60, ]
    model <- parsnip::fit(parsnip::set_engine(parsnip::linear_reg(), "lm"), value ~ l1 + l12, train)
    rec   <- recursive(model, transform, utils::tail(train, 12))
    plain <- predict(rec, full[61:72, ])
    n     <- calls
    noted <- predict(rec, dplyr::mutate(full[61:72, ], note = NA))
    expect_equal(calls, 2 * n)
    expect_equal(noted, plain)
})
