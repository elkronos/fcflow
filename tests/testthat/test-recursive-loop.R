# RECURSIVE LOOP: THE PREDICTION FUNCTION SEAM ----
# recursive_predict_loop() is internal. Post-processed workflows, recursive
# ensembles and direct multi-step models pass their own prediction function
# to it. These tests call it with custom prediction functions and check what
# the function receives and that its values feed the later lags.

loop_series <- function(n = 30) {
    tibble::tibble(date = as.Date("2020-01-01") + 0:(n - 1), value = as.numeric(1:n))
}

loop_lags <- function(lags) {
    function(data) {
        timetk::tk_augment_lags(data, value, .lags = lags)
    }
}

loop_panel_lags <- function(lags) {
    function(data) {
        data %>%
            dplyr::group_by(id) %>%
            timetk::tk_augment_lags(value, .lags = lags) %>%
            dplyr::ungroup()
    }
}

loop_panel <- function(n = 30) {
    dplyr::bind_rows(
        loop_series(n) %>% dplyr::mutate(id = "A"),
        loop_series(n) %>% dplyr::mutate(id = "B", value = value + 100),
        loop_series(n) %>% dplyr::mutate(id = "C", value = value + 200)
    ) %>%
        dplyr::select(id, dplyr::everything())
}

# Lagged data split into training rows (dates up to day 20) and the next
# n_new rows with the outcome set to NA, as in a forecast
loop_split <- function(full, n_new) {
    train <- full %>%
        dplyr::filter(date <= as.Date("2020-01-20")) %>%
        tidyr::drop_na()
    new <- full %>%
        dplyr::filter(date > as.Date("2020-01-20")) %>%
        dplyr::group_by(dplyr::across(dplyr::any_of("id"))) %>%
        dplyr::slice_head(n = n_new) %>%
        dplyr::ungroup() %>%
        dplyr::mutate(value = NA_real_)
    list(train = train, new = new)
}

# A prediction function that records each call
loop_recorder <- function(fun) {
    calls <- list()
    list(
        pred_fun = function(data, horizon) {
            calls[[length(calls) + 1]] <<- list(data = data, horizon = horizon)
            fun(data, horizon)
        },
        calls = function() calls
    )
}

test_that("a custom prediction function drives a single-series recursion", {

    parts <- loop_split(loop_lags(1:2)(loop_series()), n_new = 5)

    model <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        fit(value ~ value_lag2, data = parts$train) %>%
        recursive(transform = loop_lags(1:2), train_tail = tail(parts$train, 4), chunk_size = 2)

    # The default prediction function gives what predict() gives
    default_fun <- recursive_model_pred_fun(model)
    expect_identical(
        recursive_predict_fit(model, parts$new, pred_fun = default_fun),
        predict(model, parts$new)
    )
    expect_equal(predict(model, parts$new)$.pred, 21:25)

    # A function that doubles the second lag. Rows 1 and 2 use the lags in
    # new_data (19 and 20); later rows read the earlier doubled values.
    rec <- loop_recorder(function(data, horizon) data$value_lag2 * 2)
    expect_no_warning(
        preds <- recursive_predict_fit(model, parts$new, pred_fun = rec$pred_fun)
    )
    expect_equal(preds$.pred, c(38, 40, 76, 80, 152))

    calls <- rec$calls()
    expect_length(calls, 3)
    expect_equal(lapply(calls, `[[`, "horizon"), list(1:2, 3:4, 5L))
    expect_equal(calls[[2]]$data$value_lag2, c(38, 40))
    expect_equal(calls[[3]]$data$value_lag2, 76)
    # Every chunk has the columns of new_data
    for (call in calls) {
        expect_identical(names(call$data), names(parts$new))
    }

    # A data frame with a .pred column works as well
    expect_equal(
        recursive_predict_fit(
            model, parts$new,
            pred_fun = function(data, horizon) tibble::tibble(.pred = data$value_lag2 * 2)
        )$.pred,
        c(38, 40, 76, 80, 152)
    )
})

test_that("a post-processing prediction function adjusts the values that later lags read", {

    parts <- loop_split(loop_lags(1)(loop_series()), n_new = 4)

    model_fit <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        fit(value ~ value_lag1, data = parts$train) %>%
        recursive(transform = loop_lags(1), train_tail = tail(parts$train, 3))

    wflw <- workflows::workflow() %>%
        workflows::add_recipe(recipes::recipe(value ~ value_lag1, parts$train)) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        fit(parts$train) %>%
        recursive(transform = loop_lags(1), train_tail = tail(parts$train, 3))

    # The model predicts the last value plus 1. The adjustment adds 0.5 to
    # every prediction, so each step adds 1.5.
    shift <- function(fit) {
        function(data, horizon) {
            parsnip::predict.model_fit(fit, new_data = data)$.pred + 0.5
        }
    }

    expect_equal(
        recursive_predict_fit(model_fit, parts$new, pred_fun = shift(model_fit))$.pred,
        20 + 1.5 * (1:4)
    )

    # Workflows predict from the forged predictors with the parsnip fit
    fit    <- wflw$fit$fit
    forged <- hardhat::forge(parts$new, workflows::extract_mold(wflw)$blueprint)$predictors
    expect_equal(
        recursive_predict_fit(fit, forged, pred_fun = shift(fit), .check_order = FALSE)$.pred,
        20 + 1.5 * (1:4)
    )
})

test_that("the loop combines several models without a model object, as an ensemble does", {

    noisy <- loop_series() %>%
        dplyr::mutate(value = value + rep(c(0.3, -0.2, 0.1), length.out = dplyr::n()))
    parts <- loop_split(loop_lags(1)(noisy), n_new = 6)

    spec <- parsnip::linear_reg() %>% parsnip::set_engine("lm")
    fit_a <- fit(spec, value ~ value_lag1, data = parts$train)
    fit_b <- fit(spec, value ~ value_lag1 + date, data = parts$train)

    mean_fun <- function(data, horizon) {
        (parsnip::predict.model_fit(fit_a, data)$.pred + parsnip::predict.model_fit(fit_b, data)$.pred) / 2
    }

    preds <- recursive_predict_loop(
        new_data   = parts$new,
        pred_fun   = mean_fun,
        transform  = .prepare_transform(loop_lags(1)),
        train_tail = tail(parts$train, 2),
        y_var      = "value",
        chunk_size = 1L
    )

    # Hand recursion: each step averages both models at the last prediction
    expected <- numeric(6)
    last     <- utils::tail(parts$train$value, 1)
    for (k in 1:6) {
        row <- tibble::tibble(value_lag1 = last, date = parts$new$date[k])
        expected[k] <- (stats::predict(fit_a$fit, row) + stats::predict(fit_b$fit, row)) / 2
        last <- expected[k]
    }

    expect_equal(preds$.pred, unname(expected))
})

test_that("panel chunks reach the prediction function by id and land on their rows", {

    parts <- loop_split(loop_panel_lags(1)(loop_panel()), n_new = 4)

    model <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        fit(value ~ value_lag1, data = parts$train) %>%
        recursive(
            id = "id", transform = loop_panel_lags(1),
            train_tail = panel_tail(parts$train, id, 2), chunk_size = 1
        )

    # Ids interleaved, each id in date order
    shuffled <- parts$new %>% dplyr::arrange(date, dplyr::desc(id))

    expect_identical(
        recursive_predict_fit(model, shuffled, pred_fun = recursive_model_pred_fun(model), panel = TRUE),
        predict(model, shuffled)
    )

    # Doubling: each id continues from its own last value (20, 120, 220)
    rec <- loop_recorder(function(data, horizon) data$value_lag1 * 2)
    preds <- recursive_predict_fit(model, shuffled, pred_fun = rec$pred_fun, panel = TRUE)

    start    <- c(A = 20, B = 120, C = 220)[shuffled$id]
    position <- as.integer(shuffled$date - as.Date("2020-01-20"))
    expect_equal(preds$.pred, unname(start * 2^position))

    calls <- rec$calls()
    expect_length(calls, 4)
    for (k in seq_along(calls)) {
        # One row per id, ordered by id, at position k of its series
        expect_equal(calls[[k]]$data$id, c("A", "B", "C"))
        expect_equal(calls[[k]]$horizon, rep(k, 3))
        expect_false("rowid.." %in% names(calls[[k]]$data))
    }
    expect_equal(calls[[3]]$data$value_lag1, c(20, 120, 220) * 4)

    # The horizon alone, as a direct multi-step model would use it
    by_horizon <- recursive_predict_fit(
        model, shuffled, pred_fun = function(data, horizon) horizon * 10, panel = TRUE
    )
    expect_equal(by_horizon$.pred, position * 10)

    # Without the id column when the model does not use it
    rec_no_id <- loop_recorder(function(data, horizon) data$value_lag1 + 1)
    preds_no_id <- recursive_predict_loop(
        new_data   = shuffled,
        pred_fun   = rec_no_id$pred_fun,
        transform  = model$spec$transform,
        train_tail = model$spec$train_tail,
        y_var      = "value",
        chunk_size = 1L,
        id         = "id",
        remove_id  = TRUE
    )
    expect_equal(preds_no_id$.pred, unname(start + position))
    expect_false("id" %in% names(rec_no_id$calls()[[1]]$data))
    expect_equal(rec_no_id$calls()[[2]]$horizon, rep(2L, 3))
})

test_that("the loop checks what the prediction function returns", {

    parts <- loop_split(loop_lags(1)(loop_series()), n_new = 4)

    model <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        fit(value ~ value_lag1, data = parts$train) %>%
        recursive(transform = loop_lags(1), train_tail = tail(parts$train, 3), chunk_size = 2)

    expect_error(
        recursive_predict_fit(model, parts$new, pred_fun = function(data, horizon) 1:3),
        "returned 3 values for 2 rows"
    )
    expect_error(
        recursive_predict_fit(model, parts$new, pred_fun = function(data, horizon) c("a", "b")),
        "returned 2 <character> values for 2 rows"
    )
    expect_error(
        recursive_predict_fit(model, parts$new, pred_fun = function(data, horizon) tibble::tibble(x = 1:2)),
        "numeric `.pred` column"
    )

    # Missing values after the first chunk give the usual warning
    expect_warning(
        preds <- recursive_predict_fit(
            model, parts$new,
            pred_fun = function(data, horizon) ifelse(horizon > 2, NA, data$value_lag1 + 1)
        ),
        "2 recursive predictions are NA after the first chunk"
    )
    expect_equal(preds$.pred, c(21, 22, NA, NA))

    # No rows: no call
    expect_identical(
        recursive_predict_fit(model, parts$new[0, ], pred_fun = function(data, horizon) stop("called")),
        tibble::tibble(.pred = numeric(0))
    )
})

test_that("warnings of the first chunk come before an error from combining train_tail and new_data", {

    # Conditions in the order they are signalled
    signalled <- function(expr) {
        conds <- character()
        tryCatch(
            withCallingHandlers(
                expr,
                warning = function(w) {
                    conds <<- c(conds, paste("warning:", conditionMessage(w)))
                    invokeRestart("muffleWarning")
                }
            ),
            error = function(e) conds <<- c(conds, "error")
        )
        conds
    }

    warn_fun <- function(data, horizon) {
        warning("first chunk warning")
        data$value_lag1 + 1
    }

    # Single series: a character date in new_data cannot be combined with
    # the dates of train_tail. The first chunk is predicted before that.
    parts <- loop_split(loop_lags(1)(loop_series()), n_new = 4)
    model <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        fit(value ~ value_lag1, data = parts$train) %>%
        recursive(transform = loop_lags(1), train_tail = tail(parts$train, 3), chunk_size = 1)

    bad_new <- parts$new %>% dplyr::mutate(date = as.character(date))
    expect_equal(
        signalled(recursive_predict_fit(model, bad_new, pred_fun = warn_fun)),
        c("warning: first chunk warning", "error")
    )
    # One chunk only: train_tail and new_data are still combined
    expect_equal(
        signalled(recursive_predict_fit(model, bad_new[1, ], pred_fun = warn_fun)),
        c("warning: first chunk warning", "error")
    )

    # Panel data
    panel_parts <- loop_split(loop_panel_lags(1)(loop_panel()), n_new = 3)
    panel_model <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        fit(value ~ value_lag1, data = panel_parts$train) %>%
        recursive(
            id = "id", transform = loop_panel_lags(1),
            train_tail = panel_tail(panel_parts$train, id, 2), chunk_size = 1
        )

    bad_panel <- panel_parts$new %>% dplyr::mutate(date = as.character(date))
    expect_equal(
        signalled(recursive_predict_fit(panel_model, bad_panel, pred_fun = warn_fun, panel = TRUE)),
        c("warning: first chunk warning", "error")
    )

    # Without the clash every chunk is predicted
    expect_equal(
        signalled(recursive_predict_fit(model, parts$new, pred_fun = warn_fun)),
        rep("warning: first chunk warning", 4)
    )
    expect_equal(
        suppressWarnings(recursive_predict_fit(model, parts$new, pred_fun = warn_fun))$.pred,
        21:24
    )
})

test_that("the loop needs a prepared transform function", {

    parts <- loop_split(loop_lags(1)(loop_series()), n_new = 4)
    fit   <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        fit(value ~ value_lag1, data = parts$train)
    pred_fun <- recursive_model_pred_fun(fit)

    run_loop <- function(transform, train_tail, ...) {
        recursive_predict_loop(
            new_data   = parts$new,
            pred_fun   = pred_fun,
            transform  = transform,
            train_tail = train_tail,
            y_var      = "value",
            chunk_size = 1L,
            ...
        )
    }

    # Without the check, a value that is not a function made R call
    # base::transform(), which returns the window unchanged
    for (bad in list(NULL, "lags", recipes::recipe(value ~ ., parts$train))) {
        expect_error(run_loop(bad, tail(parts$train, 3)), "`transform` must be the function")
        # With an empty train_tail the loop returned values without any warning
        expect_error(run_loop(bad, parts$train[0, ]), "`transform` must be the function")
    }

    panel_parts <- loop_split(loop_panel_lags(1)(loop_panel()), n_new = 3)
    expect_error(
        recursive_predict_loop(
            new_data   = panel_parts$new,
            pred_fun   = function(data, horizon) data$value_lag1 + 1,
            transform  = NULL,
            train_tail = panel_tail(panel_parts$train, id, 2),
            y_var      = "value",
            chunk_size = 1L,
            id         = "id"
        ),
        "`transform` must be the function"
    )

    # The prepared transform works
    expect_equal(run_loop(.prepare_transform(loop_lags(1)), tail(parts$train, 3))$.pred, 21:24)
})

test_that("each chunk's predictions are written into the outcome once", {

    # A factor outcome makes the writes countable: base R warns once for each
    # assignment of values that are not levels of the factor. With one write
    # per chunk there is one warning per chunk.
    count_warnings <- function(expr) {
        n <- 0L
        value <- withCallingHandlers(
            expr,
            warning = function(w) {
                n <<- n + 1L
                invokeRestart("muffleWarning")
            }
        )
        list(n = n, value = value)
    }
    factor_outcome <- function(data) dplyr::mutate(data, value = factor(value))
    by_horizon     <- function(data, horizon) as.numeric(horizon)

    panel_parts <- loop_split(loop_panel_lags(1)(loop_panel()), n_new = 6)
    panel_tail_f <- factor_outcome(panel_tail(panel_parts$train, id, 2))
    panel_new_f  <- factor_outcome(panel_parts$new)

    parts  <- loop_split(loop_lags(1)(loop_series()), n_new = 6)
    tail_f <- factor_outcome(tail(parts$train, 2))
    new_f  <- as.data.frame(factor_outcome(parts$new))

    for (chunk_size in c(1L, 3L)) {
        n_chunks <- 6L / chunk_size

        panel <- count_warnings(recursive_predict_loop(
            new_data   = panel_new_f,
            pred_fun   = by_horizon,
            transform  = .prepare_panel_transform(function(data) data),
            train_tail = panel_tail_f,
            y_var      = "value",
            chunk_size = chunk_size,
            id         = "id"
        ))
        expect_equal(panel$n, n_chunks)
        expect_equal(panel$value$.pred, rep(1:6, 3))

        single <- count_warnings(recursive_predict_loop(
            new_data   = new_f,
            pred_fun   = by_horizon,
            transform  = .prepare_transform(function(data) data),
            train_tail = tail_f,
            y_var      = "value",
            chunk_size = chunk_size
        ))
        expect_equal(single$n, n_chunks)
        expect_equal(single$value$.pred, 1:6)
    }
})

test_that("rows that a panel transform drops are NA and give the NA warning", {

    # The transform drops rows whose lag is NA. With chunk_size 3 and a lag
    # of 1, the second and third rows of a chunk read rows of the same chunk
    # that have no prediction yet, so the transform drops them.
    drop_lag_na <- function(data) {
        loop_panel_lags(1)(data) %>%
            tidyr::drop_na(value_lag1)
    }

    parts <- loop_split(loop_panel_lags(1)(loop_panel()), n_new = 6)

    fit_panel <- function(chunk_size) {
        parsnip::linear_reg() %>%
            parsnip::set_engine("lm") %>%
            fit(value ~ value_lag1, data = parts$train) %>%
            recursive(
                id = "id", transform = drop_lag_na,
                train_tail = panel_tail(parts$train, id, 2), chunk_size = chunk_size
            )
    }

    start <- c(A = 20, B = 120, C = 220)[parts$new$id]
    step  <- rep(1:6, 3)

    # With chunk_size 1 every lag has a value
    expect_no_warning(preds_1 <- predict(fit_panel(1), parts$new))
    expect_equal(preds_1$.pred, unname(start + step))

    # Chunk 1 (rows 1 to 3) uses the lags in new_data; chunk 2 keeps only
    # row 4. Rows 5 and 6 of each id have no prediction. They were 0 without
    # any warning.
    expect_warning(
        preds_3 <- predict(fit_panel(3), parts$new),
        "6 recursive predictions are NA after the first chunk"
    )
    expected <- start + step
    expected[step %in% 5:6] <- NA
    expect_equal(preds_3$.pred, unname(expected))

    # A single series with the same transform aborts on the row count
    single_parts <- loop_split(loop_lags(1)(loop_series()), n_new = 6)
    single <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        fit(value ~ value_lag1, data = single_parts$train) %>%
        recursive(
            transform = function(data) tidyr::drop_na(loop_lags(1)(data), value_lag1),
            train_tail = tail(single_parts$train, 2), chunk_size = 3
        )
    expect_error(predict(single, single_parts$new), "returned 2 values for 3 rows")
})

test_that("a single-series step that keeps one row aborts, and zero forged rows give zero predictions", {

    parts <- loop_split(loop_lags(1)(loop_series()), n_new = 6)
    lm_spec <- parsnip::linear_reg() %>% parsnip::set_engine("lm")

    # With a one-row train_tail and chunk_size 3, the transform keeps only
    # the first row of each later chunk. The loop used to repeat that one
    # prediction for every row of the chunk, without a warning.
    model <- lm_spec %>%
        fit(value ~ value_lag1, data = parts$train) %>%
        recursive(
            transform = function(data) tidyr::drop_na(loop_lags(1)(data), value_lag1),
            train_tail = tail(parts$train, 1), chunk_size = 3
        )
    expect_error(predict(model, parts$new), "returned 1 value for 3 rows")

    # A recipe that removes every row of new_data leaves no rows to predict.
    # predict() returns zero rows, as fc_forecast() does, instead of an
    # internal "subscript out of bounds" error.
    wflw <- workflows::workflow() %>%
        workflows::add_recipe(
            recipes::recipe(value ~ value_lag1, data = parts$train) %>%
                recipes::step_naomit(value_lag1, skip = FALSE)
        ) %>%
        workflows::add_model(lm_spec) %>%
        fit(parts$train) %>%
        recursive(transform = loop_lags(1), train_tail = tail(parts$train, 1))

    no_lags <- parts$new %>% dplyr::mutate(value_lag1 = NA_real_)
    expect_identical(predict(wflw, no_lags), tibble::tibble(.pred = numeric(0)))
})
