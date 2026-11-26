context("P2 PERFORMANCE: FORECAST AND CALIBRATE")

# Monthly series with a known date column
p2_tbl <- tibble::tibble(
    date  = seq(as.Date("1949-01-01"), by = "month", length.out = 144),
    value = as.numeric(datasets::AirPassengers)
)
p2_train <- dplyr::filter(p2_tbl, date <= as.Date("1958-12-01"))
p2_test  <- dplyr::filter(p2_tbl, date >= as.Date("1959-01-01"))

p2_fit_lm <- parsnip::linear_reg() %>%
    parsnip::set_engine("lm") %>%
    parsnip::fit(value ~ as.numeric(date), data = p2_train)

# Two series: id a, and id b with twice its values
p2_panel <- dplyr::bind_rows(
    dplyr::mutate(p2_tbl, id = "a"),
    dplyr::mutate(p2_tbl, id = "b", value = 2 * value)
)
p2_panel_train <- dplyr::filter(p2_panel, date <= as.Date("1958-12-01"))
p2_panel_test  <- dplyr::filter(p2_panel, date >= as.Date("1959-01-01"))
p2_fit_panel <- parsnip::linear_reg() %>%
    parsnip::set_engine("lm") %>%
    parsnip::fit(value ~ as.numeric(date) + id, data = p2_panel_train)


# P2-1: interval mapping ----

p2_levels <- c("actual", "prediction")

# Forecast rows of one model (model NA: actual rows), optionally for several ids
p2_rows <- function(model, n, ids = NULL, start = as.Date("2020-01-01")) {
    rows <- tibble::tibble(
        .model_id   = as.integer(model),
        .model_desc = if (is.na(model)) "ACTUAL" else paste("MODEL", model),
        .key        = factor(if (is.na(model)) "actual" else "prediction", levels = p2_levels),
        .index      = start + seq_len(n) - 1,
        .value      = 100 + seq_len(n) * 1.5
    )
    if (is.null(ids)) return(rows)
    rows <- tidyr::crossing(id = ids, rows)
    rows$.value <- rows$.value + match(rows$id, ids)
    dplyr::relocate(rows, id, .after = .value)
}

# Calibration data with the given residuals, optionally repeated for each id
p2_cal <- function(residuals, ids = NULL) {
    cal <- tibble::tibble(
        date        = as.Date("2019-01-01") + seq_along(residuals) - 1,
        .actual     = 50,
        .prediction = 50 - residuals,
        .residuals  = residuals
    )
    if (is.null(ids)) return(cal)
    out <- purrr::map_dfr(seq_along(ids), function(i) {
        dplyr::mutate(cal, .residuals = .residuals * i, id = ids[i])
    })
    out
}

p2_cal_tbl <- function(...) {
    cals <- list(...)
    tibble::tibble(.model_id = seq_along(cals), .calibration_data = cals)
}

test_that("interval mapping does not run dplyr::mutate() once per model or series", {

    n_mutate <- 0
    mutate_orig <- dplyr::mutate
    local_mocked_bindings(
        mutate = function(.data, ...) {
            n_mutate <<- n_mutate + 1
            mutate_orig(.data, ...)
        },
        .package = "dplyr"
    )

    count_global <- function(n_models) {
        data <- dplyr::bind_rows(p2_rows(NA, 5), purrr::map_dfr(seq_len(n_models), p2_rows, n = 4))
        cal  <- do.call(p2_cal_tbl, rep(list(p2_cal(c(-2, 1, 3, -1, 2))), n_models))
        n_mutate <<- 0
        modeltime:::safe_conf_interval_map(data, cal, conf_interval = 0.8, conf_method = "conformal_default")
        n_mutate
    }
    count_by_id <- function(n_ids) {
        ids  <- sprintf("s%02d", seq_len(n_ids))
        data <- dplyr::bind_rows(p2_rows(NA, 5, ids), p2_rows(1, 4, ids), p2_rows(2, 4, ids))
        cal  <- p2_cal_tbl(p2_cal(c(-2, 1, 3, -1, 2), ids), p2_cal(c(1, -1, 2, -2, 4), ids))
        n_mutate <<- 0
        modeltime:::safe_conf_interval_map_by_id(data, cal, conf_interval = 0.8, id = "id", conf_method = "conformal_split")
        n_mutate
    }

    expect_equal(count_global(8), count_global(2))
    expect_equal(count_by_id(30), count_by_id(3))
})

test_that("intervals equal the per-model formulas", {

    res_1 <- c(-2, 1.5, 3, -1, 2.25, NA, 0.5)
    res_2 <- c(4, -3, 1, 2, -6, 5, -1, 3, 2, -2)
    data  <- dplyr::bind_rows(p2_rows(NA, 6), p2_rows(1, 4), p2_rows(2, 4))
    cal   <- p2_cal_tbl(p2_cal(res_1), p2_cal(res_2))
    pred  <- data$.key == "prediction"

    ci <- suppressWarnings(modeltime:::safe_conf_interval_map(data, cal, 0.8, "conformal_default"))

    sd_of <- function(r) { r <- r[is.finite(r)]; stats::sd(c(r, -r)) }
    s     <- ifelse(data$.model_id %in% 1, sd_of(res_1), sd_of(res_2))
    expect_identical(ci$.conf_lo[pred], stats::qnorm(0.1, mean = data$.value[pred], sd = s[pred]))
    expect_identical(ci$.conf_hi[pred], stats::qnorm(0.9, mean = data$.value[pred], sd = s[pred]))
    expect_identical(ci$.conf_lo[!pred], rep(NA_real_, 6))

    ci <- suppressWarnings(modeltime:::safe_conf_interval_map(data, cal, 0.8, "conformal_split"))

    # ceiling(0.8 * 7) = 6th of 6 finite residuals; ceiling(0.8 * 11) = 9th of 10
    q <- ifelse(data$.model_id %in% 1, 3, 5)
    expect_identical(ci$.conf_lo[pred], data$.value[pred] - q[pred])
    expect_identical(ci$.conf_hi[pred], data$.value[pred] + q[pred])
    expect_identical(names(ci), c(names(data), ".conf_lo", ".conf_hi"))
})

test_that("intervals by id use each series' residuals", {

    ids  <- c("b", "a")
    data <- dplyr::bind_rows(p2_rows(NA, 3, ids), p2_rows(1, 3, ids))
    data <- data[c(4, 9, 1, 7, 2, 8, 3, 5, 6, 10, 11, 12), ]
    cal  <- p2_cal_tbl(p2_cal(c(-2, 1, 3, -1, 2, 0.5), ids))

    ci <- modeltime:::safe_conf_interval_map_by_id(data, cal, 0.95, id = "id", conf_method = "conformal_default")

    # Rows keep their order; series b has residuals x 1, series a x 2
    expect_identical(ci$.value, data$.value)
    expect_identical(ci$id, data$id)
    s    <- stats::sd(c(c(-2, 1, 3, -1, 2, 0.5), -c(-2, 1, 3, -1, 2, 0.5)))
    pred <- data$.key == "prediction"
    expect_identical(
        ci$.conf_hi[pred],
        stats::qnorm(0.975, mean = data$.value[pred], sd = s * match(data$id[pred], ids))
    )
    expect_true(all(is.na(ci$.conf_lo[!pred])))
    expect_identical(names(ci), c(".model_id", "id", ".model_desc", ".key", ".index", ".value", ".conf_lo", ".conf_hi"))
})

test_that("models without usable calibration get NA, and logical NA when no model has intervals", {

    actual <- p2_rows(NA, 3)
    ok     <- p2_cal(c(-2, 1, 3, -1, 2))

    # A failed calibration (NA) next to a calibrated model
    data <- dplyr::bind_rows(actual, p2_rows(1, 2), p2_rows(2, 2))
    for (method in c("conformal_default", "conformal_split")) {
        ci <- modeltime:::safe_conf_interval_map(data, p2_cal_tbl(ok, NA), 0.8, method)
        expect_type(ci$.conf_lo, "double")
        expect_false(anyNA(ci$.conf_lo[data$.model_id %in% 1]))
        expect_true(all(is.na(ci$.conf_lo[data$.model_id %in% 2])))
    }

    # Every calibration failed. The actual rows of conformal_default give
    # double NA (no residuals: NA standard deviation); without them, and with
    # conformal_split, nothing gives an interval and the bounds are logical.
    ci <- modeltime:::safe_conf_interval_map(data, p2_cal_tbl(NA, NA), 0.8, "conformal_default")
    expect_identical(ci$.conf_lo, rep(NA_real_, 7))
    ci <- modeltime:::safe_conf_interval_map(data, p2_cal_tbl(NA, NA), 0.8, "conformal_split")
    expect_identical(ci$.conf_hi, rep(NA, 7))
    ci <- modeltime:::safe_conf_interval_map(data[!is.na(data$.model_id), ], p2_cal_tbl(NA, NA), 0.8, "conformal_default")
    expect_identical(ci$.conf_lo, rep(NA, 4))

    # No finite residuals: NA standard deviation, but no split quantile
    no_finite <- p2_cal(c(NA, NaN, Inf))
    expect_warning(
        ci <- modeltime:::safe_conf_interval_map(p2_rows(1, 2), p2_cal_tbl(no_finite), 0.8, "conformal_default"),
        "No finite calibration residuals"
    )
    expect_identical(ci$.conf_lo, rep(NA_real_, 2))
    expect_warning(
        ci <- modeltime:::safe_conf_interval_map(p2_rows(1, 2), p2_cal_tbl(no_finite), 0.8, "conformal_split"),
        "No finite calibration residuals"
    )
    expect_identical(ci$.conf_lo, rep(NA, 2))

    # Zero-row calibration data
    ci <- modeltime:::safe_conf_interval_map(p2_rows(1, 2), p2_cal_tbl(ok[0, ]), 0.8, "conformal_default")
    expect_identical(ci$.conf_hi, rep(NA_real_, 2))
})

test_that("a failed model's placeholder row gets NA intervals and rows stay grouped by model", {

    placeholder <- tibble::tibble(
        .model_id = 2L, .model_desc = "MODEL 2", .key = factor(NA, levels = p2_levels),
        .index = as.Date(NA), .value = NA_real_
    )
    data <- dplyr::bind_rows(p2_rows(3, 2), p2_rows(NA, 2), placeholder, p2_rows(3, 1, start = as.Date("2020-02-01")))
    cal  <- p2_cal_tbl(p2_cal(1:5), p2_cal(1:5), p2_cal(1:5))

    ci <- modeltime:::safe_conf_interval_map(data, cal, 0.8, "conformal_split")

    # Grouped by model in order of first appearance, as nest() and unnest() did
    expect_identical(ci$.model_id, c(3L, 3L, 3L, NA, NA, 2L))
    expect_identical(ci$.value, data$.value[c(1, 2, 6, 3, 4, 5)])
    expect_identical(ci$.conf_lo, c(ci$.value[1:3] - 5, NA, NA, NA))
    expect_null(attr(ci, "forecast_errors"))
})

test_that("intervals by id handle failed models, unknown ids and id types", {

    ids <- c("a", "b")
    placeholder <- tibble::tibble(
        .model_id = 2L, .model_desc = "MODEL 2", .key = factor(NA, levels = p2_levels),
        .index = as.Date(NA), .value = NA_real_, id = NA_character_
    )
    data <- dplyr::bind_rows(p2_rows(NA, 2, ids), p2_rows(1, 2, c(ids, "new")), placeholder)
    cal  <- p2_cal_tbl(p2_cal(c(-2, 1, 3, -1, 2), ids), NA)

    for (method in c("conformal_default", "conformal_split")) {
        ci <- modeltime:::safe_conf_interval_map_by_id(data, cal, 0.8, id = "id", conf_method = method)
        known <- data$.model_id %in% 1 & data$id %in% ids
        expect_false(anyNA(ci$.conf_lo[known]))
        expect_true(all(is.na(ci$.conf_lo[!known])))
        expect_type(ci$.conf_lo, "double")
    }

    # No series has calibration residuals: logical NA with conformal_split
    ci <- modeltime:::safe_conf_interval_map_by_id(p2_rows(1, 2, "new"), cal, 0.8, id = "id", conf_method = "conformal_split")
    expect_identical(ci$.conf_lo, rep(NA, 2))
    ci <- modeltime:::safe_conf_interval_map_by_id(p2_rows(1, 2, "new"), cal, 0.8, id = "id", conf_method = "conformal_default")
    expect_identical(ci$.conf_lo, rep(NA_real_, 2))

    # A factor id is matched to a character calibration id by its labels and
    # comes back as character, as the former join returned it
    data_fct <- p2_rows(1, 2, ids)
    data_fct$id <- factor(data_fct$id, levels = c("b", "a"))
    ci_fct <- modeltime:::safe_conf_interval_map_by_id(data_fct, cal, 0.8, id = "id", conf_method = "conformal_default")
    ci_chr <- modeltime:::safe_conf_interval_map_by_id(p2_rows(1, 2, ids), cal, 0.8, id = "id", conf_method = "conformal_default")
    expect_identical(ci_fct, ci_chr)

    # The warnings name each series
    cal_na <- p2_cal_tbl(p2_cal(c(-2, 1, NA, -1, 2), ids))
    expect_warning(
        modeltime:::safe_conf_interval_map_by_id(p2_rows(1, 2, ids), cal_na, 0.8, id = "id", conf_method = "conformal_default"),
        "Dropped 2 NA or infinite calibration residual\\(s\\) before computing intervals for: model 1 \\(a\\), model 1 \\(b\\)."
    )
})

test_that("intervals by id are the same when the id column is named .set", {

    rename_id <- function(x) dplyr::rename(x, .set = id)

    # Character ids, integer ids that are also valid set numbers, and integer
    # ids that are not. Two models, so that each id has two calibration sets.
    for (ids in list(c("b", "a"), c(2L, 1L), c(105L, 101L))) {
        data <- dplyr::bind_rows(p2_rows(NA, 3, ids), p2_rows(1, 3, ids), p2_rows(2, 3, ids))
        cal  <- p2_cal_tbl(p2_cal(c(-2, 1, 3, -1, 2, 0.5), ids), p2_cal(c(4, -3, 1, 2, -6, 5, -1), ids))
        cal_set <- cal
        cal_set$.calibration_data <- lapply(cal$.calibration_data, rename_id)

        for (method in c("conformal_default", "conformal_split")) {
            ci_id  <- modeltime:::safe_conf_interval_map_by_id(data, cal, 0.8, id = "id", conf_method = method)
            ci_set <- modeltime:::safe_conf_interval_map_by_id(rename_id(data), cal_set, 0.8, id = ".set", conf_method = method)
            expect_identical(ci_set, rename_id(ci_id))
        }
    }

    # The same through calibration and forecast
    fit_set <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ as.numeric(date) + .set, data = rename_id(p2_panel_train))
    fc_id <- modeltime_table(p2_fit_panel, p2_fit_lm) %>%
        modeltime_calibrate(p2_panel_test, id = "id") %>%
        modeltime_forecast(new_data = p2_panel_test, conf_by_id = TRUE)
    fc_set <- modeltime_table(fit_set, p2_fit_lm) %>%
        modeltime_calibrate(rename_id(p2_panel_test), id = ".set") %>%
        modeltime_forecast(new_data = rename_id(p2_panel_test), conf_by_id = TRUE)
    expect_identical(fc_set, rename_id(fc_id))
})

test_that("forecast columns named like interval variables do not change the intervals", {

    calib_tbl <- modeltime_table(p2_fit_lm) %>% modeltime_calibrate(p2_test)

    for (method in c("conformal_default", "conformal_split")) {
        plain <- modeltime_forecast(calib_tbl, new_data = p2_test, conf_method = method)
        kept  <- modeltime_forecast(
            calib_tbl,
            new_data    = dplyr::mutate(p2_test, s = 1000, q_val = 1000, conf_interval = 0.5),
            keep_data   = TRUE,
            conf_method = method
        )
        expect_identical(kept$.conf_lo, plain$.conf_lo)
        expect_identical(kept$.conf_hi, plain$.conf_hi)
    }
})

test_that("a kept new_data column named .conf_lo or .conf_hi gives the error of tidyr::unnest()", {

    calib_tbl   <- modeltime_table(p2_fit_lm) %>% modeltime_calibrate(p2_test)
    calib_panel <- modeltime_table(p2_fit_panel) %>% modeltime_calibrate(p2_panel_test, id = "id")
    msg <- "Can't duplicate names within the affected columns"

    for (method in c("conformal_default", "conformal_split")) {
        for (col in c(".conf_lo", ".conf_hi")) {
            new_data  <- p2_test
            new_panel <- p2_panel_test
            new_data[[col]]  <- -1
            new_panel[[col]] <- -1

            expect_error(
                modeltime_forecast(calib_tbl, new_data = new_data, keep_data = TRUE, conf_method = method),
                msg
            )
            expect_error(
                modeltime_forecast(calib_panel, new_data = new_panel, conf_by_id = TRUE, conf_method = method),
                msg
            )
            expect_error(
                modeltime_forecast(calib_panel, new_data = new_panel, conf_by_id = TRUE, keep_data = TRUE, conf_method = method),
                msg
            )
        }
    }
})

test_that("a kept new_data column named .value gives the error of the column selection and no warning", {

    calib_tbl   <- modeltime_table(p2_fit_lm) %>% modeltime_calibrate(p2_test)
    calib_panel <- modeltime_table(p2_fit_panel) %>% modeltime_calibrate(p2_panel_test, id = "id")
    new_data    <- dplyr::mutate(p2_test, .value = 1)
    new_panel   <- dplyr::mutate(p2_panel_test, .value = 1)

    for (method in c("conformal_default", "conformal_split")) {
        forecasts <- list(
            function() modeltime_forecast(calib_tbl, new_data = new_data, keep_data = TRUE, conf_method = method),
            function() modeltime_forecast(calib_panel, new_data = new_panel, conf_by_id = TRUE, conf_method = method)
        )
        for (forecast in forecasts) {
            # bind_cols() renames both .value columns, with a message
            warnings <- character()
            expect_error(
                withCallingHandlers(
                    suppressMessages(forecast()),
                    warning = function(w) {
                        warnings <<- c(warnings, conditionMessage(w))
                        invokeRestart("muffleWarning")
                    }
                ),
                # dplyr 1.1 says "Column `.value` doesn't exist" and dplyr 1.2
                # says "Element `.value` doesn't exist"
                "`.value` doesn't exist",
                fixed = TRUE
            )
            expect_identical(warnings, character())
        }
    }
})


# P2-4: one forge of the calibration data ----

p2_wflw <- function(rec) {
    workflows::workflow() %>%
        workflows::add_recipe(rec) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        parsnip::fit(p2_train)
}

p2_rec <- recipes::recipe(value ~ date, data = p2_train) %>%
    recipes::step_mutate(t = as.numeric(date)) %>%
    recipes::step_rm(date)

# Counts hardhat::forge() calls in the calling test
p2_count_forge <- function(env = parent.frame()) {
    counter <- new.env()
    counter$n <- 0
    forge_orig <- hardhat::forge
    local_mocked_bindings(
        forge = function(...) {
            counter$n <- counter$n + 1
            forge_orig(...)
        },
        .package = "hardhat",
        .env = env
    )
    counter
}

test_that("calibrating a workflow forges the calibration data once", {

    model_tbl <- modeltime_table(p2_wflw(p2_rec))
    counter   <- p2_count_forge()

    calib_tbl <- modeltime_calibrate(model_tbl, p2_test)

    expect_equal(counter$n, 1)
    expect_equal(calib_tbl$.calibration_data[[1]]$.actual, p2_test$value)
})

test_that("reusing the forge gives the forecast of a separate forge", {

    train_x <- dplyr::mutate(p2_train, x = sin(seq_along(date)))
    test_x  <- dplyr::mutate(p2_test, x = sin(seq_along(date)))
    test_na <- test_x
    test_na$x[c(3, 10)] <- NA

    rec_x <- recipes::recipe(value ~ date + x, data = train_x) %>%
        recipes::step_mutate(t = as.numeric(date)) %>%
        recipes::step_rm(date)
    recs <- list(
        plain   = rec_x,
        # Rows dropped for missing predictors
        naomit  = rec_x %>% recipes::step_naomit(x, skip = FALSE),
        # Rows reordered
        arrange = rec_x %>% recipes::step_arrange(dplyr::desc(t))
    )

    for (nm in names(recs)) {
        wflw <- workflows::workflow() %>%
            workflows::add_recipe(recs[[nm]]) %>%
            workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
            parsnip::fit(train_x)

        for (new_data in list(test_x, test_na)) {

            # Not identical(), so the actual data is forged on its own
            actual_copy <- new_data
            attr(actual_copy, "p2_copy") <- TRUE

            counter <- p2_count_forge()
            reused <- mdl_time_forecast(wflw, NULL, new_data = new_data, actual_data = new_data, keep_data = TRUE)
            n_reused <- counter$n
            counter$n <- 0
            separate <- mdl_time_forecast(wflw, NULL, new_data = new_data, actual_data = actual_copy, keep_data = TRUE)

            expect_identical(reused, separate, info = nm)
            expect_lt(n_reused, counter$n)
        }
    }
})

test_that("a recipe that draws random numbers still forges the actual data", {

    rec  <- recipes::recipe(value ~ date, data = p2_train) %>%
        recipes::step_mutate(t = as.numeric(date), noise = as.numeric(date) %% 7) %>%
        recipes::step_shuffle(noise) %>%
        recipes::step_rm(date)
    wflw <- p2_wflw(rec)

    counter <- p2_count_forge()
    set.seed(1)
    calib_tbl <- modeltime_calibrate(modeltime_table(wflw), p2_test)
    expect_equal(counter$n, 2)
    expect_equal(calib_tbl$.calibration_data[[1]]$.actual, p2_test$value)
})

test_that("new data without the outcome is not reused for the actual data", {

    calib_tbl <- modeltime_calibrate(modeltime_table(p2_wflw(p2_rec)), p2_test)
    counter   <- p2_count_forge()

    # Forges: new_data with the placeholder outcome, again with another
    # placeholder value, and the actual data
    fcst <- modeltime_forecast(calib_tbl, new_data = dplyr::select(p2_test, -value), actual_data = p2_test)

    expect_equal(counter$n, 3)
    expect_equal(fcst$.value[fcst$.key == "actual"], p2_test$value)
    expect_equal(sum(fcst$.key == "prediction"), nrow(p2_test))
})

test_that("a forge that warns or sends a message still forges the actual data", {

    # Each forge raises these conditions, so the actual rows come from a
    # second forge and the conditions appear once per forge
    p2_noisy_num <- function(x) {
        warning("p2 forge warning")
        message("p2 forge message")
        as.numeric(x)
    }
    rec <- recipes::recipe(value ~ date, data = p2_train) %>%
        recipes::step_mutate(t = p2_noisy_num(date)) %>%
        recipes::step_rm(date)
    wflw <- suppressWarnings(suppressMessages(p2_wflw(rec)))

    counter  <- p2_count_forge()
    warnings <- character()
    messages <- character()
    calib_tbl <- withCallingHandlers(
        modeltime_calibrate(modeltime_table(wflw), p2_test),
        warning = function(w) {
            warnings <<- c(warnings, conditionMessage(w))
            invokeRestart("muffleWarning")
        },
        message = function(m) {
            messages <<- c(messages, conditionMessage(m))
            invokeRestart("muffleMessage")
        }
    )

    expect_equal(counter$n, 2)
    expect_equal(sum(grepl("p2 forge warning", warnings)), 2)
    expect_equal(sum(grepl("p2 forge message", messages)), 2)
    expect_equal(calib_tbl$.calibration_data[[1]]$.actual, p2_test$value)
})


# P2-5: one future frame per set of calibration dates ----

p2_fit_lm2 <- parsnip::linear_reg() %>%
    parsnip::set_engine("lm") %>%
    parsnip::fit(value ~ as.numeric(date) + I(as.numeric(date)^2), data = p2_train)

# Counts timetk::future_frame() calls in the calling test
p2_count_future_frame <- function(env = parent.frame()) {
    counter <- new.env()
    counter$n <- 0
    future_frame_orig <- timetk::future_frame
    local_mocked_bindings(
        future_frame = function(...) {
            counter$n <- counter$n + 1
            future_frame_orig(...)
        },
        .package = "timetk",
        .env = env
    )
    counter
}

test_that("forecasting with h extends shared calibration dates once", {

    calib_tbl <- modeltime_table(p2_fit_lm, p2_fit_lm2, p2_wflw(p2_rec)) %>%
        modeltime_calibrate(p2_test)
    counter <- p2_count_future_frame()

    fcst <- modeltime_forecast(calib_tbl, h = 6)

    expect_equal(counter$n, 1)
    expected_dates <- seq(as.Date("1961-01-01"), by = "month", length.out = 6)
    for (id in 1:3) {
        expect_equal(fcst$.index[fcst$.model_id %in% id], expected_dates)
    }
    expect_null(modeltime:::future_frame_cache$entries)
})

test_that("models with other calibration dates get their own future frame", {

    calib_tbl <- modeltime_table(p2_fit_lm, p2_fit_lm2, p2_fit_lm) %>%
        modeltime_calibrate(p2_test)
    calib_tbl$.calibration_data[[2]] <- calib_tbl$.calibration_data[[2]][1:18, ]
    counter <- p2_count_future_frame()

    fcst <- modeltime_forecast(calib_tbl, h = 3)

    expect_equal(counter$n, 2)
    expect_equal(fcst$.index[fcst$.model_id %in% 1], seq(as.Date("1961-01-01"), by = "month", length.out = 3))
    expect_equal(fcst$.index[fcst$.model_id %in% 2], seq(as.Date("1960-07-01"), by = "month", length.out = 3))
    expect_equal(fcst$.index[fcst$.model_id %in% 3], fcst$.index[fcst$.model_id %in% 1])

    # Each model's forecast is the one it gives alone
    for (id in 1:3) {
        alone <- modeltime_forecast(calib_tbl[id, ], h = 3)
        expect_identical(fcst$.value[fcst$.model_id %in% id], alone$.value)
        expect_identical(fcst$.conf_lo[fcst$.model_id %in% id], alone$.conf_lo)
    }
})

test_that("h with actual_data on an uncalibrated table extends the actual data once", {

    model_tbl <- modeltime_table(p2_fit_lm, p2_fit_lm2)
    counter   <- p2_count_future_frame()

    fcst <- modeltime_forecast(model_tbl, h = 4, actual_data = p2_train)

    expect_equal(counter$n, 1)
    pred <- fcst[fcst$.key == "prediction", ]
    expect_equal(pred$.index, rep(seq(as.Date("1959-01-01"), by = "month", length.out = 4), 2))
})

test_that("future frames are reused only inside one modeltime_forecast() call", {

    calib_tbl <- modeltime_table(p2_fit_lm) %>% modeltime_calibrate(p2_test)
    cal_data  <- calib_tbl$.calibration_data[[1]]
    counter   <- p2_count_future_frame()

    # Direct calls do not reuse
    f1 <- mdl_time_forecast(p2_fit_lm, cal_data, h = 2)
    f2 <- mdl_time_forecast(p2_fit_lm, cal_data, h = 2)
    expect_equal(counter$n, 2)
    expect_identical(f1, f2)

    # The cache of an enclosing call is restored, also after an error
    cache <- modeltime:::future_frame_cache
    cache$entries <- list("outer")
    on.exit(cache$entries <- NULL, add = TRUE)
    modeltime_forecast(calib_tbl, h = 2)
    expect_identical(cache$entries, list("outer"))

    # A model with a regressor cannot forecast from `h` alone
    fit_x <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ as.numeric(date) + x, data = dplyr::mutate(p2_train, x = sin(seq_along(date))))
    x_tbl <- modeltime_table(fit_x) %>%
        modeltime_calibrate(dplyr::mutate(p2_test, x = sin(seq_along(date))))
    expect_error(modeltime_forecast(x_tbl, h = 2), "All models failed to forecast")
    expect_identical(cache$entries, list("outer"))

    # Other future_frame() arguments are passed on and skip the cache
    cache$entries <- list()
    counter$n <- 0
    f3 <- mdl_time_forecast(p2_fit_lm, cal_data, h = 2, .bind_data = FALSE)
    f4 <- mdl_time_forecast(p2_fit_lm, cal_data, h = 2, .bind_data = FALSE)
    expect_equal(counter$n, 2)
    expect_identical(f3, f1)
    expect_identical(cache$entries, list())
})

test_that("a future frame that warned is made again for each model", {

    calib_tbl <- modeltime_table(p2_fit_lm, p2_fit_lm2, p2_fit_lm) %>%
        modeltime_calibrate(p2_test)
    counter <- p2_count_future_frame()

    # future_frame() warns for an h of length 2, once for each model as before
    # the reuse
    warnings <- character()
    fcst <- withCallingHandlers(
        modeltime_forecast(calib_tbl, h = c(2, 3)),
        warning = function(w) {
            warnings <<- c(warnings, conditionMessage(w))
            invokeRestart("muffleWarning")
        }
    )

    expect_equal(counter$n, 3)
    expect_equal(sum(grepl("has 2 elements", warnings)), 3)
    expect_equal(fcst$.index[fcst$.model_id %in% 3], fcst$.index[fcst$.model_id %in% 1])
    expect_equal(nrow(fcst), 6)
})


# P2-2: forecast, calibrate and accuracy without per-model verbs ----

p2_wflw_date <- workflows::workflow() %>%
    workflows::add_recipe(recipes::recipe(value ~ date, data = p2_train)) %>%
    workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
    parsnip::fit(p2_train)

p2_metrics <- default_forecast_accuracy_metric_set()

# Counts the dplyr and tidyr verbs that the plumbing used for each model.
# Only calls made from modeltime's namespace count: recipes, hardhat, parsnip
# and dplyr itself call these verbs too, as often as their versions do.
p2_count_verbs <- function(env = parent.frame()) {
    counter <- new.env()
    counter$n <- 0
    ns <- asNamespace("modeltime")
    counted <- function(f) {
        force(f)
        function(...) {
            if (identical(topenv(parent.frame()), ns)) counter$n <- counter$n + 1
            f(...)
        }
    }
    local_mocked_bindings(
        mutate   = counted(dplyr::mutate),
        select   = counted(dplyr::select),
        filter   = counted(dplyr::filter),
        rename   = counted(dplyr::rename),
        relocate = counted(dplyr::relocate),
        slice    = counted(dplyr::slice),
        .package = "dplyr",
        .env     = env
    )
    local_mocked_bindings(
        unnest      = counted(tidyr::unnest),
        pivot_wider = counted(tidyr::pivot_wider),
        .package    = "tidyr",
        .env        = env
    )
    counter
}

# The former summarize_accuracy_metrics() pipeline
p2_summarize_verbs <- function(data, metric_set) {
    group_nms <- dplyr::group_vars(data)
    metric_set(data, truth, estimate) %>%
        dplyr::select(-dplyr::any_of(".estimator")) %>%
        dplyr::group_by(!!!rlang::syms(group_nms)) %>%
        dplyr::mutate(.metric = make.unique(.metric, sep = "_")) %>%
        dplyr::ungroup() %>%
        tidyr::pivot_wider(names_from = .metric, values_from = .estimate)
}

test_that("forecast, calibrate and accuracy do not run dplyr or tidyr verbs once per model", {

    # Workflows with a step_mutate() recipe: recipes calls dplyr::mutate()
    # in each forge, which the counter leaves out
    wflw_rec <- p2_wflw(p2_rec)
    wflw_panel_rec <- workflows::workflow() %>%
        workflows::add_recipe(
            recipes::recipe(value ~ date + id, data = p2_panel_train) %>%
                recipes::step_mutate(t = as.numeric(date)) %>%
                recipes::step_rm(date)
        ) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        parsnip::fit(p2_panel_train)

    count_single <- function(n_models) {
        model_tbl <- do.call(modeltime_table, rep(list(p2_fit_lm, p2_wflw_date, wflw_rec), length.out = n_models))
        counter   <- p2_count_verbs()

        calib_tbl <- modeltime_calibrate(model_tbl, p2_test)
        n_calibrate <- counter$n
        counter$n <- 0
        modeltime_accuracy(calib_tbl, metric_set = p2_metrics)
        n_accuracy <- counter$n
        counter$n <- 0
        modeltime_forecast(calib_tbl, new_data = p2_test, actual_data = p2_tbl)
        n_forecast <- counter$n

        c(calibrate = n_calibrate, accuracy = n_accuracy, forecast = n_forecast)
    }

    count_panel <- function(n_models) {
        model_tbl <- do.call(modeltime_table, rep(list(p2_fit_panel, wflw_panel_rec), length.out = n_models))
        counter   <- p2_count_verbs()

        calib_tbl <- modeltime_calibrate(model_tbl, p2_panel_test, id = "id")
        n_calibrate <- counter$n
        counter$n <- 0
        modeltime_accuracy(calib_tbl, metric_set = p2_metrics, acc_by_id = TRUE)
        n_accuracy <- counter$n
        counter$n <- 0
        modeltime_forecast(calib_tbl, new_data = p2_panel_test, conf_by_id = TRUE, keep_data = TRUE)
        n_forecast <- counter$n

        c(calibrate = n_calibrate, accuracy = n_accuracy, forecast = n_forecast)
    }

    expect_equal(count_single(6), count_single(3))
    expect_equal(count_panel(6), count_panel(2))

    # The counter sees the verbs of modeltime's own code: with the vctrs
    # paths turned off, the plumbing runs verbs for each model again
    local_mocked_bindings(is_plain_tibble = function(x) FALSE, is_tbl_df_class = function(x) FALSE)
    single_3 <- count_single(3)
    panel_2  <- count_panel(2)
    expect_true(all(count_single(6) > single_3))
    expect_true(all(count_panel(6) > panel_2))
})

test_that("results of each model are combined as tidyr::unnest() combines them", {

    data <- tibble::tibble(
        .model_id         = 1:3,
        .model            = list("m1", "m2", "m3"),
        .model_desc       = c("A", "B", "C"),
        .type             = "Test",
        .calibration_data = list(1, 2, 3),
        .extra            = factor(c("u", "v", "u"))
    )
    data <- structure(data, class = c("mdl_time_tbl", class(data)), modeltime_refit = list(a = 1))

    rows <- function(n, value = seq_len(n) + 0.5, ...) {
        tibble::tibble(
            .key   = factor(rep("prediction", n), levels = c("actual", "prediction")),
            .index = as.Date("2020-01-01") + seq_len(n) - 1,
            .value = value,
            ...
        )
    }
    drop <- c(".model", ".type", ".calibration_data")
    unnest_verbs <- function(results, drop) {
        data %>%
            dplyr::mutate(.nested.col = results) %>%
            dplyr::select(-dplyr::all_of(drop)) %>%
            tidyr::unnest(cols = .nested.col)
    }
    expect_same <- function(results, drop) {
        expect_identical(modeltime:::unnest_model_results(data, results, drop), unnest_verbs(results, drop))
    }

    # Failed model (NA) in the middle, integer and double values
    expect_same(list(rows(2), NA, rows(3, value = 1:3)), drop)
    # Every model failed: a logical .nested.col
    expect_same(list(NA, NA, NA), drop)
    # Forecasts without rows, a failed model, and a data.frame with another column
    expect_same(list(rows(0), NA, as.data.frame(rows(2, note = "x"))), drop)
    expect_same(list(rows(0), rows(0), rows(0)), drop)
    # Calibration results: one row with a list column, NA for a failed model
    cal_row <- function(x) tibble::tibble(.type = "Test", .calibration_data = list(x))
    expect_same(list(cal_row(rows(2)), NA, cal_row(rows(1))), c(".type", ".calibration_data"))
    # Accuracy results with an id column
    acc_row <- function(m) tibble::tibble(id = c("a", "b"), mae = m, rmse = m + 1)
    expect_same(list(acc_row(1), acc_row(2), NA), c(".model", ".calibration_data"))

    # Other shapes are left to the verbs
    expect_null(modeltime:::unnest_model_results(data, list(rows(1), NULL, rows(1)), drop))
    expect_null(modeltime:::unnest_model_results(data, list(rows(1), rows(1, value = "a"), NA), drop))
    expect_null(modeltime:::unnest_model_results(data, list(rows(1, .model_desc = "x"), NA, NA), drop))
    dot_dot <- rows(1, extra = 1)
    attr(dot_dot, "names")[4] <- "..1"
    expect_null(modeltime:::unnest_model_results(data, list(dot_dot, NA, NA), drop))
    expect_null(modeltime:::unnest_model_results(data, list(rows(1), NA, NA), c(drop, ".missing")))
    expect_null(modeltime:::unnest_model_results(dplyr::group_by(data, .extra), list(rows(1), NA, NA), drop))
})

test_that("a forecast column named like a table column gives the error of tidyr::unnest()", {

    model_tbl <- modeltime_table(p2_fit_lm, p2_fit_lm2) %>%
        dplyr::mutate(.value = 1)

    expect_error(
        modeltime_forecast(model_tbl, new_data = p2_test),
        "Can't duplicate names between the affected columns"
    )
})

test_that("summarize_accuracy_metrics() gives the table of the pivot verbs", {

    data <- tibble::tibble(
        g1       = c("a", "a", "b", "b", NA, NA, "b"),
        g2       = factor(c("x", "y", "x", "y", "x", "x", "y"), levels = c("z", "y", "x")),
        truth    = c(1, 2, 3, 4, 5, 6, 7),
        estimate = c(1.1, 2.2, 2.9, 4.5, 5, 7, 6.5)
    )
    small <- yardstick::metric_set(yardstick::mae, yardstick::rmse)
    dup   <- yardstick::metric_set(yardstick::mae, yardstick::rmse, yardstick::mae)

    expect_same <- function(data, metric_set) {
        expect_identical(
            summarize_accuracy_metrics(data, truth, estimate, metric_set),
            p2_summarize_verbs(data, metric_set)
        )
    }

    expect_same(data, p2_metrics)
    expect_same(dplyr::group_by(data, g1), p2_metrics)
    expect_same(dplyr::group_by(data, g2, g1), small)
    expect_same(dplyr::group_by(data, g1, g2), small)
    expect_same(as.data.frame(data), small)
    # Repeated metric names get suffixes per group (left to the verbs)
    expect_same(dplyr::group_by(data, g1), dup)
    expect_identical(names(summarize_accuracy_metrics(data, truth, estimate, dup)), c("mae", "rmse", "mae_1"))
    # A group column named like a metric is refused by the verbs
    expect_error(
        summarize_accuracy_metrics(dplyr::group_by(dplyr::rename(data, mae = g1), mae), truth, estimate, small),
        "Names must be unique"
    )
})

test_that("forecast rows hold the predictions, the dates and the actual values", {

    keys <- function(n_act, n_pred) factor(rep(c("actual", "prediction"), c(n_act, n_pred)), levels = c("actual", "prediction"))
    pred_lm <- stats::predict(p2_fit_lm, new_data = p2_test)$.pred

    # model_fit without and with actual data
    fc <- mdl_time_forecast(p2_fit_lm, NA, new_data = p2_test, bind_actual = FALSE)
    expect_identical(fc, tibble::tibble(.key = keys(0, 24), .index = p2_test$date, .value = pred_lm))

    fc <- mdl_time_forecast(p2_fit_lm, NA, new_data = p2_test, actual_data = p2_train)
    expect_identical(fc, tibble::tibble(
        .key   = keys(120, 24),
        .index = c(p2_train$date, p2_test$date),
        .value = c(p2_train$value, pred_lm)
    ))

    # A formula outcome transformation applies to the actual values
    fit_log <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(log(value) ~ as.numeric(date), data = p2_train)
    fc <- mdl_time_forecast(fit_log, NA, new_data = p2_test, actual_data = p2_test)
    expect_identical(fc$.value[fc$.key == "actual"], log(p2_test$value))

    # An integer outcome and a missing prediction keep the types of ifelse()
    test_int <- dplyr::mutate(p2_test, value = as.integer(value))
    fit_x <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ x, data = dplyr::mutate(p2_train, x = seq_along(date)))
    test_x <- dplyr::mutate(test_int, x = c(NA, seq_len(23) + 120))
    fc <- mdl_time_forecast(fit_x, NA, new_data = test_x, actual_data = test_int)
    expect_type(fc$.value, "double")
    expect_identical(fc$.value[1:24], as.double(test_int$value))
    expect_true(is.na(fc$.value[25]))
    expect_identical(fc$.index, c(test_int$date, test_x$date))

    # A data.frame of actual data still gives a data.frame, as with bind_rows()
    fc_df <- mdl_time_forecast(p2_fit_lm, NA, new_data = p2_test, actual_data = as.data.frame(p2_test))
    expect_s3_class(fc_df, "data.frame", exact = TRUE)
    expect_identical(fc_df$.value, c(p2_test$value, pred_lm))

    # Workflow with the date as a predictor, and without it (rows from the forge)
    pred_wf <- stats::predict(p2_wflw_date, new_data = p2_test)$.pred
    fc <- mdl_time_forecast(p2_wflw_date, NA, new_data = p2_test, actual_data = p2_test, keep_data = TRUE)
    expect_identical(fc, dplyr::bind_cols(
        tibble::tibble(.key = keys(24, 24), .index = rep(p2_test$date, 2), .value = c(p2_test$value, pred_wf)),
        dplyr::bind_rows(p2_test, p2_test)
    ))

    wflw_nodate <- p2_wflw(p2_rec)
    pred_nodate <- stats::predict(wflw_nodate, new_data = p2_test)$.pred
    fc <- mdl_time_forecast(wflw_nodate, NA, new_data = p2_test, actual_data = p2_test)
    expect_identical(fc, tibble::tibble(
        .key = keys(24, 24), .index = rep(p2_test$date, 2), .value = c(p2_test$value, pred_nodate)
    ))

    # Dates of new data and actual data are combined with the vctrs rules
    test_posix <- dplyr::mutate(p2_test, date = as.POSIXct(date, tz = "UTC"))
    fc <- mdl_time_forecast(p2_fit_lm, NA, new_data = p2_test, actual_data = test_posix)
    expect_s3_class(fc$.index, "POSIXct")
    expect_error(
        mdl_time_forecast(p2_fit_lm, NA, new_data = p2_test, actual_data = dplyr::mutate(p2_test, date = as.character(date))),
        "No date or date-time identified"
    )

    # No rows
    fc <- mdl_time_forecast(p2_fit_lm, NA, new_data = p2_test[0, ], actual_data = p2_test, keep_data = TRUE)
    expect_identical(fc$.key, keys(24, 0))
    expect_identical(names(fc), c(".key", ".index", ".value", "date", "value"))
})

test_that("calibration data keeps ids, failed models and the errors of mismatched rows", {

    # Ids come with the rows of the forecast
    calib_tbl <- modeltime_table(p2_fit_panel) %>%
        modeltime_calibrate(p2_panel_test, id = "id")
    cal <- calib_tbl$.calibration_data[[1]]
    expect_identical(names(cal), c("date", ".actual", ".prediction", ".residuals", "id"))
    expect_identical(cal$id, p2_panel_test$id)
    expect_identical(cal$.residuals, cal$.actual - cal$.prediction)

    # Ids from the test data when it has forecast column names (no keep_data)
    test_value <- dplyr::mutate(p2_panel_test, .value = 0)
    calib_tbl <- modeltime_table(p2_fit_panel) %>%
        modeltime_calibrate(test_value, id = "id")
    expect_identical(calib_tbl$.calibration_data[[1]]$id, p2_panel_test$id)

    # A model that fails keeps an NA calibration, with the usual warning
    fit_x <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ x, data = dplyr::mutate(p2_train, x = seq_along(date)))
    expect_warning(
        calib_tbl <- modeltime_calibrate(modeltime_table(p2_fit_lm, fit_x), p2_test),
        "Some models failed during calibration"
    )
    expect_identical(calib_tbl$.type, c("Test", NA))
    expect_identical(calib_tbl$.calibration_data[[2]], NA)
    expect_s3_class(calib_tbl, "mdl_time_tbl")

    # Actual and prediction rows that do not pair up give the error of tibble()
    fc <- tibble::tibble(
        .key   = factor(c("actual", "prediction", "prediction"), levels = c("actual", "prediction")),
        .index = p2_test$date[c(1, 1, 2)],
        .value = c(1, 2, 3)
    )
    res <- modeltime:::mdl_time_forecast_to_residuals(fc, p2_test, "date")
    expect_identical(res$.actual, c(1, 1))
    fc$.key[1] <- "prediction"
    expect_error(
        modeltime:::mdl_time_forecast_to_residuals(fc, p2_test, "date"),
        "Tibble columns must have compatible sizes"
    )
})

test_that("the forecast table keeps its columns, row order and failed-model rules", {

    calib_tbl <- modeltime_table(p2_fit_lm, p2_wflw_date, p2_fit_lm2) %>%
        modeltime_calibrate(p2_test)

    fc <- modeltime_forecast(calib_tbl, new_data = p2_test, actual_data = p2_tbl, keep_data = TRUE)
    expect_identical(names(fc), c(".model_id", ".model_desc", ".key", ".index", ".value", ".conf_lo", ".conf_hi", "date", "value"))
    expect_identical(fc$.model_id, c(rep(NA_integer_, 144), rep(1:3, each = 24)))
    expect_identical(fc$.model_desc[1:144], rep("ACTUAL", 144))

    # Columns starting with .conf_ (in any case) move after .value, as
    # relocate(starts_with(".conf_")) moves them
    test_conf <- dplyr::mutate(p2_test, .CONF_note = 1, .conf_x = 2)
    fc <- modeltime_forecast(calib_tbl, new_data = test_conf, keep_data = TRUE)
    expect_identical(
        names(fc),
        c(".model_id", ".model_desc", ".key", ".index", ".value", ".CONF_note", ".conf_x", ".conf_lo", ".conf_hi", "date", "value")
    )

    # When the first model fails, the actual rows come from the next one
    fit_x <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ x, data = dplyr::mutate(p2_train, x = seq_along(date)))
    model_tbl <- modeltime_table(fit_x, p2_fit_lm)
    expect_warning(
        fc <- modeltime_forecast(model_tbl, new_data = p2_test, actual_data = p2_test),
        "Some models failed to forecast"
    )
    expect_identical(fc$.model_id, c(rep(NA_integer_, 24), rep(2L, 24)))
    expect_identical(fc$.key, factor(rep(c("actual", "prediction"), each = 24), levels = c("actual", "prediction")))
    expect_identical(attr(fc, "error_tbl")$.model_id, 1L)

    # A forecast without rows stops as before
    expect_error(modeltime_forecast(calib_tbl, new_data = p2_test[0, ]), "Column `.value` doesn't exist")
})

test_that("forecast rows keep the attributes and classes that the verbs keep", {

    # Attributes of the actual data stay on the rows, as with dplyr::bind_rows()
    act_attr <- structure(p2_test, note = "kept")
    fc <- mdl_time_forecast(p2_fit_lm, NA, new_data = p2_test, actual_data = act_attr)
    expect_identical(attr(fc, "note"), "kept")
    expect_identical(fc$.value[1:24], p2_test$value)
    fc <- mdl_time_forecast(p2_fit_lm, NA, new_data = p2_test, actual_data = act_attr, keep_data = TRUE)
    expect_identical(attr(fc, "note"), "kept")

    # Attributes of the predictions stay when there is no actual data
    registerS3method("predict", "p2_attr_fit", function(object, new_data, ...) {
        structure(tibble::tibble(.pred = seq_len(nrow(new_data)) + 0.5), note = "pred")
    }, envir = asNamespace("stats"))
    stub <- structure(
        list(spec = list(method = list(fit = list(interface = "formula"))),
             fit = list(formula = value ~ date), preproc = list(y_var = "value")),
        class = c("p2_attr_fit", "model_fit")
    )
    fc <- mdl_time_forecast(stub, NA, new_data = p2_test, bind_actual = FALSE)
    expect_identical(attr(fc, "note"), "pred")
    expect_identical(fc$.value, seq_len(24) + 0.5)

    # Rowwise actual data still fails in mutate(), as before
    expect_error(
        mdl_time_forecast(p2_fit_lm, NA, new_data = p2_test, actual_data = dplyr::rowwise(p2_test)),
        "must be size 1"
    )
})

test_that("calibration and accuracy by id keep the name of the id column", {

    panel <- dplyr::rename(p2_panel_test, series = id)
    fit   <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ as.numeric(date) + series, data = dplyr::rename(p2_panel_train, series = id))

    calib_tbl <- modeltime_calibrate(modeltime_table(fit, fit), panel, id = "series")
    cal <- calib_tbl$.calibration_data[[2]]
    expect_identical(names(cal), c("date", ".actual", ".prediction", ".residuals", "series"))
    expect_identical(cal$series, panel$series)

    acc <- modeltime_accuracy(calib_tbl, metric_set = p2_metrics, acc_by_id = TRUE)
    expect_identical(names(acc)[1:4], c(".model_id", ".model_desc", ".type", "series"))
    expect_identical(acc$series, rep(c("a", "b"), 2))
})

test_that("residual extraction gives the errors of dplyr::filter() and tibble::tibble()", {

    fc <- tibble::tibble(
        .key   = factor(c("actual", "prediction"), levels = c("actual", "prediction")),
        .index = p2_test$date[1:2],
        .value = c(1, 2)
    )

    expect_error(
        modeltime:::mdl_time_forecast_to_residuals(fc[c(".index", ".value")], p2_test, "date"),
        "object '.key' not found"
    )
    expect_error(
        modeltime:::mdl_time_forecast_to_residuals(fc, p2_test, ".actual"),
        "must not be duplicated"
    )

    # A data.frame or grouped forecast gives the same rows as a tibble
    res <- modeltime:::mdl_time_forecast_to_residuals(fc, p2_test, "date")
    expect_identical(modeltime:::mdl_time_forecast_to_residuals(as.data.frame(fc), p2_test, "date"), res)
    grouped <- dplyr::group_by(dplyr::mutate(fc, g = 1), g)
    expect_identical(modeltime:::mdl_time_forecast_to_residuals(grouped, p2_test, "date"), res)
    expect_identical(res$.residuals, -1)
})

test_that("the verb fallbacks evaluate the expressions of the former verbs", {

    calib_tbl <- modeltime_calibrate(modeltime_table(p2_fit_lm), p2_test)

    # A table without .model fails in the forecast fallback's mutate(), and
    # dplyr names the expression in its error
    no_model <- calib_tbl
    no_model$.model <- NULL
    expect_error(
        suppressWarnings(modeltime_forecast(no_model, new_data = p2_test)),
        'purrr::map(results, "result")', fixed = TRUE
    )

    # A `.nested.col` column sends the tables to the fallbacks, which
    # evaluate their expressions among the columns of the table
    masked <- calib_tbl
    masked$.nested.col <- NA
    masked$forecasts   <- "x"
    masked$acc_tbls    <- "x"
    expect_identical(
        modeltime_forecast(masked, new_data = p2_test)$.value,
        modeltime_forecast(calib_tbl, new_data = p2_test)$.value
    )
    expect_identical(modeltime_accuracy(masked)$mae, modeltime_accuracy(calib_tbl)$mae)

    # Residuals of mismatched rows, with a date column named `actual`
    fc <- tibble::tibble(
        .key   = factor(c("actual", "actual", "prediction"), levels = c("actual", "prediction")),
        .index = p2_test$date[1:3],
        .value = c(1, 2, 3)
    )
    res <- modeltime:::mdl_time_forecast_to_residuals(fc, p2_test, "actual")
    expect_identical(res$actual, rep(p2_test$date[3], 2))
    expect_identical(res$.actual, c(1, 2))
    expect_identical(res$.residuals, c(-2, -1))
})


# P2-3: one prediction of the test split in nested fits ----

# Ids a and b (144 months: 132 for training, 12 for testing) and id c, too
# short for a split
p2_nested <- suppressWarnings(
    dplyr::bind_rows(p2_panel, dplyr::mutate(p2_tbl[1:10, ], id = "c")) %>%
        extend_timeseries(.id_var = id, .date_var = date, .length_future = 12) %>%
        nest_timeseries(.id_var = id, .length_future = 12) %>%
        split_nested_timeseries(.length_test = 12)
)

p2_nested_wflw <- function(...) {
    workflows::workflow() %>%
        workflows::add_recipe(
            recipes::recipe(value ~ date, data = p2_train) %>%
                recipes::step_mutate(t = as.numeric(date), ...) %>%
                recipes::step_rm(date)
        ) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm"))
}

p2_nested_models <- list(
    lm       = p2_nested_wflw(),
    # Its forge works on the training and test rows (132 and 12) but not on
    # all 144 rows of an id, which the test forecast takes the actual rows from
    fail_act = p2_nested_wflw(z = if (dplyr::n() > 140) stop("forge of all rows failed") else 1),
    # Fails on the test dates: calibration and test forecast
    fail_cal = p2_nested_wflw(z = if (min(date) >= as.Date("1960-01-01")) stop("no test dates") else 1),
    # Its forge draws random numbers, so each prediction differs
    noise    = p2_nested_wflw(noise = stats::rnorm(dplyr::n()))
)

# Counts parsnip::predict_numeric() calls: one per prediction of a parsnip
# model, also of the model inside a workflow
p2_count_predictions <- function(env = parent.frame()) {
    counter <- new.env()
    counter$n <- 0
    predict_numeric_orig <- parsnip::predict_numeric
    local_mocked_bindings(
        predict_numeric = function(...) {
            counter$n <- counter$n + 1
            predict_numeric_orig(...)
        },
        .package = "parsnip",
        .env = env
    )
    counter
}

# A nested fit result without the fitted models, the run time and the metric
# set (a new function in each call)
p2_nested_results <- function(x) {
    x$.modeltime_tables <- purrr::map(x$.modeltime_tables, function(tbl) {
        tbl$.model <- NULL
        tbl
    })
    attr(x, "time_elapsed") <- NULL
    attr(x, "metric_set")   <- NULL
    x
}

test_that("nested fit predicts the test split once per model", {

    counter <- p2_count_predictions()

    nested_fit <- suppressWarnings(modeltime_nested_fit(
        p2_nested, p2_nested_models$lm, p2_fit_lm
    ))

    # 2 ids with a split x 2 models: the test forecast reuses the predictions
    # of the calibration
    expect_equal(counter$n, 4)

    fc <- extract_nested_test_forecast(nested_fit)
    expect_equal(sum(fc$.key == "actual"), 2 * 144)
    expect_equal(sum(fc$.key == "prediction"), 2 * 2 * 12)
    for (id in c("a", "b")) {
        cal <- extract_nested_modeltime_table(nested_fit, which(nested_fit$id == id))$.calibration_data
        for (model_id in 1:2) {
            expect_equal(fc$.value[fc$id == id & fc$.model_id %in% model_id], cal[[model_id]]$.prediction)
        }
    }
    expect_null(modeltime:::prediction_reuse$entries)
})

test_that("reused predictions give the nested results of separate predictions", {

    m <- p2_nested_models
    model_lists <- list(
        mixed      = list(m$fail_act, m$lm, p2_fit_lm, m$fail_cal, m$noise),
        all_failed = list(m$fail_cal)
    )

    run <- function(models) {
        set.seed(42)
        res <- suppressWarnings(modeltime_nested_fit(
            p2_nested, model_list = models,
            conf_interval = 0.8, conf_method = "conformal_split"
        ))
        list(results = p2_nested_results(res), seed = .Random.seed)
    }
    run_without_reuse <- function(models) {
        local_mocked_bindings(local_prediction_reuse = function(frame = parent.frame()) invisible(NULL))
        run(models)
    }

    for (nm in names(model_lists)) {
        expect_identical(run(model_lists[[nm]]), run_without_reuse(model_lists[[nm]]), info = nm)
    }

    # Model 1 cannot forge all rows of an id: the actual rows come from model
    # 2. Model 4 fails calibration and test forecast. Id c has no split.
    res    <- run(model_lists$mixed)$results
    errors <- extract_nested_error_report(res)
    fc     <- extract_nested_test_forecast(res)

    expect_identical(errors$.stage[errors$id == "a"], c("calibration", "test_forecast", "test_forecast"))
    expect_identical(errors$.model_id[errors$id == "a"], c(4L, 1L, 4L))
    expect_identical(unique(errors$.stage[errors$id == "c"]), "fit")
    expect_equal(sum(fc$.key == "actual" & fc$id == "a"), 144)
    expect_identical(unique(fc$.model_id[fc$.key == "prediction"]), c(2L, 3L, 5L))
    expect_false(anyNA(fc$.conf_lo[fc$.key == "prediction"]))
})

test_that("a model whose forge draws random numbers predicts the test split again", {

    counter <- p2_count_predictions()

    set.seed(1)
    nested_fit <- modeltime_nested_fit(p2_nested[1, ], p2_nested_models$lm, p2_nested_models$noise)

    # lm once; the noise model in the calibration and again in the forecast
    expect_equal(counter$n, 3)

    cal <- nested_fit$.modeltime_tables[[1]]$.calibration_data
    fc  <- extract_nested_test_forecast(nested_fit)
    expect_equal(fc$.value[fc$.model_id %in% 1], cal[[1]]$.prediction)
    expect_false(isTRUE(all.equal(fc$.value[fc$.model_id %in% 2], cal[[2]]$.prediction)))
})

test_that("predictions are kept per model and new data object, only inside the scope", {

    counter <- new.env()
    counter$n <- 0
    compute <- function() {
        counter$n <- counter$n + 1
        counter$n
    }
    model_a <- list("a")
    model_b <- list("b")
    data_copy <- p2_test
    data_copy$value <- data_copy$value + 0

    # Outside the scope every call computes and nothing is kept
    expect_equal(reuse_predictions(model_a, p2_test, compute()), 1)
    expect_equal(reuse_predictions(model_a, p2_test, compute()), 2)
    expect_null(prediction_reuse$entries)

    scoped <- function() {
        local_prediction_reuse()
        out <- c(
            reuse_predictions(model_a, p2_test, compute()),
            reuse_predictions(model_a, p2_test, compute()),
            reuse_predictions(model_b, p2_test, compute()),
            # Equal data in another object is predicted again
            reuse_predictions(model_a, data_copy, compute())
        )
        inner <- function() {
            local_prediction_reuse()
            reuse_predictions(model_a, p2_test, compute())
        }
        c(out, inner(), reuse_predictions(model_a, p2_test, compute()), length(prediction_reuse$entries))
    }
    expect_equal(scoped(), c(3, 3, 4, 5, 6, 3, 3))
    expect_null(prediction_reuse$entries)

    # Errors and results that drew random numbers are not kept
    scoped_rng <- function() {
        local_prediction_reuse()
        first  <- reuse_predictions(model_a, p2_test, stats::runif(1))
        second <- reuse_predictions(model_a, p2_test, stats::runif(1))
        err    <- tryCatch(reuse_predictions(model_b, p2_test, stop("no prediction")), error = conditionMessage)
        list(first != second, err, length(prediction_reuse$entries))
    }
    expect_identical(scoped_rng(), list(TRUE, "no prediction", 0L))
})

test_that("the prediction reuse calls only packages that DESCRIPTION imports", {

    # modeltime_nested_fit() runs these functions for every id, so a package
    # they call must be installed with modeltime
    pkgs_used <- function(e) {
        if (!is.call(e)) return(character())
        out <- character()
        if (identical(e[[1]], quote(`::`)) || identical(e[[1]], quote(`:::`))) {
            out <- as.character(e[[2]])
        }
        c(out, unlist(lapply(as.list(e), pkgs_used)))
    }
    fns  <- list(nested_fit_id, local_prediction_reuse, reuse_predictions)
    used <- unique(unlist(lapply(fns, function(f) {
        c(pkgs_used(body(f)), unlist(lapply(formals(f), pkgs_used)))
    })))

    desc     <- utils::packageDescription("modeltime")
    deps     <- unlist(desc[c("Depends", "Imports")])
    imported <- trimws(sub("\\(.*$", "", unlist(strsplit(deps, ","))))
    base     <- rownames(utils::installed.packages(lib.loc = .Library, priority = "base"))

    expect_true("rlang" %in% used)
    # covr adds covr:::count() calls to every function when it measures coverage
    expect_equal(toString(setdiff(used, c(imported, base, "modeltime", "covr"))), "")
})

test_that("nested fit with reused predictions matches sequentially and in parallel", {

    skip_on_cran()
    skip_if_not_installed("future")
    skip_if_not_installed("doFuture")

    parallel_stop()
    withr::defer(parallel_stop())

    m      <- p2_nested_models
    models <- list(m$fail_act, m$lm, p2_fit_lm, m$fail_cal, m$noise)

    run <- function(cores) {
        set.seed(42)
        p2_nested_results(suppressWarnings(modeltime_nested_fit(
            p2_nested, model_list = models,
            control = control_nested_fit(allow_par = cores > 1, cores = cores)
        )))
    }

    expect_identical(run(2), run(1))
})
