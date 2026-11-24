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
