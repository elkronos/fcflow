context("P1 FIXES: FORECAST, CALIBRATE AND REFIT")

# Monthly series with a known date column
p1_tbl <- tibble::tibble(
    date  = seq(as.Date("1949-01-01"), by = "month", length.out = 144),
    value = as.numeric(datasets::AirPassengers)
)
p1_train <- dplyr::filter(p1_tbl, date <= as.Date("1958-12-01"))
p1_test  <- dplyr::filter(p1_tbl, date >= as.Date("1959-01-01"))

p1_fit_lm <- parsnip::linear_reg() %>%
    parsnip::set_engine("lm") %>%
    parsnip::fit(value ~ as.numeric(date), data = p1_train)


# P1-35: input validation and error causes ----

test_that("modeltime_forecast() rejects a vector conf_method and suggests a proportion", {

    calib_tbl <- modeltime_table(p1_fit_lm) %>% modeltime_calibrate(p1_test)

    expect_error(
        modeltime_forecast(calib_tbl, new_data = p1_test, conf_method = c("conformal_default", "conformal_split")),
        "must be a single string"
    )
    expect_error(
        modeltime_forecast(calib_tbl, new_data = p1_test, conf_method = "conformal"),
        "must be one of"
    )
    expect_error(
        modeltime_forecast(calib_tbl, new_data = p1_test, conf_interval = 95),
        "conf_interval = 0.95"
    )
})

test_that("conf_interval = 100 does not suggest another invalid value", {

    calib_tbl <- modeltime_table(p1_fit_lm) %>% modeltime_calibrate(p1_test)

    err <- tryCatch(
        modeltime_forecast(calib_tbl, new_data = p1_test, conf_interval = 100),
        error = function(e) e
    )
    expect_match(conditionMessage(err), "single proportion between 0 and 1")
    expect_false(grepl("Did you mean", conditionMessage(err)))

    expect_error(
        modeltime_forecast(calib_tbl, new_data = p1_test, conf_interval = 99.5),
        "conf_interval = 0.995"
    )
})

test_that("modeltime_calibrate() reports a bad id clearly", {

    model_tbl <- modeltime_table(p1_fit_lm)

    expect_error(
        modeltime_calibrate(model_tbl, p1_test, id = "nope"),
        "not a valid column name in `new_data`"
    )
    expect_error(
        modeltime_calibrate(model_tbl, dplyr::mutate(p1_test, a = 1, b = 2), id = c("a", "b")),
        "quoted character string"
    )
    expect_error(
        modeltime_calibrate(model_tbl, p1_test, id = some_unquoted_column),
        "quoted character string"
    )
})

test_that("forecast errors keep the underlying error", {

    calib_tbl <- modeltime_table(p1_fit_lm) %>% modeltime_calibrate(p1_test)

    # The cause from future_frame() is kept instead of a generic message.
    # Calibration data without a date column cannot be extended.
    err <- tryCatch(
        suppressWarnings(mdl_time_forecast(
            calib_tbl$.model[[1]], tibble::tibble(x = 1:3), h = 3
        )),
        error = function(e) e
    )
    expect_s3_class(err, "rlang_error")
    expect_false(is.null(err$parent))
    expect_match(conditionMessage(err), "has failed")
})


# P1-24: recalibrating a refit table ----

test_that("modeltime_calibrate() warns when new_data was used by modeltime_refit()", {

    calib_tbl <- modeltime_table(p1_fit_lm) %>% modeltime_calibrate(p1_test)
    refit_tbl <- calib_tbl %>% modeltime_refit(p1_tbl)

    refit_info <- attr(refit_tbl, "modeltime_refit")
    expect_equal(refit_info$index_range, range(p1_tbl$date))
    expect_true(refit_info$calibration_before_refit)

    # The test split is now inside the refit data
    expect_warning(
        recal_tbl <- modeltime_calibrate(refit_tbl, p1_test),
        "24 of 24 rows of `new_data` fall within the data passed to modeltime_refit"
    )
    expect_false(attr(recal_tbl, "modeltime_refit")$calibration_before_refit)

    # Data after the refit data is fine
    later_tbl <- tibble::tibble(
        date  = seq(as.Date("1961-01-01"), by = "month", length.out = 6),
        value = c(420, 400, 450, 470, 480, 520)
    )
    expect_warning(modeltime_calibrate(refit_tbl, later_tbl), NA)

    # A refit on the training data only does not warn about the test data
    train_refit_tbl <- calib_tbl %>% modeltime_refit(p1_train)
    expect_warning(modeltime_calibrate(train_refit_tbl, p1_test), NA)
})

test_that("the refit overlap warning compares panel rows with their own series", {

    # Series a ends a year before series b
    dates <- seq(as.Date("2010-01-01"), by = "month", length.out = 120)
    panel_tbl <- dplyr::bind_rows(
        tibble::tibble(date = dates[1:108], id = "a", value = 100 + seq_len(108)),
        tibble::tibble(date = dates,        id = "b", value = 300 + seq_len(120))
    )
    fit_panel <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ as.numeric(date), data = panel_tbl)
    refit_tbl <- modeltime_table(fit_panel) %>% modeltime_refit(panel_tbl)

    series_ranges <- attr(refit_tbl, "modeltime_refit")$series_ranges
    expect_equal(series_ranges$id$max, c(dates[108], dates[120]))

    # New rows of series a fall inside the dates of series b only
    new_a <- tibble::tibble(date = dates[109:120], id = "a", value = 208 + seq_len(12))
    expect_warning(modeltime_calibrate(refit_tbl, new_a, id = "id"), NA)
    expect_warning(modeltime_calibrate(refit_tbl, new_a), NA)

    # A series that was not in the refit data
    expect_warning(modeltime_calibrate(refit_tbl, dplyr::mutate(new_a, id = "c")), NA)

    # Rows of series b were in the refit data
    old_b <- dplyr::filter(panel_tbl, id == "b", date >= dates[109])
    expect_warning(
        modeltime_calibrate(refit_tbl, dplyr::bind_rows(new_a, old_b), id = "id"),
        "12 of 24 rows of `new_data` fall within"
    )

    # Numeric ids, as read.csv (integer) and readr (double) return them. The
    # refit data has double ids and the calibration data has integer ids.
    for (ids in list(c(1, 2), c(1e5, 2e5))) {
        num_tbl <- dplyr::mutate(panel_tbl, id = ifelse(id == "a", ids[1], ids[2]))
        num_refit_tbl <- modeltime_table(fit_panel) %>% modeltime_refit(num_tbl)
        expect_named(attr(num_refit_tbl, "modeltime_refit")$series_ranges, "id")

        new_1 <- dplyr::mutate(new_a, id = as.integer(ids[1]))
        expect_warning(modeltime_calibrate(num_refit_tbl, new_1, id = "id"), NA)

        old_2 <- dplyr::filter(num_tbl, id == ids[2], date >= dates[109]) %>%
            dplyr::mutate(id = as.integer(id))
        expect_warning(
            modeltime_calibrate(num_refit_tbl, dplyr::bind_rows(new_1, old_2), id = "id"),
            "12 of 24 rows of `new_data` fall within"
        )
    }
})

test_that("refit series ranges stay fast with many whole-number columns", {

    skip_on_cran()

    # Lag and count columns of whole numbers count as keys. Grouping each one
    # took several seconds here; sorting takes a fraction of a second.
    set.seed(1)
    lag_tbl <- tibble::tibble(
        id   = rep(sprintf("S%02d", 1:40), each = 1000),
        date = rep(seq(as.Date("2015-01-01"), by = "day", length.out = 1000), 40)
    )
    for (k in 1:8) lag_tbl[[paste0("lag", k)]] <- sample.int(15000L, nrow(lag_tbl), replace = TRUE)
    lag_tbl$lag8[1:10] <- NA

    elapsed <- system.time(ranges <- refit_series_ranges(lag_tbl))[["elapsed"]]
    expect_lt(elapsed, 2)

    expect_named(ranges, c("id", paste0("lag", 1:8)))
    for (col in c("id", "lag1", "lag8")) {
        x    <- lag_tbl[[col]]
        keep <- !is.na(x)
        day  <- as.numeric(lag_tbl$date[keep])
        expected <- tibble::tibble(
            value = refit_key_string(sort(unique(x[keep]))),
            min   = as.Date(as.vector(tapply(day, x[keep], min)), origin = "1970-01-01"),
            max   = as.Date(as.vector(tapply(day, x[keep], max)), origin = "1970-01-01")
        )
        got <- dplyr::arrange(ranges[[col]], match(value, expected$value))
        expect_equal(got, expected)
    }

    # -0 and 0 are the same number and share a key
    expect_equal(refit_key_string(c(-0, 0, 1e5, NA)), c("0", "0", "100000", NA))
})

test_that("accuracy and residuals note a calibration made before the refit", {

    rlang::local_options(rlib_message_verbosity = "verbose")

    calib_tbl <- modeltime_table(p1_fit_lm) %>% modeltime_calibrate(p1_test)
    refit_tbl <- calib_tbl %>% modeltime_refit(p1_tbl)

    expect_message(modeltime_accuracy(refit_tbl), "made before modeltime_refit")
    expect_message(modeltime_residuals(refit_tbl), "made before modeltime_refit")

    # No note before a refit, or once the refit table is calibrated again
    expect_message(modeltime_accuracy(calib_tbl), NA)
    recal_tbl <- suppressWarnings(modeltime_calibrate(refit_tbl, p1_test))
    expect_message(modeltime_accuracy(recal_tbl), NA)
    expect_message(modeltime_residuals(recal_tbl), NA)
})


# P1-28: h after a refit, and h together with new_data ----

test_that("modeltime_forecast() rejects new_data and h together", {

    calib_tbl <- modeltime_table(p1_fit_lm) %>% modeltime_calibrate(p1_test)

    expect_error(
        modeltime_forecast(calib_tbl, new_data = p1_test, h = 12),
        "either `new_data` or `h`, not both"
    )
})

test_that("h tells the user when the forecast overlaps observed or refit data", {

    # Calibrated on 1959 only, then refit on data through 1960
    calib_tbl <- modeltime_table(p1_fit_lm) %>%
        modeltime_calibrate(dplyr::filter(p1_test, date <= as.Date("1959-12-01")))
    refit_tbl <- calib_tbl %>% modeltime_refit(p1_tbl)

    expect_message(
        fcast_tbl <- modeltime_forecast(refit_tbl, h = 3),
        "calibration data, which ends on 1959-12-01"
    )
    expect_equal(fcast_tbl$.index[1], as.Date("1960-01-01"))
    expect_message(modeltime_forecast(refit_tbl, h = 3), "The refit data ends on 1960-12-01")

    expect_message(
        modeltime_forecast(calib_tbl, h = 3, actual_data = p1_tbl),
        "`actual_data` ends on 1960-12-01"
    )

    # No message when the data end with the calibration data
    expect_message(
        modeltime_forecast(calib_tbl, h = 3, actual_data = dplyr::filter(p1_tbl, date <= as.Date("1959-12-01"))),
        NA
    )
})


# P1-40: forecast edge cases ----

test_that("modeltime_forecast() stops on repeated model ids", {

    calib_tbl <- modeltime_table(p1_fit_lm) %>% modeltime_calibrate(p1_test)

    expect_error(
        modeltime_forecast(dplyr::bind_rows(calib_tbl, calib_tbl), new_data = p1_test),
        "these ids are repeated"
    )
})

test_that("keep_data matches rows that a recipe dropped or reordered", {

    set.seed(123)
    xreg_tbl  <- dplyr::mutate(p1_tbl, x = stats::rnorm(dplyr::n()))
    train_tbl <- dplyr::filter(xreg_tbl, date <= as.Date("1958-12-01"))
    test_tbl  <- dplyr::filter(xreg_tbl, date >= as.Date("1959-01-01")) %>%
        dplyr::mutate(
            x    = ifelse(dplyr::row_number() == 2, NA, x),
            note = ifelse(dplyr::row_number() == 5, NA, "a")
        )
    lm_spec <- parsnip::linear_reg() %>% parsnip::set_engine("lm")

    # Date kept as a predictor, row 2 dropped by step_naomit()
    wflw_date <- workflows::workflow() %>%
        workflows::add_recipe(
            recipes::recipe(value ~ date + x, train_tbl) %>%
                recipes::step_naomit(x, skip = FALSE)
        ) %>%
        workflows::add_model(lm_spec) %>%
        parsnip::fit(train_tbl)

    fcast_tbl <- modeltime_table(wflw_date) %>%
        modeltime_forecast(new_data = test_tbl, keep_data = TRUE)

    expect_equal(nrow(fcast_tbl), 23)
    expect_equal(fcast_tbl$.index, fcast_tbl$date)
    expect_false(as.Date("1959-02-01") %in% fcast_tbl$date)

    # No date predictor, and NA in a column the recipe does not use
    wflw_nodate <- workflows::workflow() %>%
        workflows::add_recipe(
            recipes::recipe(value ~ date + x, train_tbl) %>%
                recipes::step_mutate(t = as.numeric(date)) %>%
                recipes::step_naomit(x, skip = FALSE) %>%
                recipes::step_rm(date)
        ) %>%
        workflows::add_model(lm_spec) %>%
        parsnip::fit(train_tbl)

    fcast_tbl <- modeltime_table(wflw_nodate) %>%
        modeltime_forecast(new_data = test_tbl, keep_data = TRUE)

    expect_equal(nrow(fcast_tbl), 23)
    expect_equal(fcast_tbl$.index, fcast_tbl$date)

    # Rows reordered by the recipe
    wflw_arrange <- workflows::workflow() %>%
        workflows::add_recipe(
            recipes::recipe(value ~ date + x, train_tbl) %>%
                recipes::step_arrange(dplyr::desc(date), skip = FALSE)
        ) %>%
        workflows::add_model(lm_spec) %>%
        parsnip::fit(train_tbl)

    test_full <- dplyr::filter(xreg_tbl, date >= as.Date("1959-01-01"))
    fcast_tbl <- modeltime_table(wflw_arrange) %>%
        modeltime_forecast(new_data = test_full, actual_data = test_full, keep_data = TRUE)

    expect_equal(fcast_tbl$.index, fcast_tbl$date)
    actual_tbl <- dplyr::filter(fcast_tbl, .key == "actual")
    expect_equal(actual_tbl$.value, actual_tbl$value)
    pred_tbl <- dplyr::filter(fcast_tbl, .key == "prediction")
    expect_equal(
        pred_tbl$.value,
        unname(stats::predict(wflw_arrange, test_full)$.pred)[match(pred_tbl$date, rev(test_full$date))]
    )
})

test_that("a recipe that reorders rows and removes the date keeps forecasts on their dates", {

    lm_spec <- parsnip::linear_reg() %>% parsnip::set_engine("lm")
    test_6  <- p1_test[1:6, ]

    fit_rec <- function(rec) {
        workflows::workflow() %>%
            workflows::add_recipe(rec) %>%
            workflows::add_model(lm_spec) %>%
            parsnip::fit(p1_train)
    }
    # The model is linear in the date, so each forecast follows from its .index
    lm_at <- function(wflw, dates) {
        fit <- workflows::extract_fit_parsnip(wflw)
        unname(stats::predict(fit, tibble::tibble(t = as.numeric(dates)))$.pred)
    }

    wflw_desc <- fit_rec(
        recipes::recipe(value ~ date, p1_train) %>%
            recipes::step_arrange(dplyr::desc(date), skip = FALSE) %>%
            recipes::step_mutate(t = as.numeric(date)) %>%
            recipes::step_rm(date)
    )

    fcast_tbl <- modeltime_table(wflw_desc) %>%
        modeltime_forecast(new_data = test_6, actual_data = test_6, keep_data = TRUE)

    expect_equal(fcast_tbl$.index, fcast_tbl$date)
    pred_tbl <- dplyr::filter(fcast_tbl, .key == "prediction")
    expect_equal(pred_tbl$.value, lm_at(wflw_desc, pred_tbl$.index))
    actual_tbl <- dplyr::filter(fcast_tbl, .key == "actual")
    expect_equal(actual_tbl$.value, actual_tbl$value)

    # Without keep_data and without the outcome in new_data
    fcast_tbl <- modeltime_table(wflw_desc) %>%
        modeltime_forecast(new_data = dplyr::select(test_6, date))
    expect_equal(fcast_tbl$.value, lm_at(wflw_desc, fcast_tbl$.index))

    # A transformed outcome still carries the row numbers when the transform
    # keeps their order
    wflw_log_asc <- fit_rec(
        recipes::recipe(value ~ date, p1_train) %>%
            recipes::step_log(value) %>%
            recipes::step_arrange(date) %>%
            recipes::step_mutate(t = as.numeric(date)) %>%
            recipes::step_rm(date)
    )
    fcast_tbl <- modeltime_table(wflw_log_asc) %>%
        modeltime_forecast(new_data = test_6, keep_data = TRUE)
    expect_equal(fcast_tbl$.value, lm_at(wflw_log_asc, fcast_tbl$.index))

    wflw_log_desc <- fit_rec(
        recipes::recipe(value ~ date, p1_train) %>%
            recipes::step_log(value) %>%
            recipes::step_arrange(dplyr::desc(date)) %>%
            recipes::step_mutate(t = as.numeric(date)) %>%
            recipes::step_rm(date)
    )
    fcast_tbl <- modeltime_table(wflw_log_desc) %>%
        modeltime_forecast(new_data = test_6, keep_data = TRUE)
    expect_equal(fcast_tbl$.value, lm_at(wflw_log_desc, fcast_tbl$.index))
    expect_equal(fcast_tbl$.index, fcast_tbl$date)

    # Reordered rows that cannot be matched stop the forecast. The outcome
    # transform does not keep the order of the row numbers.
    wflw_cos_desc <- fit_rec(
        recipes::recipe(value ~ date, p1_train) %>%
            recipes::step_mutate(value = cos(value)) %>%
            recipes::step_arrange(dplyr::desc(date)) %>%
            recipes::step_mutate(t = as.numeric(date)) %>%
            recipes::step_rm(date)
    )
    expect_error(
        modeltime_table(wflw_cos_desc) %>% modeltime_forecast(new_data = test_6),
        "added, removed or reordered"
    )
})

test_that("calibration keeps rows reordered by a recipe on their dates and ids", {

    lm_spec <- parsnip::linear_reg() %>% parsnip::set_engine("lm")

    # Single series, sorted backwards and without the date
    test_6 <- p1_test[1:6, ]
    wflw_desc <- workflows::workflow() %>%
        workflows::add_recipe(
            recipes::recipe(value ~ date, p1_train) %>%
                recipes::step_arrange(dplyr::desc(date), skip = FALSE) %>%
                recipes::step_mutate(t = as.numeric(date)) %>%
                recipes::step_rm(date)
        ) %>%
        workflows::add_model(lm_spec) %>%
        parsnip::fit(p1_train)

    cal_data <- modeltime_table(wflw_desc) %>%
        modeltime_calibrate(test_6) %>%
        dplyr::pull(.calibration_data) %>%
        purrr::pluck(1)

    lm_at <- unname(stats::predict(
        workflows::extract_fit_parsnip(wflw_desc),
        tibble::tibble(t = as.numeric(cal_data$date))
    )$.pred)
    expect_equal(cal_data$.actual, test_6$value[match(cal_data$date, test_6$date)])
    expect_equal(cal_data$.prediction, lm_at)

    # Panel data in id order, which step_arrange(date) interleaves. Series b
    # is ten times larger than series a.
    dates <- seq(as.Date("2015-01-01"), by = "month", length.out = 60)
    panel_tbl <- dplyr::bind_rows(
        tibble::tibble(id = "a", date = dates, value = 100 + seq_along(dates)),
        tibble::tibble(id = "b", date = dates, value = 1000 + 10 * seq_along(dates))
    )
    train_tbl <- dplyr::filter(panel_tbl, date <  as.Date("2019-01-01"))
    test_tbl  <- dplyr::filter(panel_tbl, date >= as.Date("2019-01-01"))

    check_panel <- function(rec, outcome_fn = identity) {
        wflw <- workflows::workflow() %>%
            workflows::add_recipe(rec) %>%
            workflows::add_model(lm_spec) %>%
            parsnip::fit(train_tbl)

        # Expected predictions, from rows already in the order of the recipe.
        # The outcome is forged too, for recipes that transform it.
        sorted_tbl <- dplyr::arrange(test_tbl, date)
        sorted_forged <- hardhat::forge(sorted_tbl, workflows::extract_mold(wflw)$blueprint, outcomes = TRUE)
        sorted_tbl$.pred <- stats::predict(workflows::extract_fit_parsnip(wflw), sorted_forged$predictors)$.pred

        calib_tbl <- modeltime_table(wflw) %>% modeltime_calibrate(test_tbl, id = "id")
        cal_data <- calib_tbl$.calibration_data[[1]] %>%
            dplyr::left_join(sorted_tbl, by = c("date", "id"))
        expect_equal(cal_data$.actual, outcome_fn(cal_data$value))
        expect_equal(cal_data$.prediction, cal_data$.pred)

        fcast_tbl <- modeltime_forecast(calib_tbl, new_data = test_tbl, conf_by_id = TRUE) %>%
            dplyr::left_join(sorted_tbl, by = c(".index" = "date", "id"))
        expect_equal(fcast_tbl$.value, fcast_tbl$.pred)
    }

    # Date kept as a predictor, so the sorted dates repeat
    check_panel(
        recipes::recipe(value ~ date + id, train_tbl) %>%
            recipes::step_arrange(date, skip = FALSE) %>%
            recipes::step_dummy(id)
    )

    # Date removed
    check_panel(
        recipes::recipe(value ~ date + id, train_tbl) %>%
            recipes::step_arrange(date, skip = FALSE) %>%
            recipes::step_mutate(t = as.numeric(date)) %>%
            recipes::step_rm(date) %>%
            recipes::step_dummy(id)
    )

    # Outcome on the log scale, which changes the row numbers it carries
    check_panel(
        recipes::recipe(value ~ date + id, train_tbl) %>%
            recipes::step_log(value, skip = FALSE) %>%
            recipes::step_arrange(date, skip = FALSE) %>%
            recipes::step_dummy(id),
        outcome_fn = log
    )

    # Rows that cannot be matched stop calibration with id, with a message
    # that does not refer to keep_data
    wflw_cos <- workflows::workflow() %>%
        workflows::add_recipe(
            recipes::recipe(value ~ date + id, train_tbl) %>%
                recipes::step_mutate(value = cos(value)) %>%
                recipes::step_arrange(date, skip = FALSE) %>%
                recipes::step_dummy(id)
        ) %>%
        workflows::add_model(lm_spec) %>%
        parsnip::fit(train_tbl)
    msgs <- character(0)
    err  <- NULL
    utils::capture.output({
        err <- tryCatch(
            withCallingHandlers(
                modeltime_table(wflw_cos) %>% modeltime_calibrate(test_tbl, id = "id", quiet = FALSE),
                message = function(m) {
                    msgs <<- c(msgs, conditionMessage(m))
                    invokeRestart("muffleMessage")
                }
            ),
            error = function(e) e
        )
    })
    expect_s3_class(err, "error")
    expect_match(conditionMessage(err), "All models failed")
    expect_true(any(grepl("could not match the calibration rows", msgs)))
    expect_false(any(grepl("keep_data", msgs)))

    # A column of new_data named like a forecast column keeps the ids in place
    fit_panel <- lm_spec %>% parsnip::fit(value ~ as.numeric(date) + id, data = train_tbl)
    cal_data <- modeltime_table(fit_panel) %>%
        modeltime_calibrate(dplyr::mutate(test_tbl, .value = 1), id = "id") %>%
        dplyr::pull(.calibration_data) %>%
        purrr::pluck(1)
    expect_equal(cal_data$id, test_tbl$id)
    expect_equal(cal_data$.actual, test_tbl$value)
})

test_that("a recipe that changes the dates keeps each row with its id", {

    lm_spec <- parsnip::linear_reg() %>% parsnip::set_engine("lm")
    days    <- seq(as.POSIXct("2023-01-01", tz = "UTC"), by = "day", length.out = 40)
    cutoff  <- as.POSIXct("2023-01-31", tz = "UTC")

    # Two meters read once a day; the recipe floors each reading to its day.
    # m2 is read between 6 and 9 am.
    make_panel <- function(m1_hours) {
        dplyr::bind_rows(
            tibble::tibble(id = "m1", time = days + m1_hours * 3600, value = 50 + seq_along(days)),
            tibble::tibble(
                id    = "m2",
                time  = days + rep_len(6:9, 40) * 3600,
                value = 500 + 2 * seq_along(days) + rep_len(c(0, 1), 40)
            )
        )
    }

    check_panel <- function(panel_tbl, drop_row = FALSE) {
        train_tbl <- dplyr::filter(panel_tbl, time <  cutoff)
        test_tbl  <- dplyr::filter(panel_tbl, time >= cutoff) %>%
            dplyr::mutate(x = ifelse(drop_row & dplyr::row_number() == 3, NA, 1))

        rec <- recipes::recipe(value ~ time + id + x, dplyr::mutate(train_tbl, x = 1)) %>%
            recipes::step_mutate(time = lubridate::floor_date(time, "day")) %>%
            recipes::step_naomit(x, skip = FALSE) %>%
            recipes::step_rm(x) %>%
            recipes::step_dummy(id)
        wflw <- workflows::workflow() %>%
            workflows::add_recipe(rec) %>%
            workflows::add_model(lm_spec) %>%
            parsnip::fit(dplyr::mutate(train_tbl, x = 1))

        kept_tbl <- dplyr::filter(test_tbl, !is.na(x))
        expected <- unname(stats::predict(wflw, kept_tbl)$.pred)

        # Calibration fills the predictors of the actual rows, so it is not
        # checked with a dropped row
        if (!drop_row) {
            cal_data <- modeltime_table(wflw) %>%
                modeltime_calibrate(test_tbl, id = "id") %>%
                dplyr::pull(.calibration_data) %>%
                purrr::pluck(1)
            expect_equal(cal_data$id, test_tbl$id)
            expect_equal(cal_data$.actual, test_tbl$value)
            expect_equal(cal_data$.prediction, expected)
        }

        fcast_tbl <- modeltime_table(wflw) %>%
            modeltime_forecast(new_data = test_tbl, keep_data = TRUE)
        expect_equal(fcast_tbl$id, kept_tbl$id)
        expect_equal(fcast_tbl$time, kept_tbl$time)
        expect_equal(fcast_tbl$.value, expected)
    }

    # Both meters read after midnight: no floored date is in new_data
    check_panel(make_panel(rep_len(c(7, 8), 40)))

    # m1 read at midnight: every floored date of m2 is a date of m1
    check_panel(make_panel(0))

    # The same with a row dropped by the recipe
    check_panel(make_panel(0), drop_row = TRUE)

    # A predictor computed from the outcome stops the row numbers from
    # passing through the recipe. The rows of m2 must not be matched to the
    # rows of m1 that have their floored dates.
    panel_tbl <- make_panel(0)
    train_tbl <- dplyr::filter(panel_tbl, time <  cutoff)
    test_tbl  <- dplyr::filter(panel_tbl, time >= cutoff)
    wflw_high <- workflows::workflow() %>%
        workflows::add_recipe(
            recipes::recipe(value ~ time + id, train_tbl) %>%
                recipes::step_mutate(
                    time = lubridate::floor_date(time, "day"),
                    high = as.numeric(value > 70)
                ) %>%
                recipes::step_dummy(id)
        ) %>%
        workflows::add_model(lm_spec) %>%
        parsnip::fit(train_tbl)
    expect_error(
        modeltime_table(wflw_high) %>% modeltime_forecast(new_data = test_tbl, keep_data = TRUE),
        "could not match the forecast rows"
    )
})

test_that("step_sample() rows are matched only by a date with unique values", {

    withr::local_seed(1)
    lm_spec <- parsnip::linear_reg() %>% parsnip::set_engine("lm")
    fit_rec <- function(rec) {
        workflows::workflow() %>%
            workflows::add_recipe(rec) %>%
            workflows::add_model(lm_spec) %>%
            parsnip::fit(p1_train)
    }

    # Date kept as a predictor: the sampled rows are matched by date
    wflw_date <- fit_rec(
        recipes::recipe(value ~ date, p1_train) %>%
            recipes::step_sample(size = 6, skip = FALSE)
    )
    fcast_tbl <- modeltime_table(wflw_date) %>%
        modeltime_forecast(new_data = p1_test, keep_data = TRUE)
    expect_equal(nrow(fcast_tbl), 6)
    expect_equal(fcast_tbl$.index, fcast_tbl$date)

    # Date removed: a second run of the recipe draws other rows, so the row
    # numbers cannot be passed through it
    wflw_nodate <- fit_rec(
        recipes::recipe(value ~ date, p1_train) %>%
            recipes::step_sample(size = 6, skip = FALSE) %>%
            recipes::step_mutate(t = as.numeric(date)) %>%
            recipes::step_rm(date)
    )
    expect_error(
        modeltime_table(wflw_nodate) %>% modeltime_forecast(new_data = p1_test, keep_data = TRUE),
        "added, removed or reordered"
    )
})

test_that("rows sorted by step_ts_pad() keep their dates with a log outcome", {

    # new_data out of date order; step_ts_pad() sorts it and adds no rows
    test_mixed <- p1_test[c(3, 1, 2, 6, 5, 4), ]
    wflw_pad_log <- workflows::workflow() %>%
        workflows::add_recipe(
            recipes::recipe(value ~ date, p1_train) %>%
                timetk::step_ts_pad(date, by = "month", skip = FALSE) %>%
                recipes::step_log(value, skip = FALSE)
        ) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        parsnip::fit(p1_train)

    fcast_tbl <- modeltime_table(wflw_pad_log) %>%
        modeltime_forecast(new_data = test_mixed, keep_data = TRUE)
    expect_equal(fcast_tbl$.index, fcast_tbl$date)
})

test_that("keep_data names added rows when it cannot match them", {

    wflw_pad <- workflows::workflow() %>%
        workflows::add_recipe(
            recipes::recipe(value ~ date, p1_train) %>%
                timetk::step_ts_pad(date, by = "month", skip = FALSE) %>%
                recipes::step_impute_mean(value, skip = TRUE)
        ) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        parsnip::fit(p1_train)

    # March is missing, and the recipe pads it back
    test_gap <- p1_test[c(1, 2, 4, 5, 6), ]

    expect_equal(nrow(modeltime_table(wflw_pad) %>% modeltime_forecast(new_data = test_gap)), 6)
    expect_error(
        modeltime_table(wflw_pad) %>% modeltime_forecast(new_data = test_gap, keep_data = TRUE),
        "removed, added or reordered rows"
    )
})

test_that("predictors computed from a missing outcome stop the forecast", {

    wflw_lag <- workflows::workflow() %>%
        workflows::add_recipe(
            recipes::recipe(value ~ date, p1_tbl) %>%
                recipes::step_lag(value, lag = 1) %>%
                recipes::step_naomit(lag_1_value, skip = TRUE) %>%
                recipes::step_rm(date)
        ) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        parsnip::fit(p1_tbl)

    future_tbl <- timetk::future_frame(p1_tbl, .date_var = date, .length_out = 3)

    expect_error(
        modeltime_table(wflw_lag) %>% modeltime_forecast(new_data = future_tbl),
        "computes predictors from the outcome"
    )

    # With the outcome in new_data the recipe runs as before
    fcast_tbl <- modeltime_table(wflw_lag) %>% modeltime_forecast(new_data = p1_test)
    expect_equal(nrow(fcast_tbl), nrow(p1_test))

    # A recipe that does not use the outcome is unaffected
    fcast_tbl <- modeltime_table(p1_fit_lm) %>% modeltime_forecast(new_data = future_tbl)
    expect_equal(nrow(fcast_tbl), 3)
})

test_that("conf_by_id on an uncalibrated table returns plain forecasts", {

    fcast_tbl <- modeltime_table(p1_fit_lm) %>%
        modeltime_forecast(new_data = dplyr::mutate(p1_test, id = "a"), conf_by_id = TRUE)

    expect_equal(names(fcast_tbl), c(".model_id", ".model_desc", ".key", ".index", ".value"))
    expect_false(attr(fcast_tbl, "conf_by_id"))
})

test_that("workflows with a tailor postprocessor are rejected", {

    wflw_fit <- workflows::workflow() %>%
        workflows::add_formula(value ~ as.numeric(date)) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        parsnip::fit(p1_train)

    # Stand-in for workflows::add_tailor(), which needs workflows >= 1.2.0
    wflw_fit$post$actions$tailor <- structure(list(tailor = NULL), class = c("action_tailor", "action_post", "action"))

    expect_error(
        modeltime_table(wflw_fit) %>% modeltime_forecast(new_data = p1_test),
        "tailor postprocessor"
    )
})


# P1-6: actuals cleaned by the recipe ----

test_that("recipe steps that clean the outcome of new data are reported", {

    test_spike <- p1_test %>% dplyr::mutate(value = ifelse(dplyr::row_number() == 6, 5000, value))
    lm_spec <- parsnip::linear_reg() %>% parsnip::set_engine("lm")

    fit_with <- function(rec) {
        workflows::workflow() %>%
            workflows::add_recipe(rec) %>%
            workflows::add_model(lm_spec) %>%
            parsnip::fit(p1_train)
    }
    base_rec <- recipes::recipe(value ~ date, p1_train) %>%
        recipes::step_mutate(t = as.numeric(date))

    wflw_clean <- fit_with(
        base_rec %>% timetk::step_ts_clean(value, period = 12) %>% recipes::step_rm(date)
    )

    expect_warning(
        calib_tbl <- modeltime_table(p1_fit_lm, wflw_clean) %>% modeltime_calibrate(test_spike),
        "Model 2: step_ts_clean\\(\\) changed 1 of 24 values"
    )
    # The cleaned value is what the calibration holds
    expect_true(calib_tbl$.calibration_data[[2]]$.actual[6] < 5000)

    expect_warning(
        modeltime_table(wflw_clean) %>% modeltime_forecast(new_data = test_spike, actual_data = test_spike),
        "The actual data rows of the forecast show the processed outcome"
    )

    # Without the spike the cleaning step changes nothing, so there is no warning
    expect_warning(modeltime_table(wflw_clean) %>% modeltime_calibrate(p1_test), NA)

    # Imputing a missing test value is reported too
    test_gap <- test_spike %>% dplyr::mutate(value = ifelse(dplyr::row_number() == 2, NA, value))
    wflw_impute <- fit_with(
        base_rec %>% recipes::step_impute_mean(value) %>% recipes::step_rm(date)
    )
    expect_warning(
        modeltime_table(wflw_impute) %>% modeltime_calibrate(test_gap),
        "step_impute_mean\\(\\) changed 1 of 24 values"
    )

    # skip = TRUE keeps the observed actuals and does not warn
    wflw_skip <- fit_with(
        base_rec %>% timetk::step_ts_clean(value, period = 12, skip = TRUE) %>% recipes::step_rm(date)
    )
    expect_warning(
        calib_skip <- modeltime_table(wflw_skip) %>% modeltime_calibrate(test_spike),
        NA
    )
    expect_equal(calib_skip$.calibration_data[[1]]$.actual, test_spike$value)

    # Invertible transforms and steps that only read the outcome are not reported
    wflw_log <- fit_with(
        base_rec %>% recipes::step_log(value) %>% recipes::step_rm(date)
    )
    expect_warning(modeltime_table(wflw_log) %>% modeltime_calibrate(test_spike), NA)
    expect_equal(outcome_cleaning_steps(wflw_log), character(0))
})

test_that("the outcome cleaning warning reports only actual values the steps changed", {

    lm_spec <- parsnip::linear_reg() %>% parsnip::set_engine("lm")

    train_na <- p1_train
    train_na$value[c(5, 40)] <- NA
    test_na <- p1_test
    test_na$value[c(3, 10)] <- NA

    fit_with <- function(rec, data = train_na) {
        workflows::workflow() %>%
            workflows::add_recipe(rec) %>%
            workflows::add_model(lm_spec) %>%
            parsnip::fit(data)
    }
    impute_rec <- recipes::recipe(value ~ date, train_na) %>%
        recipes::step_impute_linear(value, impute_with = recipes::imp_vars(date)) %>%
        recipes::step_mutate(t = as.numeric(date))

    wflw_impute <- fit_with(impute_rec %>% recipes::step_rm(date))

    # NA only in the training outcome: the test actuals are the observed values
    expect_warning(
        calib_tbl <- modeltime_table(wflw_impute) %>% modeltime_calibrate(p1_test),
        NA
    )
    expect_equal(calib_tbl$.calibration_data[[1]]$.actual, p1_test$value)
    expect_warning(
        modeltime_table(wflw_impute) %>% modeltime_forecast(new_data = p1_test, actual_data = p1_test),
        NA
    )

    # NA in the test outcome: the warning names the step and counts the imputed values
    expect_warning(
        modeltime_table(wflw_impute) %>% modeltime_calibrate(test_na),
        "Model 1: step_impute_linear\\(\\) changed 2 of 24 values"
    )
    expect_warning(
        modeltime_table(wflw_impute) %>% modeltime_forecast(new_data = p1_test, actual_data = test_na),
        "Model 1: step_impute_linear\\(\\) changed 2 of 24 values"
    )

    # A log outcome differs from the observed values, but only the imputation counts
    wflw_log <- fit_with(impute_rec %>% recipes::step_log(value) %>% recipes::step_rm(date))
    expect_warning(modeltime_table(wflw_log) %>% modeltime_calibrate(p1_test), NA)
    expect_warning(
        modeltime_table(wflw_log) %>% modeltime_calibrate(test_na),
        "step_impute_linear\\(\\) changed 2 of 24 values"
    )

    # Rows reordered by the recipe are compared with their own rows of new data
    wflw_arrange <- fit_with(
        impute_rec %>% recipes::step_arrange(dplyr::desc(date)) %>% recipes::step_rm(date)
    )
    expect_warning(modeltime_table(wflw_arrange) %>% modeltime_calibrate(p1_test), NA)
    expect_warning(
        modeltime_table(wflw_arrange) %>%
            modeltime_forecast(new_data = p1_test, actual_data = p1_test, arrange_index = TRUE),
        NA
    )
    expect_warning(
        modeltime_table(wflw_arrange) %>% modeltime_calibrate(test_na),
        "step_impute_linear\\(\\) changed 2 of 24 values"
    )

    # When the recipe removes rows of actual_data, the values cannot be compared
    train_x <- dplyr::mutate(train_na, x = dplyr::row_number())
    test_x  <- dplyr::mutate(p1_test, x = dplyr::row_number())
    test_x$x[4] <- NA
    wflw_omit <- fit_with(
        recipes::recipe(value ~ date + x, train_x) %>%
            recipes::step_impute_linear(value, impute_with = recipes::imp_vars(date)) %>%
            recipes::step_naomit(x, skip = FALSE) %>%
            recipes::step_rm(date),
        data = train_x
    )
    expect_warning(
        fcast_tbl <- modeltime_table(wflw_omit) %>%
            modeltime_forecast(new_data = test_x, actual_data = test_x),
        "Recipe steps can change the outcome of new data"
    )
    expect_equal(sum(fcast_tbl$.key == "actual"), nrow(test_x))

    # Changed and not compared models share one warning
    expect_warning(
        warn_outcome_cleaning_steps(
            models    = list(wflw_impute, wflw_impute),
            model_ids = 1:2,
            data      = test_na,
            data_name = "new_data",
            result    = "Result.",
            actual    = list(NULL, 1:3)
        ),
        "Model 1: step_impute_linear\\(\\) changed 2 of 24 values.*Model 2: step_impute_linear\\(\\) can change values"
    )
})


# P1-17: single-series bridges and the dates of new_data ----

test_that("single-series bridges warn when new_data does not continue the training data", {

    fit_arima <- arima_reg(
        seasonal_period          = 12,
        non_seasonal_ar          = 1,
        non_seasonal_differences = 1,
        seasonal_differences     = 1
    ) %>%
        parsnip::set_engine("arima") %>%
        parsnip::fit(value ~ date, data = p1_train)

    model_tbl <- modeltime_table(fit_arima)

    # A calibration window that skips 1959
    test_1960 <- dplyr::filter(p1_test, date >= as.Date("1960-01-01"))
    expect_warning(
        modeltime_calibrate(model_tbl, test_1960),
        "skip periods after the training data"
    )
    # The warning is not wrapped in a dplyr::mutate() warning
    cnd <- tryCatch(modeltime_calibrate(model_tbl, test_1960), warning = function(w) w)
    expect_false(grepl("mutate", conditionMessage(cnd)))

    # Rows out of date order
    expect_warning(
        modeltime_forecast(model_tbl, new_data = p1_test[nrow(p1_test):1, ]),
        "not in date order"
    )

    # Rows inside the training data, as with an rsample split made with `lag`
    lag_test <- dplyr::filter(p1_tbl, date >= as.Date("1958-01-01"))
    expect_warning(
        modeltime_forecast(model_tbl, new_data = lag_test),
        "12 of 36 rows are on or before the last training date"
    )

    # The same check runs for a workflow
    wflw_arima <- workflows::workflow() %>%
        workflows::add_recipe(recipes::recipe(value ~ date, p1_train)) %>%
        workflows::add_model(fit_arima$spec) %>%
        parsnip::fit(p1_train)
    expect_warning(
        modeltime_table(wflw_arima) %>% modeltime_forecast(new_data = lag_test),
        "on or before the last training date"
    )

    # new_data that continues the training data is fine
    expect_warning(modeltime_forecast(model_tbl, new_data = p1_test), NA)
    expect_warning(modeltime_calibrate(model_tbl, p1_test), NA)

    # In-sample calibration uses the stored fitted values and does not warn
    expect_warning(modeltime_calibrate(model_tbl, p1_train), NA)
})

test_that("business day data does not count weekends as gaps", {

    days     <- seq(as.Date("2020-01-01"), by = "day", length.out = 120)
    days     <- days[!weekdays(days) %in% c("Saturday", "Sunday")]
    day_tbl  <- tibble::tibble(date = days, value = cumsum(rep(1, length(days))))
    n_train  <- length(days) - 10
    # The last five values in date order, so the rows' dates matter
    fit_window <- window_reg(window_size = 5) %>%
        parsnip::set_engine("window_function", window_function = function(x) x) %>%
        parsnip::fit(value ~ date, data = day_tbl[seq_len(n_train), ])

    expect_warning(
        modeltime_table(fit_window) %>% modeltime_forecast(new_data = day_tbl[-seq_len(n_train), ]),
        NA
    )

    # Skipping a whole week is a gap
    expect_warning(
        modeltime_table(fit_window) %>% modeltime_forecast(new_data = day_tbl[-seq_len(n_train + 5), ]),
        "skip periods"
    )
})

test_that("SNAIVE and window models are not warned about rows they place by date", {

    forecast_values <- function(model, new_data) {
        modeltime_table(model) %>%
            modeltime_forecast(new_data = new_data) %>%
            dplyr::pull(.value)
    }

    # Monthly SNAIVE places each row by its date: row order and gaps are fine
    month_tbl <- tibble::tibble(
        date  = seq(as.Date("2018-01-01"), by = "month", length.out = 48),
        value = rep(1:12, 4) * 1.0
    )
    train <- month_tbl[1:36, ]
    test  <- month_tbl[37:48, ]
    fit_snaive <- naive_reg(seasonal_period = 12) %>%
        parsnip::set_engine("snaive") %>%
        parsnip::fit(value ~ date, data = train)

    expect_warning(preds <- forecast_values(fit_snaive, test[12:1, ]), NA)
    expect_equal(preds, test$value[12:1])
    expect_warning(preds <- forecast_values(fit_snaive, test[7:12, ]), NA)
    expect_equal(preds, test$value[7:12])

    # Rows inside the training data still warn
    expect_warning(
        forecast_values(fit_snaive, month_tbl[31:48, ]),
        "6 of 18 rows are on or before the last training date"
    )

    # The same fit without a stored step, as saved by older versions, takes
    # the rows in date order
    fit_old <- fit_snaive
    fit_old$fit$extras[c("period", "step", "last_index")] <- NULL
    expect_warning(preds <- forecast_values(fit_old, test[12:1, ]), NA)
    expect_equal(preds, test$value[12:1])
    expect_warning(forecast_values(fit_old, test[7:12, ]), "skip periods")

    # Business-day SNAIVE takes the rows in date order, but not their spacing
    days    <- seq(as.Date("2024-01-01"), by = "day", length.out = 84)
    days    <- days[!format(days, "%u") %in% c("6", "7")]
    day_tbl <- tibble::tibble(date = days, value = as.numeric(format(days, "%u")))
    day_train <- day_tbl[1:50, ]
    day_test  <- day_tbl[51:60, ]
    fit_days <- naive_reg(seasonal_period = 5) %>%
        parsnip::set_engine("snaive") %>%
        parsnip::fit(value ~ date, data = day_train)
    expect_equal(fit_days$fit$extras$step$unit, "rows")

    expect_warning(preds <- forecast_values(fit_days, day_test[10:1, ]), NA)
    expect_equal(preds, day_test$value[10:1])
    expect_warning(forecast_values(fit_days, day_test[6:10, ]), "skip periods")

    # Window values are taken in date order, but not by spacing
    fit_window <- suppressMessages(
        window_reg(window_size = 12) %>%
            parsnip::set_engine("window_function", window_function = function(x) x) %>%
            parsnip::fit(value ~ date, data = train)
    )
    expect_warning(preds <- forecast_values(fit_window, test[12:1, ]), NA)
    expect_equal(preds, test$value[12:1])
    expect_warning(forecast_values(fit_window, test[7:12, ]), "skip periods")
    expect_warning(forecast_values(fit_window, test[c(1, 1:12), ]), "Dates repeat")

    # Models that use row order still warn about unsorted rows
    fit_arima <- arima_reg(seasonal_period = 12, non_seasonal_ar = 1, seasonal_differences = 1) %>%
        parsnip::set_engine("arima") %>%
        parsnip::fit(value ~ date, data = p1_train)
    expect_warning(forecast_values(fit_arima, p1_test[12:1, ]), "not in date order")
})

test_that("models that forecast one value for every row are not warned about row order or gaps", {

    forecast_tbl <- function(model, new_data) {
        modeltime_table(model) %>% modeltime_forecast(new_data = new_data)
    }

    fits <- list(
        naive   = naive_reg() %>%
            parsnip::set_engine("naive") %>%
            parsnip::fit(value ~ date, data = p1_train),
        croston = exp_smoothing() %>%
            parsnip::set_engine("croston") %>%
            parsnip::fit(value ~ date, data = p1_train),
        window  = window_reg(window_size = 12) %>%
            parsnip::set_engine("window_function") %>%
            parsnip::fit(value ~ date, data = p1_train)
    )

    for (fit in fits) {
        expect_true(bridge_date_use(fit$fit)$constant)

        in_order <- forecast_tbl(fit, p1_test)
        expect_equal(dplyr::n_distinct(in_order$.value), 1)

        # Reversed rows, a gap after the training data, and a calibration
        # window that skips a year get the same forecast
        expect_warning(reversed <- forecast_tbl(fit, p1_test[24:1, ]), NA)
        expect_equal(reversed$.value, in_order$.value)
        expect_warning(forecast_tbl(fit, p1_test[13:24, ]), NA)
        expect_warning(modeltime_calibrate(modeltime_table(fit), p1_test[13:24, ]), NA)

        # Rows inside the training data get the forecast, not fitted values
        expect_warning(
            forecast_tbl(fit, dplyr::filter(p1_tbl, date >= as.Date("1958-01-01"))),
            "12 of 36 rows are on or before the last training date.*get this forecast, not a fitted value"
        )
    }

    # A window function that keeps several values depends on the date order
    fit_last12 <- window_reg(window_size = 12) %>%
        parsnip::set_engine("window_function", window_function = function(x) x) %>%
        parsnip::fit(value ~ date, data = p1_train)
    expect_false(bridge_date_use(fit_last12$fit)$constant)
    expect_warning(forecast_tbl(fit_last12, p1_test[13:24, ]), "skip periods")
})


# P1-16: horizons longer than the calibration window ----

test_that("a message notes forecasts that reach further than the calibration data", {

    rlang::local_options(rlib_message_verbosity = "verbose")

    calib_tbl <- modeltime_table(p1_fit_lm) %>%
        modeltime_calibrate(dplyr::filter(p1_test, date <= as.Date("1959-12-01")))

    expect_message(
        modeltime_forecast(calib_tbl, new_data = p1_test),
        "Model 1 is forecast for 24 dates and was calibrated on 12"
    )

    # Same horizon as the calibration window, or no intervals: no message
    expect_message(modeltime_forecast(calib_tbl, new_data = p1_test[1:12, ]), NA)
    expect_message(modeltime_forecast(calib_tbl, new_data = p1_test, conf_interval = NULL), NA)

    # By id, each series is compared with its own calibration rows
    panel_tbl <- dplyr::bind_rows(
        dplyr::mutate(p1_tbl, id = "a"),
        dplyr::mutate(p1_tbl, id = "b", value = value * 2)
    )
    panel_train <- dplyr::filter(panel_tbl, date <= as.Date("1958-12-01"))
    panel_test  <- dplyr::filter(panel_tbl, date >= as.Date("1959-01-01")) %>%
        dplyr::filter(id == "a" | date <= as.Date("1959-12-01"))
    fit_panel <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ as.numeric(date) + id, data = panel_train)

    calib_panel <- modeltime_table(fit_panel) %>% modeltime_calibrate(panel_test, id = "id")
    future_panel <- dplyr::filter(panel_tbl, date >= as.Date("1959-01-01"))

    expect_message(
        modeltime_forecast(calib_panel, new_data = future_panel, conf_by_id = TRUE),
        "Model 1 \\(id b\\) is forecast for 24 dates and was calibrated on 12"
    )
})

test_that("a suppressed forecast does not silence the horizon message", {

    # Default verbosity, as in a user session. Nested fits and refits run
    # modeltime_forecast() inside suppressMessages().
    rlang::local_options(rlib_message_verbosity = "default")

    calib_tbl <- modeltime_table(p1_fit_lm) %>%
        modeltime_calibrate(dplyr::filter(p1_test, date <= as.Date("1959-12-01")))

    suppressMessages(modeltime_forecast(calib_tbl, new_data = p1_test))

    expect_message(
        modeltime_forecast(calib_tbl, new_data = p1_test),
        "Model 1 is forecast for 24 dates and was calibrated on 12"
    )
    expect_message(
        modeltime_forecast(calib_tbl, new_data = p1_test),
        "Model 1 is forecast for 24 dates and was calibrated on 12"
    )
})

test_that("help pages that inherit modeltime_forecast() arguments repeat its text", {

    # The Rd source under load_all, the help database of an installed package
    path    <- getNamespaceInfo("modeltime", "path")
    rd_page <- function(topic) {
        file <- file.path(path, "man", paste0(topic, ".Rd"))
        if (file.exists(file)) {
            return(tools::parse_Rd(file))
        }
        db <- tryCatch(tools::Rd_db("modeltime", lib.loc = dirname(path)), error = function(e) list())
        db[[paste0(topic, ".Rd")]]
    }
    rd_tag <- function(x) {
        tag <- attr(x, "Rd_tag")
        if (is.null(tag)) "" else tag
    }
    rd_arguments <- function(topic) {
        rd <- rd_page(topic)
        if (is.null(rd)) skip("The help pages are not available")
        args  <- rd[[which(vapply(rd, rd_tag, "") == "\\arguments")]]
        items <- args[vapply(args, rd_tag, "") == "\\item"]
        text  <- function(x) paste(as.character(structure(x, class = "Rd"), deparse = TRUE), collapse = "")
        stats::setNames(lapply(items, function(x) text(x[[2]])), vapply(items, function(x) text(x[[1]]), ""))
    }

    forecast_args <- rd_arguments("modeltime_forecast")
    inherited <- list(
        modeltime_nested_fit = c("conf_interval", "conf_method"),
        mdl_time_forecast    = c("object", "new_data", "h", "actual_data", "keep_data", "arrange_index", "...")
    )
    for (topic in names(inherited)) {
        args <- rd_arguments(topic)
        for (arg in inherited[[topic]]) {
            expect_identical(args[[arg]], forecast_args[[arg]], label = paste0(topic, "(", arg, ")"))
        }
    }

    # conformal_default is described as a normal approximation everywhere
    expect_false(grepl("All CI's are Conformal", rd_arguments("modeltime_nested_fit")$conf_method))
})
