# SNAIVE AND WINDOW: ROW ORDER OF NEW_DATA (P1-10) ----

p1_quarterly_panel <- function() {
    dates <- seq(as.Date("2019-01-01"), by = "quarter", length.out = 8)
    dplyr::bind_rows(
        tibble::tibble(id = "a", date = dates, value = rep(c(10, 20, 30, 40), 2)),
        tibble::tibble(id = "b", date = dates, value = rep(c(1, 2, 3, 4), 2))
    )
}

p1_quarterly_future <- function() {
    tidyr::expand_grid(
        id   = c("a", "b"),
        date = seq(as.Date("2021-01-01"), by = "quarter", length.out = 6)
    )
}

test_that("snaive and window forecasts follow each row's date within its id", {

    skip_on_cran()

    df  <- p1_quarterly_panel()
    fut <- p1_quarterly_future()

    expected <- fut %>%
        dplyr::mutate(.expected = ifelse(id == "a", 10, 1) * rep(c(1, 2, 3, 4, 1, 2), 2))

    shuffled <- expected[c(12, 1, 7, 3, 9, 5, 2, 11, 6, 4, 10, 8), ]
    desc     <- expected %>% dplyr::arrange(dplyr::desc(date))

    snaive_panel <- naive_reg(id = "id", seasonal_period = 4) %>%
        parsnip::set_engine("snaive") %>%
        fit(value ~ date + id, data = df)

    window_panel <- suppressMessages(
        window_reg(id = "id", window_size = 4) %>%
            parsnip::set_engine("window_function", window_function = function(x) x) %>%
            fit(value ~ date + id, data = df)
    )

    for (model in list(snaive_panel, window_panel)) {
        # Sorted input gives the same results as before
        expect_equal(predict(model, expected)$.pred, expected$.expected)
        expect_equal(predict(model, desc)$.pred, desc$.expected)
        expect_equal(predict(model, shuffled)$.pred, shuffled$.expected)
    }

    # Ungrouped models
    df_a  <- df %>% dplyr::filter(id == "a") %>% dplyr::select(-id)
    exp_a <- expected %>% dplyr::filter(id == "a") %>% dplyr::select(-id)
    desc_a <- exp_a %>% dplyr::arrange(dplyr::desc(date))

    snaive_single <- naive_reg(seasonal_period = 4) %>%
        parsnip::set_engine("snaive") %>%
        fit(value ~ date, data = df_a)

    window_single <- suppressMessages(
        window_reg(window_size = 4) %>%
            parsnip::set_engine("window_function", window_function = function(x) x) %>%
            fit(value ~ date, data = df_a)
    )

    for (model in list(snaive_single, window_single)) {
        expect_equal(predict(model, exp_a)$.pred, exp_a$.expected)
        expect_equal(predict(model, desc_a)$.pred, desc_a$.expected)
    }

    # Ids missing from the model still get NA
    stored <- dplyr::select(snaive_panel$fit$models$model_1, id, value)
    expect_equal(
        fcflow:::make_grouped_predictions(
            stored, tibble::tibble(id = c("a", "zz"), date = as.Date("2021-01-01")),
            id_col = "id", idx_col = "date"
        ),
        c(10, NA)
    )
})


# RECURSIVE: SHARED TEST DATA ----

# y_t = t, so a model of value on its lag 2 recovers value = lag_2 + 2 exactly
p1_linear_series <- function(n = 30) {
    tibble::tibble(date = as.Date("2020-01-01") + 0:(n - 1), value = as.numeric(1:n))
}

p1_lag2 <- function(data) {
    data %>% timetk::tk_augment_lags(value, .lags = 2)
}

p1_lag2_panel <- function(data) {
    data %>%
        dplyr::group_by(id) %>%
        timetk::tk_augment_lags(value, .lags = 2) %>%
        dplyr::ungroup()
}

p1_linear_panel <- function(n = 30) {
    dplyr::bind_rows(
        p1_linear_series(n) %>% dplyr::mutate(id = "A"),
        p1_linear_series(n) %>% dplyr::mutate(id = "B", value = value + 100),
        p1_linear_series(n) %>% dplyr::mutate(id = "C", value = value + 200)
    ) %>%
        dplyr::select(id, dplyr::everything())
}

# RECURSIVE: CLASSES AND DESCRIPTIONS (P1-39) ----

test_that("refitting a recursive workflow keeps one recursive class and the label", {

    skip_on_cran()

    train <- p1_linear_series() %>% p1_lag2() %>% tidyr::drop_na()

    wflw <- workflows::workflow() %>%
        workflows::add_recipe(recipes::recipe(value ~ value_lag2, train)) %>%
        workflows::add_model(linear_reg() %>% parsnip::set_engine("lm")) %>%
        fit(train)

    wflw_rec <- wflw %>% recursive(transform = p1_lag2, train_tail = tail(train, 4))

    tbl <- fc_table(wflw_rec) %>% update_model_description(1, "MY LM")

    refit_1 <- fc_refit(tbl, train)
    refit_2 <- fc_refit(refit_1, train)

    expect_equal(class(refit_2$.model[[1]]), c("recursive", "workflow"))
    expect_equal(refit_2$.model_desc, "MY LM")
    expect_equal(get_model_description(refit_2$.model[[1]]), "RECURSIVE LM")

    # Panel workflows
    train_panel <- p1_linear_panel() %>% p1_lag2_panel() %>% tidyr::drop_na()

    wflw_panel <- workflows::workflow() %>%
        workflows::add_recipe(recipes::recipe(value ~ value_lag2 + id, train_panel)) %>%
        workflows::add_model(linear_reg() %>% parsnip::set_engine("lm")) %>%
        fit(train_panel) %>%
        recursive(
            id         = "id",
            transform  = p1_lag2_panel,
            train_tail = panel_tail(train_panel, id, 4)
        )

    refit_panel <- fc_table(wflw_panel) %>%
        fc_refit(train_panel) %>%
        fc_refit(train_panel)

    expect_equal(class(refit_panel$.model[[1]]), c("recursive_panel", "workflow"))
    expect_equal(refit_panel$.model_desc, "RECURSIVE LM")

    # indicate_training is passed on
    expect_equal(
        get_model_description(wflw_rec, indicate_training = TRUE),
        "RECURSIVE LM (TRAINED)"
    )
    expect_equal(get_model_description(wflw_rec, upper_case = FALSE), "recursive lm")

    # Calling recursive() again on a model fit keeps the model_fit class
    fit_rec <- linear_reg() %>%
        parsnip::set_engine("lm") %>%
        fit(value ~ value_lag2, data = train) %>%
        recursive(transform = p1_lag2, train_tail = tail(train, 4))

    fit_rec_2 <- recursive(fit_rec, transform = p1_lag2, train_tail = tail(train, 4))
    expect_equal(class(fit_rec_2), c("_lm", "recursive", "model_fit"))
    expect_equal(get_model_description(fit_rec_2), "RECURSIVE LM")
})

# RECURSIVE: REFIT TAIL SIZE (P1-8) ----

test_that("refitting a recursive panel model keeps the longest tail for every id", {

    skip_on_cran()

    full       <- p1_linear_panel() %>% p1_lag2_panel()
    train      <- full %>% dplyr::filter(date <= as.Date("2020-01-20")) %>% tidyr::drop_na()
    refit_data <- full %>% dplyr::filter(date <= as.Date("2020-01-25")) %>% tidyr::drop_na()
    future     <- p1_linear_panel() %>%
        dplyr::mutate(value = ifelse(date > as.Date("2020-01-25"), NA, value)) %>%
        p1_lag2_panel() %>%
        dplyr::filter(date > as.Date("2020-01-25"))
    expected   <- c(26:30, 126:130, 226:230)

    tail_uneven <- dplyr::bind_rows(
        train %>% dplyr::filter(id == "A") %>% tail(6),
        train %>% dplyr::filter(id == "B") %>% tail(2),
        train %>% dplyr::filter(id == "C") %>% tail(3)
    )

    fit_rec <- linear_reg() %>%
        parsnip::set_engine("lm") %>%
        fit(value ~ value_lag2, data = train) %>%
        recursive(id = "id", transform = p1_lag2_panel, train_tail = tail_uneven)

    wflw_rec <- workflows::workflow() %>%
        workflows::add_recipe(recipes::recipe(value ~ value_lag2 + id, train)) %>%
        workflows::add_model(linear_reg() %>% parsnip::set_engine("lm")) %>%
        fit(train) %>%
        recursive(id = "id", transform = p1_lag2_panel, train_tail = tail_uneven)

    refit_tbl <- fc_table(fit_rec, wflw_rec) %>%
        fc_refit(refit_data)

    expect_false(any(purrr::map_lgl(refit_tbl$.model, is.null)))

    tail_fit  <- refit_tbl$.model[[1]]$spec$train_tail
    tail_wflw <- refit_tbl$.model[[2]]$fit$fit$spec$train_tail

    for (tail_new in list(tail_fit, tail_wflw)) {
        expect_equal(as.vector(table(tail_new$id)), c(6L, 6L, 6L))
        expect_equal(max(tail_new$date), as.Date("2020-01-25"))
    }

    for (model in refit_tbl$.model) {
        expect_equal(predict(model, future)$.pred, expected)
    }

    # Tails of 5 and 2 rows have a median of 3.5, which made slice_tail()
    # fail and dropped the model
    tail_ab <- dplyr::bind_rows(
        train %>% dplyr::filter(id == "A") %>% tail(5),
        train %>% dplyr::filter(id == "B") %>% tail(2)
    )
    fit_ab <- linear_reg() %>%
        parsnip::set_engine("lm") %>%
        fit(value ~ value_lag2, data = train) %>%
        recursive(id = "id", transform = p1_lag2_panel, train_tail = tail_ab)

    refit_ab <- fc_table(fit_ab) %>%
        fc_refit(refit_data %>% dplyr::filter(id != "C"))

    expect_s3_class(refit_ab$.model[[1]], "recursive_panel")
    expect_equal(as.vector(table(refit_ab$.model[[1]]$spec$train_tail$id)), c(5L, 5L))
})

# RECURSIVE: DATE ORDER AND CONTINUITY (P1-25) ----

p1_lm_spec <- function() {
    linear_reg() %>% parsnip::set_engine("lm")
}

test_that("recursive refit keeps the latest rows and predict warns about broken date order", {

    skip_on_cran()

    full   <- p1_linear_series() %>% p1_lag2()
    train  <- full %>% dplyr::slice(3:20)
    test   <- full %>% dplyr::slice(21:25)
    future <- p1_linear_series() %>%
        dplyr::mutate(value = ifelse(date > as.Date("2020-01-25"), NA, value)) %>%
        p1_lag2() %>%
        dplyr::slice(26:30)

    fit_rec <- p1_lm_spec() %>%
        fit(value ~ value_lag2, data = train) %>%
        recursive(transform = p1_lag2, train_tail = tail(train, 4))

    # The date is not a predictor, so the workflow's forged data has no date
    wflw_rec <- workflows::workflow() %>%
        workflows::add_recipe(recipes::recipe(value ~ value_lag2, train)) %>%
        workflows::add_model(p1_lm_spec()) %>%
        fit(train) %>%
        recursive(transform = p1_lag2, train_tail = tail(train, 4))

    for (model in list(fit_rec, wflw_rec)) {
        expect_no_warning(preds <- predict(model, test)$.pred)
        expect_equal(preds, 21:25)

        expect_warning(
            predict(model, full %>% dplyr::slice(15:19)),
            "starts on or before the last `train_tail` date"
        )
        expect_warning(
            predict(model, test %>% dplyr::arrange(dplyr::desc(date))),
            "not in date order"
        )
    }

    # Refit on data in descending date order stores the latest dates
    refit_desc <- fc_table(fit_rec, wflw_rec) %>%
        fc_refit(full %>% dplyr::slice(3:25) %>% dplyr::arrange(dplyr::desc(date)))

    expect_equal(refit_desc$.model[[1]]$spec$train_tail$date, as.Date("2020-01-22") + 0:3)
    expect_equal(refit_desc$.model[[2]]$fit$fit$spec$train_tail$date, as.Date("2020-01-22") + 0:3)

    for (model in refit_desc$.model) {
        expect_no_warning(preds <- predict(model, future)$.pred)
        expect_equal(preds, 26:30)
    }

    # After a refit through day 30, the old test window lies inside the refit
    # data, so its lags would come from the wrong dates
    refit_tbl <- fc_table(fit_rec, wflw_rec) %>%
        fc_refit(full %>% dplyr::slice(3:30))

    for (model in refit_tbl$.model) {
        expect_warning(predict(model, test), "starts on or before the last `train_tail` date")
    }
})

test_that("recursive panel refit keeps the latest rows and predict names the ids out of order", {

    skip_on_cran()

    full   <- p1_linear_panel() %>% p1_lag2_panel()
    train  <- full %>% dplyr::filter(date <= as.Date("2020-01-20")) %>% tidyr::drop_na()
    test   <- full %>% dplyr::filter(date > as.Date("2020-01-20"), date <= as.Date("2020-01-25"))
    future <- p1_linear_panel() %>%
        dplyr::mutate(value = ifelse(date > as.Date("2020-01-25"), NA, value)) %>%
        p1_lag2_panel() %>%
        dplyr::filter(date > as.Date("2020-01-25"))

    fit_rec <- p1_lm_spec() %>%
        fit(value ~ value_lag2, data = train) %>%
        recursive(id = "id", transform = p1_lag2_panel, train_tail = panel_tail(train, id, 4))

    wflw_rec <- workflows::workflow() %>%
        workflows::add_recipe(recipes::recipe(value ~ value_lag2 + id, train)) %>%
        workflows::add_model(p1_lm_spec()) %>%
        fit(train) %>%
        recursive(id = "id", transform = p1_lag2_panel, train_tail = panel_tail(train, id, 4))

    # Id B starts two days early
    shifted <- dplyr::bind_rows(
        test %>% dplyr::filter(id != "B"),
        full %>% dplyr::filter(id == "B", date > as.Date("2020-01-18"), date <= as.Date("2020-01-23"))
    )

    for (model in list(fit_rec, wflw_rec)) {
        expect_no_warning(preds <- predict(model, test)$.pred)
        expect_equal(preds, c(21:25, 121:125, 221:225))
        expect_warning(predict(model, shifted), "train_tail` date for id B\\.")
    }

    refit_data <- full %>%
        dplyr::filter(date <= as.Date("2020-01-25")) %>%
        tidyr::drop_na() %>%
        dplyr::arrange(dplyr::desc(date))

    refit_tbl <- fc_table(fit_rec, wflw_rec) %>%
        fc_refit(refit_data)

    tails <- list(
        refit_tbl$.model[[1]]$spec$train_tail,
        refit_tbl$.model[[2]]$fit$fit$spec$train_tail
    )
    for (tail_new in tails) {
        for (i in c("A", "B", "C")) {
            expect_equal(tail_new$date[tail_new$id == i], as.Date("2020-01-22") + 0:3)
        }
    }

    for (model in refit_tbl$.model) {
        expect_no_warning(preds <- predict(model, future)$.pred)
        expect_equal(preds, c(26:30, 126:130, 226:230))
    }
})

test_that("calibrate and forecast check the date order of recursive workflows", {

    skip_on_cran()

    count_order_warnings <- function(expr) {
        n <- 0
        withCallingHandlers(expr, warning = function(w) {
            if (grepl("lags from the wrong dates", conditionMessage(w))) {
                n <<- n + 1
                invokeRestart("muffleWarning")
            }
        })
        n
    }

    full   <- p1_linear_series(35) %>% p1_lag2()
    train  <- full %>% dplyr::slice(3:20)
    test   <- full %>% dplyr::slice(21:25)
    future <- p1_linear_series(35) %>%
        dplyr::mutate(value = ifelse(date > as.Date("2020-01-30"), NA, value)) %>%
        p1_lag2() %>%
        dplyr::slice(31:35)

    # The recipe leaves the date out, so the forged predictors have no date
    wflw_rec <- workflows::workflow() %>%
        workflows::add_recipe(recipes::recipe(value ~ value_lag2, train)) %>%
        workflows::add_model(p1_lm_spec()) %>%
        fit(train) %>%
        recursive(transform = p1_lag2, train_tail = tail(train, 4))

    # After a refit through day 30, the old test window lies inside the refit
    # data. fc_calibrate() and fc_forecast() used to return
    # 21 32 23 34 25 here without a warning.
    refit_tbl <- fc_table(wflw_rec) %>%
        fc_refit(full %>% dplyr::slice(3:30))

    expect_warning(
        fc_calibrate(refit_tbl, test),
        "starts on or before the last `train_tail` date"
    )
    expect_equal(
        count_order_warnings(fc_forecast(refit_tbl, new_data = test)),
        1
    )

    expect_no_warning(fcast <- fc_forecast(refit_tbl, new_data = future))
    expect_equal(fcast$.value, 31:35)

    # With the date among the predictors, the check runs once, not twice
    # (the sine term keeps the date and the lag from being collinear)
    wiggle_full  <- p1_linear_series(35) %>%
        dplyr::mutate(value = value + sin(value)) %>%
        p1_lag2()
    wiggle_train <- wiggle_full %>% dplyr::slice(3:20)
    wflw_date <- workflows::workflow() %>%
        workflows::add_recipe(recipes::recipe(value ~ date + value_lag2, wiggle_train)) %>%
        workflows::add_model(p1_lm_spec()) %>%
        fit(wiggle_train) %>%
        recursive(transform = p1_lag2, train_tail = tail(wiggle_train, 4))

    expect_equal(
        count_order_warnings(
            fc_table(wflw_date) %>%
                fc_forecast(new_data = wiggle_full %>% dplyr::slice(15:19))
        ),
        1
    )

    # Panel workflow
    panel_full  <- p1_linear_panel() %>% p1_lag2_panel()
    panel_train <- panel_full %>% dplyr::filter(date <= as.Date("2020-01-20")) %>% tidyr::drop_na()
    panel_test  <- panel_full %>% dplyr::filter(date > as.Date("2020-01-20"), date <= as.Date("2020-01-25"))

    wflw_panel <- workflows::workflow() %>%
        workflows::add_recipe(recipes::recipe(value ~ value_lag2 + id, panel_train)) %>%
        workflows::add_model(p1_lm_spec()) %>%
        fit(panel_train) %>%
        recursive(id = "id", transform = p1_lag2_panel, train_tail = panel_tail(panel_train, id, 4))

    expect_no_warning(fc_table(wflw_panel) %>% fc_calibrate(panel_test))

    panel_refit_tbl <- fc_table(wflw_panel) %>%
        fc_refit(panel_full %>% tidyr::drop_na())

    expect_warning(
        fc_calibrate(panel_refit_tbl, panel_test),
        "starts on or before the last `train_tail` date for id A, B, C"
    )
    expect_equal(
        count_order_warnings(fc_forecast(panel_refit_tbl, new_data = panel_test)),
        1
    )
})

test_that("recursive predict does not warn for series that skip weekends or nights", {

    skip_on_cran()

    lag1 <- function(data) {
        data %>% timetk::tk_augment_lags(value, .lags = 1)
    }

    fit_models <- function(train) {
        list(
            p1_lm_spec() %>%
                fit(value ~ value_lag1, data = train) %>%
                recursive(transform = lag1, train_tail = tail(train, 3)),
            workflows::workflow() %>%
                workflows::add_recipe(recipes::recipe(value ~ value_lag1, train)) %>%
                workflows::add_model(p1_lm_spec()) %>%
                fit(train) %>%
                recursive(transform = lag1, train_tail = tail(train, 3))
        )
    }

    # Weekdays only: train_tail ends on a Friday, new_data starts on Monday
    dates <- seq(as.Date("2024-01-01"), by = "day", length.out = 56)
    dates <- dates[!format(dates, "%u") %in% c("6", "7")]
    days  <- tibble::tibble(date = dates, value = as.numeric(seq_along(dates))) %>% lag1()
    train <- days %>% dplyr::filter(date <= as.Date("2024-02-16")) %>% tidyr::drop_na()
    test  <- days %>% dplyr::filter(date > as.Date("2024-02-16"))

    # Seven hourly bars per day: train_tail ends at 15:00, new_data starts at
    # 09:00 the next day
    hours <- as.POSIXct("2024-01-08 09:00:00", tz = "UTC") +
        rep(0:4, each = 7) * 86400 + rep(0:6, times = 5) * 3600
    bars       <- tibble::tibble(date = hours, value = as.numeric(seq_along(hours))) %>% lag1()
    bars_train <- bars %>% dplyr::slice(2:28)
    bars_test  <- bars %>% dplyr::slice(29:35)

    cases <- list(
        list(train = train, test = test, expected = 36:40),
        list(train = bars_train, test = bars_test, expected = 29:35)
    )

    for (case in cases) {
        models <- fit_models(case$train)
        for (model in models) {
            expect_no_warning(preds <- predict(model, case$test)$.pred)
            expect_equal(preds, case$expected)
        }
        expect_no_warning(
            calib_tbl <- fc_table(models[[1]], models[[2]]) %>% fc_calibrate(case$test)
        )
        for (i in seq_along(models)) {
            expect_equal(calib_tbl$.calibration_data[[i]]$.prediction, case$expected)
        }
    }
})

# RECURSIVE: PREDICTION TYPE (P1-9) ----

test_that("recursive predict returns numeric predictions and rejects other types", {

    skip_on_cran()

    full  <- p1_linear_series() %>% p1_lag2()
    train <- full %>% dplyr::slice(3:20)
    test  <- full %>% dplyr::slice(21:25)

    panel_full  <- p1_linear_panel() %>% p1_lag2_panel()
    panel_train <- panel_full %>% dplyr::filter(date <= as.Date("2020-01-20")) %>% tidyr::drop_na()
    panel_test  <- panel_full %>% dplyr::filter(date > as.Date("2020-01-20"), date <= as.Date("2020-01-25"))

    fit_rec <- p1_lm_spec() %>%
        fit(value ~ value_lag2, data = train) %>%
        recursive(transform = p1_lag2, train_tail = tail(train, 4))

    wflw_rec <- workflows::workflow() %>%
        workflows::add_recipe(recipes::recipe(value ~ value_lag2, train)) %>%
        workflows::add_model(p1_lm_spec()) %>%
        fit(train) %>%
        recursive(transform = p1_lag2, train_tail = tail(train, 4))

    fit_panel <- p1_lm_spec() %>%
        fit(value ~ value_lag2, data = panel_train) %>%
        recursive(id = "id", transform = p1_lag2_panel, train_tail = panel_tail(panel_train, id, 4))

    wflw_panel <- workflows::workflow() %>%
        workflows::add_recipe(recipes::recipe(value ~ value_lag2 + id, panel_train)) %>%
        workflows::add_model(p1_lm_spec()) %>%
        fit(panel_train) %>%
        recursive(id = "id", transform = p1_lag2_panel, train_tail = panel_tail(panel_train, id, 4))

    cases <- list(
        list(model = fit_rec,    new_data = test,       expected = 21:25),
        list(model = wflw_rec,   new_data = test,       expected = 21:25),
        list(model = fit_panel,  new_data = panel_test, expected = c(21:25, 121:125, 221:225)),
        list(model = wflw_panel, new_data = panel_test, expected = c(21:25, 121:125, 221:225))
    )

    for (case in cases) {
        expect_equal(predict(case$model, case$new_data)$.pred, case$expected)
        expect_equal(predict(case$model, case$new_data, type = "numeric")$.pred, case$expected)

        # The panel path used to return the lower bounds as .pred and the
        # single-series path failed with a recycling error
        expect_error(
            predict(case$model, case$new_data, type = "pred_int"),
            "only support numeric predictions"
        )
        expect_error(predict(case$model, case$new_data, type = "raw"), "not `type = \"raw\"`")
    }
})

# RECURSIVE: CHUNK SIZE AND TEST ACTUALS (P1-26) ----

# value = value_lag1 + 1 exactly
p1_lag1 <- function(data) {
    data %>% timetk::tk_augment_lags(value, .lags = 1)
}

p1_lag1_panel <- function(data) {
    data %>%
        dplyr::group_by(id) %>%
        timetk::tk_augment_lags(value, .lags = 1) %>%
        dplyr::ungroup()
}

test_that("recursive predictions never read outcome values in new_data after the first chunk", {

    skip_on_cran()

    full  <- p1_linear_series() %>% p1_lag1()
    train <- full %>% dplyr::slice(2:20)
    test  <- full %>% dplyr::slice(21:26)

    # The actuals a calibration sees, no values (a forecast) and wrong values
    variants <- list(
        test,
        test %>% dplyr::mutate(value = NA_real_),
        test %>% dplyr::mutate(value = value + 1000)
    )

    make_models <- function(chunk_size) {
        list(
            p1_lm_spec() %>%
                fit(value ~ value_lag1, data = train) %>%
                recursive(transform = p1_lag1, train_tail = tail(train, 3), chunk_size = chunk_size),
            workflows::workflow() %>%
                workflows::add_recipe(recipes::recipe(value ~ value_lag1, train)) %>%
                workflows::add_model(p1_lm_spec()) %>%
                fit(train) %>%
                recursive(transform = p1_lag1, train_tail = tail(train, 3), chunk_size = chunk_size)
        )
    }

    # chunk_size equal to the smallest lag: every lag comes from a prediction
    for (model in make_models(1)) {
        for (new_data in variants) {
            expect_no_warning(preds <- predict(model, new_data)$.pred)
            expect_equal(preds, 21:26)
        }
    }

    # chunk_size larger than the smallest lag: row 4 needs the prediction for
    # row 3 of the same chunk. The model_fit path used to read the test actual
    # there, so calibration returned 21:26 while a forecast returned NA.
    for (model in make_models(2)) {
        for (new_data in variants) {
            expect_warning(
                preds <- predict(model, new_data)$.pred,
                "3 recursive predictions are NA after the first chunk"
            )
            expect_equal(preds, c(21, 22, 23, NA, NA, NA))
        }
    }

    # Panel data
    panel_full  <- p1_linear_panel() %>% p1_lag1_panel()
    panel_train <- panel_full %>% dplyr::filter(date <= as.Date("2020-01-20")) %>% tidyr::drop_na()
    panel_test  <- panel_full %>% dplyr::filter(date > as.Date("2020-01-20"), date <= as.Date("2020-01-26"))

    panel_variants <- list(
        panel_test,
        panel_test %>% dplyr::mutate(value = NA_real_),
        panel_test %>% dplyr::mutate(value = value + 1000)
    )

    panel_models <- list(
        p1_lm_spec() %>%
            fit(value ~ value_lag1, data = panel_train) %>%
            recursive(
                id = "id", transform = p1_lag1_panel,
                train_tail = panel_tail(panel_train, id, 3), chunk_size = 2
            ),
        workflows::workflow() %>%
            workflows::add_recipe(recipes::recipe(value ~ value_lag1 + id, panel_train)) %>%
            workflows::add_model(p1_lm_spec()) %>%
            fit(panel_train) %>%
            recursive(
                id = "id", transform = p1_lag1_panel,
                train_tail = panel_tail(panel_train, id, 3), chunk_size = 2
            )
    )

    expected <- c(c(21, 22, 23, NA, NA, NA), c(21, 22, 23, NA, NA, NA) + 100, c(21, 22, 23, NA, NA, NA) + 200)

    for (model in panel_models) {
        for (new_data in panel_variants) {
            expect_warning(
                preds <- predict(model, new_data)$.pred,
                "9 recursive predictions are NA after the first chunk"
            )
            expect_equal(preds, expected)
        }
    }
})

# RECURSIVE: INTEGER OUTCOMES, ZERO ROWS AND IDS WITHOUT A TAIL (P1-27) ----

test_that("recursive predict handles integer outcomes, zero rows and ids without a tail", {

    skip_on_cran()

    full   <- p1_linear_series() %>% dplyr::mutate(value = as.integer(value)) %>% p1_lag1()
    train  <- full %>% dplyr::slice(2:20)
    test   <- full %>% dplyr::slice(21:25)
    future <- test %>% dplyr::mutate(value = NA_integer_)

    expect_type(train$value, "integer")

    fit_rec <- p1_lm_spec() %>%
        fit(value ~ value_lag1, data = train) %>%
        recursive(transform = p1_lag1, train_tail = tail(train, 3))

    wflw_rec <- workflows::workflow() %>%
        workflows::add_recipe(recipes::recipe(value ~ value_lag1, train)) %>%
        workflows::add_model(p1_lm_spec()) %>%
        fit(train) %>%
        recursive(transform = p1_lag1, train_tail = tail(train, 3))

    for (model in list(fit_rec, wflw_rec)) {
        # Writing predictions into an integer outcome column used to fail
        expect_equal(predict(model, test)$.pred, 21:25)
        expect_equal(predict(model, future)$.pred, 21:25)
        expect_equal(predict(model, test[0, ]), tibble::tibble(.pred = numeric(0)))
    }

    # Panel data, with a train_tail for ids A and B only
    panel_full  <- p1_linear_panel() %>% dplyr::mutate(value = as.integer(value)) %>% p1_lag1_panel()
    panel_train <- panel_full %>% dplyr::filter(date <= as.Date("2020-01-20")) %>% tidyr::drop_na()
    panel_test  <- panel_full %>% dplyr::filter(date > as.Date("2020-01-20"), date <= as.Date("2020-01-25"))
    tail_ab     <- panel_tail(panel_train %>% dplyr::filter(id != "C"), id, 3)

    fit_panel <- p1_lm_spec() %>%
        fit(value ~ value_lag1, data = panel_train) %>%
        recursive(id = "id", transform = p1_lag1_panel, train_tail = tail_ab)

    wflw_panel <- workflows::workflow() %>%
        workflows::add_recipe(recipes::recipe(value ~ value_lag1 + id, panel_train)) %>%
        workflows::add_model(p1_lm_spec()) %>%
        fit(panel_train) %>%
        recursive(id = "id", transform = p1_lag1_panel, train_tail = tail_ab)

    for (model in list(fit_panel, wflw_panel)) {
        expect_equal(
            predict(model, panel_test %>% dplyr::filter(id != "C"))$.pred,
            c(21:25, 121:125)
        )
        expect_equal(predict(model, panel_test[0, ]), tibble::tibble(.pred = numeric(0)))
        expect_error(
            predict(model, panel_test %>% dplyr::filter(id == "C")),
            "`train_tail` has no rows for any id in `new_data` \\(id C\\)"
        )

        # Id C has no history: its first prediction uses the lag in new_data,
        # and each later one the prediction before it
        expect_equal(predict(model, panel_test)$.pred, c(21:25, 121:125, 221:225))
    }

    # A lag of 2 has no value for the second row of an id without history
    lag2_full  <- p1_linear_panel() %>% p1_lag2_panel()
    lag2_train <- lag2_full %>% dplyr::filter(date <= as.Date("2020-01-20")) %>% tidyr::drop_na()
    lag2_test  <- lag2_full %>% dplyr::filter(date > as.Date("2020-01-20"), date <= as.Date("2020-01-25"))
    fit_lag2   <- p1_lm_spec() %>%
        fit(value ~ value_lag2, data = lag2_train) %>%
        recursive(
            id = "id", transform = p1_lag2_panel,
            train_tail = panel_tail(lag2_train %>% dplyr::filter(id != "C"), id, 3)
        )
    expect_warning(
        preds <- predict(fit_lag2, lag2_test)$.pred,
        "`train_tail` has no rows for id C\\."
    )
    expect_equal(preds, c(21:25, 121:125, 221, NA, 223, NA, 225))
})

test_that("recursive panel predict needs no train_tail rows when every id fits in the first chunk", {

    skip_on_cran()

    full  <- p1_linear_panel() %>% p1_lag2_panel()
    train <- full %>% dplyr::filter(id != "C", date <= as.Date("2020-01-20")) %>% tidyr::drop_na()
    new_c <- full %>% dplyr::filter(id == "C", date > as.Date("2020-01-20"))

    models <- list(
        p1_lm_spec() %>%
            fit(value ~ value_lag2, data = train) %>%
            recursive(
                id = "id", transform = p1_lag2_panel,
                train_tail = panel_tail(train, id, 2), chunk_size = 2
            ),
        workflows::workflow() %>%
            workflows::add_recipe(recipes::recipe(value ~ value_lag2, train)) %>%
            workflows::add_model(p1_lm_spec()) %>%
            fit(train) %>%
            recursive(
                id = "id", transform = p1_lag2_panel,
                train_tail = panel_tail(train, id, 2), chunk_size = 2
            )
    )

    # Id C has no rows in train_tail. Its first chunk uses the lags already in
    # new_data, so two rows need no history, while a third row does.
    for (model in models) {
        expect_no_warning(preds <- predict(model, new_c %>% dplyr::slice(1:2))$.pred)
        expect_equal(preds, c(221, 222))
        expect_error(
            predict(model, new_c %>% dplyr::slice(1:3)),
            "`train_tail` has no rows for any id in `new_data` \\(id C\\)"
        )
    }

    expect_no_warning(
        calib_tbl <- fc_table(models[[1]], models[[2]]) %>%
            fc_calibrate(new_c %>% dplyr::slice(1:2), id = "id")
    )
    for (i in 1:2) {
        expect_equal(calib_tbl$.calibration_data[[i]]$.prediction, c(221, 222))
    }
})
