# ---- NAIVE AND WINDOW BASELINES ----
#
# The mean baseline of window_reg(), and the naive and window bridges.

bl_m750   <- timetk::m4_monthly %>% dplyr::filter(id == "M750")
bl_splits <- rsample::initial_time_split(bl_m750, prop = 0.8)

# Four complete monthly series
bl_panel       <- timetk::m4_monthly
bl_panel_train <- bl_panel %>% dplyr::group_by(id) %>% dplyr::slice_head(n = -12) %>% dplyr::ungroup()
bl_panel_test  <- bl_panel %>% dplyr::group_by(id) %>% dplyr::slice_tail(n = 12) %>% dplyr::ungroup()

bl_mean_spec <- function(id = NULL, ...) {
    window_reg(id = id, window_size = "all") %>%
        parsnip::set_engine("window_function", window_function = mean, ...)
}


# MEAN BASELINE ----

test_that("the mean baseline of window_reg() matches forecast::meanf() overall and by id", {

    train <- rsample::training(bl_splits)
    test  <- rsample::testing(bl_splits)

    model_fit <- suppressMessages(fit(bl_mean_spec(), value ~ date, data = train))
    ref <- forecast::meanf(stats::ts(train$value), h = nrow(test))
    expect_equal(predict(model_fit, test)$.pred, as.numeric(ref$mean), tolerance = 1e-10)

    # The fitted value of a row is the mean of the earlier values
    n <- nrow(train)
    expect_equal(
        model_fit$fit$data$.fitted,
        c(NA, cumsum(train$value)[-n] / seq_len(n - 1)),
        tolerance = 1e-10
    )

    panel_fit <- suppressMessages(fit(bl_mean_spec(id = "id"), value ~ date + id, data = bl_panel_train))
    pred <- predict(panel_fit, bl_panel_test)$.pred
    for (series in levels(droplevels(bl_panel_train$id))) {
        ref <- forecast::meanf(stats::ts(bl_panel_train$value[bl_panel_train$id == series]), h = 12)
        expect_equal(pred[bl_panel_test$id == series], as.numeric(ref$mean), tolerance = 1e-10, info = series)
    }
})

test_that("the mean baseline leaves missing values out with na.rm = TRUE and refits on new data", {

    train <- bl_panel_train
    train$value[train$id == "M750"][c(3, 50)] <- NA

    wflw_fit <- workflows::workflow() %>%
        workflows::add_model(bl_mean_spec(id = "id", na.rm = TRUE)) %>%
        workflows::add_recipe(recipes::recipe(value ~ date + id, data = train)) %>%
        fit(train) %>%
        suppressMessages()
    pred <- predict(wflw_fit, bl_panel_test)$.pred
    y    <- train$value[train$id == "M750"]
    expect_equal(pred[bl_panel_test$id == "M750"], rep(mean(y, na.rm = TRUE), 12), tolerance = 1e-10)

    refit <- fc_table(wflw_fit) %>%
        fc_calibrate(bl_panel_test, id = "id") %>%
        fc_refit(data = bl_panel) %>%
        suppressMessages()
    future <- bl_panel %>%
        dplyr::group_by(id) %>%
        timetk::future_frame(date, .length_out = 3) %>%
        dplyr::ungroup()
    fcast <- fc_forecast(refit, new_data = future, keep_data = TRUE)
    for (series in levels(droplevels(bl_panel$id))) {
        expect_equal(
            fcast$.value[fcast$id == series],
            rep(mean(bl_panel$value[bl_panel$id == series]), 3),
            tolerance = 1e-10,
            info = series
        )
    }
})


# P4-20: LOOKUPS BY EXACT NAME ----

test_that("P4-20: naive, snaive, drift and window models read their elements by exact name", {

    withr::local_options(warnPartialMatchDollar = TRUE)

    specs <- list(
        naive  = naive_reg(id = "id") %>% parsnip::set_engine("naive"),
        snaive = naive_reg(id = "id", seasonal_period = 12) %>% parsnip::set_engine("snaive"),
        drift  = naive_reg(id = "id") %>% parsnip::set_engine("drift"),
        window = window_reg(id = "id", window_size = 12) %>%
            parsnip::set_engine("window_function", window_function = mean)
    )
    future <- bl_panel %>%
        dplyr::group_by(id) %>%
        timetk::future_frame(date, .length_out = 3) %>%
        dplyr::ungroup()

    for (engine in names(specs)) {
        expect_no_warning(
            model_fit <- fit(specs[[engine]], value ~ date + id, data = bl_panel_train),
            message = "partial match"
        )
        expect_no_warning(pred <- predict(model_fit, bl_panel_test), message = "partial match")
        expect_false(anyNA(pred$.pred), info = engine)

        expect_no_warning(
            {
                calib <- fc_table(model_fit) %>% fc_calibrate(bl_panel_test, id = "id")
                fcast <- fc_forecast(calib, new_data = bl_panel_test, actual_data = bl_panel, conf_by_id = TRUE)
                refit <- fc_refit(calib, data = bl_panel)
                fc_forecast(refit, new_data = future, actual_data = bl_panel)
            },
            message = "partial match"
        )
        expect_false(anyNA(fcast$.value), info = engine)
    }
})


# P4-21: PREDICT METHODS AND THEIR IMPL FUNCTIONS ----

test_that("P4-21: the predict methods of the naive, snaive and window bridges accept extra arguments", {

    train <- rsample::training(bl_splits)
    test  <- rsample::testing(bl_splits)

    fits <- list(
        naive  = naive_reg() %>% parsnip::set_engine("naive") %>% fit(value ~ date, data = train),
        snaive = naive_reg(seasonal_period = 12) %>% parsnip::set_engine("snaive") %>% fit(value ~ date, data = train),
        window = window_reg(window_size = 12) %>%
            parsnip::set_engine("window_function", window_function = mean) %>%
            fit(value ~ date, data = train)
    )
    impls <- list(naive = naive_predict_impl, snaive = snaive_predict_impl, window = window_function_predict_impl)

    for (engine in names(fits)) {
        bridge <- fits[[engine]]$fit
        ref    <- stats::predict(bridge, test)
        expect_equal(stats::predict(bridge, test, unused = TRUE), ref, info = engine)
        expect_equal(impls[[engine]](bridge, test, unused = TRUE), ref, info = engine)
        expect_true("..." %in% names(formals(impls[[engine]])), info = engine)
    }
})


# P4-10: DOCUMENTED ARGUMENT VALUES ----

test_that("P4-10: window_size and seasonal_period take the values their help describes", {

    train <- rsample::training(bl_splits)

    window_period <- function(size) {
        spec <- window_reg(window_size = size) %>% parsnip::set_engine("window_function", window_function = mean)
        suppressMessages(fit(spec, value ~ date, data = train))$fit$extras$period
    }
    expect_equal(window_period("all"), Inf)
    expect_equal(window_period("none"), 1)
    expect_equal(window_period(1), 1)
    expect_equal(window_period(12), 12)
    expect_equal(window_period("1 year"), 12)
    expect_equal(window_period("yearly"), 12)

    snaive_period <- function(period) {
        spec <- naive_reg(seasonal_period = period) %>% parsnip::set_engine("snaive")
        suppressMessages(fit(spec, value ~ date, data = train))$fit$extras$period
    }
    expect_equal(snaive_period("auto"), 12)
    expect_equal(snaive_period("none"), 1)
    expect_equal(snaive_period("12 months"), 12)
    expect_equal(snaive_period("yearly"), 12)
})
