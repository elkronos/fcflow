# SETUP ----

m750 <- timetk::m4_monthly %>% dplyr::filter(id == "M750")

splits <- rsample::initial_time_split(m750, prop = 0.8)


# P1-2: TUNING TREES AND SAMPLE_SIZE FOR BOOSTED MODELS ----

test_that("boosted models register trees without submodels and sample_size as a proportion", {

    for (model in c("arima_boost", "prophet_boost")) {
        args <- parsnip::get_from_env(paste0(model, "_args"))

        trees <- args[args$parsnip == "trees", ]
        expect_true(nrow(trees) > 0)
        # No multi_predict method exists, so tune must not schedule submodels
        expect_false(any(trees$has_submodel))

        samp <- args[args$parsnip == "sample_size", ]
        expect_true(nrow(samp) > 0)
        for (f in samp$func) {
            expect_equal(f$fun, "sample_prop")
            expect_equal(f$range, c(0.5, 1))
        }
    }

})

test_that("arima_boost tunes trees and sample_size", {

    skip_on_cran()
    skip_if_not_installed("xgboost")
    skip_if_not_installed("tune")

    resamples <- timetk::time_series_cv(
        m750,
        initial     = "10 years",
        assess      = "2 years",
        skip        = "2 years",
        cumulative  = FALSE,
        slice_limit = 2
    )

    rec <- recipes::recipe(value ~ date, data = m750) %>%
        recipes::step_mutate(date_num = as.numeric(date)) %>%
        recipes::step_date(date, features = "month")

    spec <- arima_boost(
        seasonal_period          = 12,
        non_seasonal_ar          = 1,
        non_seasonal_differences = 0,
        non_seasonal_ma          = 0,
        seasonal_ar              = 0,
        seasonal_differences     = 1,
        seasonal_ma              = 0,
        trees                    = tune::tune(),
        sample_size              = tune::tune()
    ) %>%
        parsnip::set_engine("arima_xgboost")

    wflw <- workflows::workflow() %>%
        workflows::add_recipe(rec) %>%
        workflows::add_model(spec)

    params <- tune::extract_parameter_set_dials(wflw)
    samp   <- params$object[[which(params$id == "sample_size")]]
    expect_equal(unlist(samp$range), c(lower = 0.5, upper = 1))

    grid <- dials::grid_regular(params, levels = 2)

    res <- tune::tune_grid(
        wflw,
        resamples = resamples,
        grid      = grid,
        metrics   = yardstick::metric_set(yardstick::rmse)
    )

    metrics <- tune::collect_metrics(res)
    expect_equal(nrow(metrics), 4)
    expect_true(all(is.finite(metrics$mean)))

})


# P1-3: ARIMA_REG DEFAULT ENGINE ----

test_that("arima_reg uses auto_arima when no engine is set", {

    # parsnip picks the first registered engine when set_engine() is not called
    expect_equal(parsnip::show_engines("arima_reg")$engine[1], "auto_arima")

    # Some parsnip versions cannot fit a spec without an engine at all; when
    # this one can, the fit must be an auto.arima fit, not ARIMA(0,0,0)
    model_fit <- tryCatch(
        suppressWarnings(parsnip::fit(arima_reg(), value ~ date, data = rsample::training(splits))),
        error = function(e) NULL
    )
    if (!is.null(model_fit)) {
        expect_equal(model_fit$spec$engine, "auto_arima")
        expect_s3_class(model_fit$fit, "auto_arima_fit_impl")
    }

})


# P1-4: THETA SEASONALITY ----

air_tbl <- tibble::tibble(
    date  = seq(as.Date("1949-01-01"), by = "month", length.out = 144),
    value = as.numeric(datasets::AirPassengers)
)
air_train <- air_tbl[1:120, ]
air_test  <- air_tbl[121:144, ]

test_that("theta engine models seasonality at the seasonal period", {

    model_fit <- exp_smoothing() %>%
        parsnip::set_engine("theta") %>%
        parsnip::fit(value ~ date, data = air_train)

    expected <- forecast::thetaf(stats::ts(air_train$value, frequency = 12), h = 24)
    expect_equal(predict(model_fit, air_test)$.pred, as.numeric(expected$mean))

    # Residuals are on the data scale
    fit_data <- model_fit$fit$data
    expect_equal(fit_data$.residuals, fit_data$.actual - fit_data$.fitted)

    # seasonal_period = "none" keeps the non-seasonal model
    model_fit_ns <- exp_smoothing(seasonal_period = "none") %>%
        parsnip::set_engine("theta") %>%
        parsnip::fit(value ~ date, data = air_train)

    expected_ns <- forecast::thetaf(air_train$value, h = 24)
    expect_equal(predict(model_fit_ns, air_test)$.pred, as.numeric(expected_ns$mean))

})


# P1-14: LONG-HORIZON REFITS KEEP ENGINE ARGUMENTS ----

test_that("thief keeps engine arguments for horizons beyond the stored forecast", {

    skip_if_not_installed("thief")

    train  <- m750[1:120, ]
    future <- timetk::future_frame(train, .date_var = date, .length_out = 30)

    model_fit <- temporal_hierarchy() %>%
        parsnip::set_engine("thief", aggregatelist = c(1, 3, 12)) %>%
        parsnip::fit(value ~ date, data = train)

    expected <- thief::thief(
        stats::ts(train$value, frequency = 12), h = 30, aggregatelist = c(1, 3, 12)
    )

    # 30 steps is longer than the 24 stored at fit time
    expect_equal(predict(model_fit, future)$.pred, as.numeric(expected$mean))
    expect_equal(predict(model_fit, future[1:24, ])$.pred, as.numeric(expected$mean)[1:24])

})

test_that("croston and theta keep engine arguments for horizons beyond the stored forecast", {

    train  <- m750[1:24, ]
    future <- timetk::future_frame(train, .date_var = date, .length_out = 30)

    # Record the arguments of each call. The extra arguments mirror forecast
    # >= 9 (croston type, thetaf lambda), so the check runs on any version.
    calls         <- list()
    croston_orig  <- forecast::croston
    thetaf_orig   <- forecast::thetaf
    testthat::local_mocked_bindings(
        croston = function(y, h = 10, alpha = 0.1, x = y, type = "croston") {
            calls[[length(calls) + 1]] <<- list(fun = "croston", h = h, type = type)
            croston_orig(y = y, h = h, alpha = alpha)
        },
        thetaf = function(y, h = 10, level = c(80, 95), fan = FALSE, x = y, lambda = NULL) {
            calls[[length(calls) + 1]] <<- list(fun = "thetaf", h = h, lambda = lambda)
            thetaf_orig(y = y, h = h)
        },
        .package = "forecast"
    )

    model_fit <- exp_smoothing(smooth_level = 0.2) %>%
        parsnip::set_engine("croston", type = "sba") %>%
        parsnip::fit(value ~ date, data = train)
    preds <- predict(model_fit, future)$.pred

    last_call <- calls[[length(calls)]]
    expect_equal(last_call$fun, "croston")
    expect_equal(last_call$h, 30)
    expect_equal(last_call$type, "sba")
    expect_equal(preds, as.numeric(croston_orig(train$value, h = 30, alpha = 0.2)$mean))

    model_fit <- exp_smoothing() %>%
        parsnip::set_engine("theta", lambda = 0) %>%
        parsnip::fit(value ~ date, data = train)
    preds <- predict(model_fit, future)$.pred

    last_call <- calls[[length(calls)]]
    expect_equal(last_call$fun, "thetaf")
    expect_equal(last_call$h, 30)
    expect_equal(last_call$lambda, 0)
    expect_length(preds, 30)

})


# P1-5: ALL-CONSTANT REGRESSORS ----

test_that("engines fit without xreg when every regressor is constant", {

    skip_if_not_installed("xgboost")

    # Show the rate-limited message on every call, whatever ran earlier in
    # the session
    rlang::local_options(rlib_message_verbosity = "verbose")

    data_tbl <- m750 %>% dplyr::mutate(event = 0)
    train    <- data_tbl[1:300, ]
    test     <- data_tbl[301:306, ]

    specs <- list(
        arima      = arima_reg(seasonal_period = 12, non_seasonal_ar = 1) %>%
            parsnip::set_engine("arima"),
        auto_arima = arima_reg(seasonal_period = 12) %>%
            parsnip::set_engine("auto_arima"),
        stlm_arima = seasonal_reg(seasonal_period_1 = 12) %>%
            parsnip::set_engine("stlm_arima"),
        arima_xgb  = arima_boost(
            seasonal_period = 12, non_seasonal_ar = 1, non_seasonal_differences = 0,
            non_seasonal_ma = 0, seasonal_ar = 0, seasonal_differences = 1, seasonal_ma = 0
        ) %>%
            parsnip::set_engine("arima_xgboost")
    )

    for (spec in specs) {
        expect_no_warning(expect_message(
            model_fit <- parsnip::fit(spec, value ~ date + event, data = train),
            "Every external regressor is constant"
        ))
        expect_null(model_fit$fit$extras$xreg_recipe)
        preds <- predict(model_fit, test)$.pred
        expect_length(preds, 6)
        expect_true(all(is.finite(preds)))
    }

})


test_that("a constant id column gives one message and no warning", {

    skip_if_not_installed("prophet")

    # A single-series workflow whose only extra predictor is a constant id
    train <- m750[1:280, ]
    test  <- m750[281:290, ]

    wflw <- workflows::workflow() %>%
        workflows::add_recipe(recipes::recipe(value ~ ., data = train)) %>%
        workflows::add_model(prophet_reg() %>% parsnip::set_engine("prophet"))

    local({
        rlang::local_options(rlib_message_verbosity = "verbose")
        expect_no_warning(expect_message(
            wflw_fit <- parsnip::fit(wflw, train),
            "Every external regressor is constant in the training data, so the model is fit without regressors"
        ))
        expect_length(predict(wflw_fit, test)$.pred, 10)
    })

    # With the default verbosity rlang shows the message at most once every
    # 8 hours: whatever ran earlier, the second of two fits in a row is quiet
    rlang::local_options(rlib_message_verbosity = "default")
    suppressMessages(parsnip::fit(wflw, train))
    expect_no_message(parsnip::fit(wflw, train), message = "Every external regressor")

})


test_that("models saved with a 0-column xreg recipe still predict", {

    # Before create_xreg_recipe() returned NULL, a fit whose regressors were
    # all constant stored a prepared recipe that leaves no columns, and
    # nnetar and smooth_es fitted with a 0-column xreg
    train <- m750[1:280, ]
    test  <- m750[281:290, ]

    old_recipe <- recipes::prep(create_xreg_recipe(train[, c("date", "id")], prepare = FALSE))
    expect_equal(ncol(recipes::juice(old_recipe)), 0L)

    # nnetar: the stored model was fitted with a 0-column xreg
    set.seed(123)
    model_fit <- suppressMessages(
        nnetar_reg() %>%
            parsnip::set_engine("nnetar") %>%
            parsnip::fit(value ~ date + id, data = train)
    )
    xreg_old <- as.matrix(recipes::juice(old_recipe))
    set.seed(123)
    model_fit$fit$models$model_1 <- forecast::nnetar(
        stats::ts(train$value, frequency = 12), xreg = xreg_old
    )
    model_fit$fit$extras$xreg_recipe <- old_recipe

    preds <- predict(model_fit, test)$.pred
    expect_length(preds, 10)
    expect_true(all(is.finite(preds)))

    # smooth_es: the same forecast as a fit that stores no recipe
    skip_if_not_installed("smooth")
    model_fit <- suppressMessages(
        exp_smoothing(error = "additive", trend = "none", season = "additive") %>%
            parsnip::set_engine("smooth_es") %>%
            parsnip::fit(value ~ date + id, data = train)
    )
    expected <- predict(model_fit, test)$.pred
    model_fit$fit$extras$xreg_recipe <- old_recipe

    expect_equal(predict(model_fit, test)$.pred, expected)

})


# P1-11: AUTO_ADAM SELECTION ----

test_that("auto_adam selects orders only when none is set and fits one distribution by default", {

    skip_if_not_installed("smooth")

    train <- m750[1:72, ]

    default_orders <- eval(formals(smooth::auto.adam)$orders)

    # Record the arguments auto.adam() receives, then fit a cheap model so
    # the bridge can finish. The mock keeps the real formals.
    received  <- NULL
    adam_orig <- smooth::adam
    auto_adam_mock <- function() NULL
    formals(auto_adam_mock) <- formals(smooth::auto.adam)
    body(auto_adam_mock) <- quote({
        received <<- as.list(match.call())[-1]
        adam_orig(data, model = "ANN", lags = 1)
    })
    testthat::local_mocked_bindings(auto.adam = auto_adam_mock, .package = "smooth")

    fit_spec <- function(spec) {
        parsnip::fit(spec, value ~ date, data = train)
    }

    # No order set: smooth's maximums with selection, one distribution, no
    # constant
    expect_no_warning(fit_spec(
        adam_reg(seasonal_period = 12) %>% parsnip::set_engine("auto_adam")
    ))
    expect_true(received$orders$select)
    expect_equal(received$orders$ar, default_orders$ar)
    expect_equal(received$orders$i, default_orders$i)
    expect_equal(received$orders$ma, default_orders$ma)
    expect_equal(received$distribution, "default")
    expect_false("constant" %in% names(received))

    # Any order set: the orders are fixed, unset ones at 0, and the constant
    # is passed on
    expect_no_warning(fit_spec(
        adam_reg(seasonal_period = 12, non_seasonal_ar = 1, seasonal_ma = 0, use_constant = TRUE) %>%
            parsnip::set_engine("auto_adam")
    ))
    expect_false(received$orders$select)
    expect_equal(received$orders$ar, c(1, 0))
    expect_equal(received$orders$i, c(0, 0))
    expect_equal(received$orders$ma, c(0, 0))
    expect_true(received$constant)
    expect_equal(received$distribution, "default")

    # select_order = TRUE makes the orders that are set maximums
    fit_spec(
        adam_reg(seasonal_period = 12, non_seasonal_ar = 1, seasonal_ma = 0, select_order = TRUE) %>%
            parsnip::set_engine("auto_adam")
    )
    expect_true(received$orders$select)
    expect_equal(received$orders$ar, c(1, default_orders$ar[2]))
    expect_equal(received$orders$ma, c(default_orders$ma[1], 0))

    # select_order = FALSE with no order set fits no ARIMA terms
    fit_spec(
        adam_reg(seasonal_period = 12, select_order = FALSE) %>%
            parsnip::set_engine("auto_adam")
    )
    expect_false(received$orders$select)
    expect_equal(received$orders$ar, c(0, 0))
    expect_equal(received$orders$i, c(0, 0))
    expect_equal(received$orders$ma, c(0, 0))

    # Several distributions are passed on in full so auto.adam() selects
    # among them
    fit_spec(
        adam_reg(seasonal_period = 12, distribution = c("dnorm", "dlaplace")) %>%
            parsnip::set_engine("auto_adam")
    )
    expect_equal(received$distribution, c("dnorm", "dlaplace"))

    # A constant cannot be passed on while auto.adam() selects orders
    expect_warning(
        fit_spec(
            adam_reg(seasonal_period = 12, use_constant = TRUE) %>%
                parsnip::set_engine("auto_adam")
        ),
        "use_constant"
    )
    expect_true(received$orders$select)
    expect_false("constant" %in% names(received))

})

test_that("auto_adam fits the orders the user sets", {

    skip_if_not_installed("smooth")

    # The orders are fixed, so the model has the ARIMA terms that were set
    model_fit <- adam_reg(non_seasonal_ar = 1, non_seasonal_ma = 1) %>%
        parsnip::set_engine("auto_adam") %>%
        parsnip::fit(value ~ date, data = m750)

    fitted_orders <- smooth::orders(model_fit$fit$models$model_1)
    expect_equal(fitted_orders$ar[1], 1)
    expect_equal(fitted_orders$i[1], 0)
    expect_equal(fitted_orders$ma[1], 1)
    expect_length(model_fit$fit$models$model_1$distribution, 1)

})


# P1-12: SMOOTH_ES ENGINE ARGUMENTS ----

test_that("smooth_es accepts model and phi engine arguments", {

    skip_if_not_installed("smooth")

    model_fit <- exp_smoothing() %>%
        parsnip::set_engine("smooth_es", model = "MAdM") %>%
        parsnip::fit(value ~ date, data = air_train)

    expect_equal(model_fit$fit$models$model_1$model, "ETS(MAdM)")

    model_fit <- exp_smoothing(error = "additive", trend = "additive_damped", season = "additive") %>%
        parsnip::set_engine("smooth_es", phi = 0.9) %>%
        parsnip::fit(value ~ date, data = air_train)

    expect_equal(unname(model_fit$fit$models$model_1$phi), 0.9)
    expect_length(predict(model_fit, air_test)$.pred, 24)

})

test_that("smooth_es assigns smoothing parameters by name", {

    skip_if_not_installed("smooth")

    # beta on a model without trend must not become alpha
    model_fit <- exp_smoothing(error = "additive", trend = "none", season = "none", smooth_trend = 0.1) %>%
        parsnip::set_engine("smooth_es") %>%
        parsnip::fit(value ~ date, data = air_train)

    persistence <- model_fit$fit$models$model_1$persistence
    expect_false(isTRUE(all.equal(unname(persistence[["alpha"]]), 0.1)))

    # gamma without beta stays on the seasonal component
    model_fit <- exp_smoothing(
        error = "additive", trend = "additive", season = "additive",
        smooth_level = 0.3, smooth_seasonal = 0.1
    ) %>%
        parsnip::set_engine("smooth_es") %>%
        parsnip::fit(value ~ date, data = air_train)

    persistence <- model_fit$fit$models$model_1$persistence
    expect_equal(unname(persistence[["alpha"]]), 0.3)
    expect_equal(unname(persistence[["gamma"]]), 0.1)

    # With automatic components the parameters cannot be used
    expect_warning(
        exp_smoothing(smooth_level = 0.3) %>%
            parsnip::set_engine("smooth_es") %>%
            parsnip::fit(value ~ date, data = air_train),
        "Smoothing parameters are ignored"
    )

})


# P1-13: DIALS FUNCTIONS IN THE TUNING REGISTRY ----

test_that("every fcflow dials function in the registry exists and is exported", {

    models <- c(
        "adam_reg", "arima_boost", "arima_reg", "exp_smoothing", "intermittent_reg",
        "naive_reg", "nnetar_reg", "prophet_boost", "prophet_reg", "seasonal_reg",
        "temporal_hierarchy", "window_reg"
    )

    exports <- getNamespaceExports("fcflow")
    for (model in models) {
        args <- parsnip::get_from_env(paste0(model, "_args"))
        for (i in seq_len(nrow(args))) {
            f <- args$func[[i]]
            # id names a column and is documented as not tunable
            if (identical(f$pkg, "fcflow") && args$parsnip[i] != "id") {
                expect_true(f$fun %in% exports, info = paste(model, args$parsnip[i]))
            }
        }
    }

})

test_that("outliers_ci, logistic_cap and logistic_floor can be tuned", {

    skip_if_not_installed("tune")

    params <- adam_reg(outliers_ci = tune::tune()) %>%
        parsnip::set_engine("auto_adam") %>%
        tune::extract_parameter_set_dials()

    expect_equal(params$id, "outliers_ci")
    grid <- dials::grid_regular(params, levels = 3)
    expect_true(all(grid$outliers_ci >= 0.9 & grid$outliers_ci <= 0.999))

    for (spec in list(
        prophet_reg(growth = "logistic", logistic_cap = tune::tune(), logistic_floor = tune::tune()) %>%
            parsnip::set_engine("prophet"),
        prophet_boost(growth = "logistic", logistic_cap = tune::tune(), logistic_floor = tune::tune()) %>%
            parsnip::set_engine("prophet_xgboost")
    )) {
        params <- tune::extract_parameter_set_dials(spec)
        expect_setequal(params$id, c("logistic_cap", "logistic_floor"))

        # The range is on the outcome scale and must be set by the user
        params <- params %>%
            update(
                logistic_cap   = logistic_cap(c(10000, 12000)),
                logistic_floor = logistic_floor(c(0, 1000))
            )
        grid <- dials::grid_regular(params, levels = 2)
        expect_equal(nrow(grid), 4)
        expect_true(all(grid$logistic_cap >= 10000))
    }

})


# P1-42: PROPHET STAN ARGUMENTS AND LOGISTIC CAP ----

test_that("prophet engines pass Stan arguments to fit.prophet", {

    skip_if_not_installed("prophet")
    skip_if_not_installed("xgboost")

    train <- m750[1:200, ]

    stan_dots <- NULL
    fit_prophet_orig <- prophet::fit.prophet
    testthat::local_mocked_bindings(
        fit.prophet = function(m, df, ...) {
            stan_dots <<- list(...)
            fit_prophet_orig(m, df, ...)
        },
        .package = "prophet"
    )

    model_fit <- prophet_reg() %>%
        parsnip::set_engine("prophet", algorithm = "Newton", iter = 500, holidays = NULL) %>%
        parsnip::fit(value ~ date, data = train)

    expect_equal(stan_dots, list(algorithm = "Newton", iter = 500))

    model_fit <- prophet_boost() %>%
        parsnip::set_engine("prophet_xgboost", stan_args = list(algorithm = "Newton")) %>%
        parsnip::fit(value ~ date, data = train)

    expect_equal(stan_dots, list(algorithm = "Newton"))

    expect_error(
        prophet_boost() %>%
            parsnip::set_engine("prophet_xgboost", stan_args = "Newton") %>%
            parsnip::fit(value ~ date, data = train),
        "stan_args"
    )

})

test_that("prophet engines require logistic_cap for logistic growth", {

    skip_if_not_installed("prophet")
    skip_if_not_installed("xgboost")

    train <- m750[1:200, ]

    expect_error(
        prophet_reg(growth = "logistic", logistic_floor = 0) %>%
            parsnip::set_engine("prophet") %>%
            parsnip::fit(value ~ date, data = train),
        "logistic_cap"
    )

    expect_error(
        prophet_boost(growth = "logistic", logistic_floor = 0) %>%
            parsnip::set_engine("prophet_xgboost") %>%
            parsnip::fit(value ~ date, data = train),
        "logistic_cap"
    )

    # A cap alone is enough
    model_fit <- prophet_reg(growth = "logistic", logistic_cap = 12000) %>%
        parsnip::set_engine("prophet") %>%
        parsnip::fit(value ~ date, data = train)

    expect_length(predict(model_fit, m750[201:212, ])$.pred, 12)

})


# P1-43: ETS SMOOTHING PARAMETER RANGES ----

test_that("default smoothing parameter ranges give candidates ets can fit", {

    for (param in list(smooth_level(), smooth_trend(), smooth_seasonal())) {
        range <- unlist(param$range)
        expect_gt(range[["lower"]], 0)
        expect_lt(range[["upper"]], 1)
    }

    # The extremes of a regular grid on alpha must fit
    grid <- dials::grid_regular(smooth_level(), levels = 3)

    for (alpha in grid$smooth_level) {
        model_fit <- exp_smoothing(
            error = "additive", trend = "none", season = "none", smooth_level = alpha
        ) %>%
            parsnip::set_engine("ets") %>%
            parsnip::fit(value ~ date, data = air_train)

        expect_equal(unname(model_fit$fit$models$model_1$par[["alpha"]]), alpha)
    }

})


# P1-45: BOOSTED MODELS WITH GAPS IN THE OUTCOME ----

test_that("boosted models train XGBoost on rows with finite residuals", {

    skip_if_not_installed("prophet")
    skip_if_not_installed("xgboost")

    data_tbl <- m750 %>%
        dplyr::mutate(month = as.numeric(lubridate::month(date)))
    train <- data_tbl[1:280, ]
    test  <- data_tbl[281:306, ]
    train$value[c(50, 51, 120)] <- NA

    # A recipe keeps rows with a missing outcome
    rec <- recipes::recipe(value ~ date + month, data = train)

    specs <- list(
        arima_boost(
            seasonal_period = 12, non_seasonal_ar = 1, non_seasonal_differences = 0,
            non_seasonal_ma = 0, seasonal_ar = 0, seasonal_differences = 1, seasonal_ma = 0
        ) %>%
            parsnip::set_engine("arima_xgboost"),
        prophet_boost() %>%
            parsnip::set_engine("prophet_xgboost")
    )

    for (spec in specs) {
        wflw_fit <- workflows::workflow() %>%
            workflows::add_recipe(rec) %>%
            workflows::add_model(spec) %>%
            parsnip::fit(train)

        expect_false(is.null(wflw_fit$fit$fit$fit$models$model_2))

        preds <- predict(wflw_fit, test)$.pred
        expect_length(preds, 26)
        expect_true(all(is.finite(preds)))
    }

    # The wrapper drops rows without a label
    xgb <- xgboost_impl(
        x = data.frame(a = c(1, 2, 3, 4, 5, 6)),
        y = c(1, NA, 3, Inf, 5, 6),
        nrounds = 2
    )
    expect_s3_class(xgb, "xgb.Booster")

})


# P1-44: NAIVE AND SNAIVE WITH MISSING VALUES AND SHORT SERIES ----

# Monthly series whose value is the month number, so a correct seasonal
# naive forecast returns the month number of each forecast date
month_tbl <- function(n, id = "A", start = as.Date("2020-01-01")) {
    dates <- seq(start, by = "month", length.out = n)
    tibble::tibble(id = id, date = dates, value = as.numeric(lubridate::month(dates)))
}
future_tbl <- function(last, h = 12, id = "A") {
    dates <- seq(last, by = "month", length.out = h + 1)[-1]
    tibble::tibble(id = id, date = dates, value = NA_real_)
}

test_that("naive uses the last non-missing value of each series", {

    train <- month_tbl(36)
    train$value[36] <- NA

    expect_warning(
        model_fit <- naive_reg() %>%
            parsnip::set_engine("naive") %>%
            parsnip::fit_xy(x = train[, "date"], y = train$value),
        "with missing values"
    )
    expect_equal(predict(model_fit, future_tbl(train$date[36], 3))$.pred, rep(11, 3))

    train <- dplyr::bind_rows(month_tbl(36, "A"), month_tbl(36, "B"))
    train$value[72] <- NA

    expect_warning(
        model_fit <- naive_reg(id = "id") %>%
            parsnip::set_engine("naive") %>%
            parsnip::fit_xy(x = train[, c("id", "date")], y = train$value),
        "with missing values"
    )
    new_data <- dplyr::bind_rows(future_tbl(train$date[36], 2, "A"), future_tbl(train$date[36], 2, "B"))
    expect_equal(predict(model_fit, new_data)$.pred, c(12, 12, 11, 11))

})

test_that("snaive places values by date and skips missing values", {

    expected <- as.numeric(1:12)

    # Missing values in the last season take the previous season's value
    train <- month_tbl(36)
    train$value[c(30, 36)] <- NA

    expect_warning(
        model_fit <- naive_reg(seasonal_period = 12) %>%
            parsnip::set_engine("snaive") %>%
            parsnip::fit_xy(x = train[, "date"], y = train$value),
        "last season"
    )
    expect_equal(predict(model_fit, future_tbl(train$date[36]))$.pred, expected)

    # Trailing rows dropped by the formula interface do not shift the season
    train <- month_tbl(36)
    train$value[35:36] <- NA

    model_fit <- naive_reg(seasonal_period = 12) %>%
        parsnip::set_engine("snaive") %>%
        parsnip::fit(value ~ date, data = train)

    expect_equal(predict(model_fit, future_tbl(train$date[36]))$.pred, expected)

    # Forecasts follow the dates of new_data, not its row order
    new_data <- future_tbl(train$date[36]) %>% dplyr::arrange(dplyr::desc(date))
    expect_equal(predict(model_fit, new_data)$.pred, rev(expected))

    # Panel data
    train <- dplyr::bind_rows(month_tbl(36, "A"), month_tbl(36, "B"))
    train$value[c(30, 72)] <- NA

    expect_warning(
        model_fit <- naive_reg(id = "id", seasonal_period = 12) %>%
            parsnip::set_engine("snaive") %>%
            parsnip::fit_xy(x = train[, c("id", "date")], y = train$value),
        "last season"
    )
    new_data <- dplyr::bind_rows(future_tbl(train$date[36], 12, "A"), future_tbl(train$date[36], 12, "B"))
    expect_equal(predict(model_fit, new_data)$.pred, c(expected, expected))

})

test_that("snaive measures the time step within each series of a panel", {

    # A dated on month starts, B on month ends: the pooled dates are not
    # one month apart, but each series is
    starts <- seq(as.Date("2020-01-01"), by = "month", length.out = 36)
    train  <- dplyr::bind_rows(
        month_tbl(36, "A"),
        month_tbl(36, "B") %>% dplyr::mutate(date = seq(as.Date("2020-02-01"), by = "month", length.out = 36) - 1)
    )
    new_data <- dplyr::bind_rows(
        future_tbl(starts[36], 6, "A"),
        tibble::tibble(id = "B", date = seq(as.Date("2023-02-01"), by = "month", length.out = 6) - 1)
    )

    model_fit <- naive_reg(id = "id", seasonal_period = 12) %>%
        parsnip::set_engine("snaive") %>%
        parsnip::fit(value ~ date + id, data = train)

    expect_equal(model_fit$fit$extras$step, list(unit = "months", size = 1))
    expect_equal(predict(model_fit, new_data)$.pred, c(1:6, 1:6))

    # Weekly series reported on Sundays (A) and Mondays (B)
    week_tbl <- function(id, start, n, offset) {
        tibble::tibble(
            id    = id,
            date  = seq(start, by = "week", length.out = n),
            value = (seq_len(n) - 1) %% 7 + 1 + offset
        )
    }
    train <- dplyr::bind_rows(
        week_tbl("A", as.Date("2020-01-05"), 21, 0),
        week_tbl("B", as.Date("2020-01-06"), 21, 100)
    )
    new_data <- dplyr::bind_rows(
        week_tbl("A", as.Date("2020-01-05") + 21 * 7, 7, 0),
        week_tbl("B", as.Date("2020-01-06") + 21 * 7, 7, 100)
    )

    model_fit <- naive_reg(id = "id", seasonal_period = 7) %>%
        parsnip::set_engine("snaive") %>%
        parsnip::fit(value ~ date + id, data = train)

    expect_equal(predict(model_fit, new_data)$.pred, new_data$value)

})

test_that("snaive keeps an interior row dropped by the formula interface in its season", {

    # value = month + 100 * (year - 2015); June 2017 and April 2018 missing
    dates <- seq(as.Date("2015-01-01"), by = "month", length.out = 48)
    train <- tibble::tibble(
        date  = dates,
        value = as.numeric(lubridate::month(dates)) + 100 * (lubridate::year(dates) - 2015)
    )
    train$value[c(30, 40)] <- NA

    expect_warning(
        model_fit <- naive_reg(seasonal_period = 12) %>%
            parsnip::set_engine("snaive") %>%
            parsnip::fit(value ~ date, data = train),
        "last season"
    )

    # Only April takes the value from the year before
    expect_equal(
        predict(model_fit, future_tbl(dates[48]))$.pred,
        c(301, 302, 303, 204, 305:312)
    )

})

test_that("snaive fitted values keep the season when a row is missing", {

    # Month numbers with March 2021 missing, as na.omit would drop it
    train <- month_tbl(36)[-15, ]

    model_fit <- naive_reg(seasonal_period = 12) %>%
        parsnip::set_engine("snaive") %>%
        parsnip::fit(value ~ date, data = train)
    expect_equal(model_fit$fit$extras$step$unit, "months")

    # Each fitted value is the value 12 months earlier. The first year and
    # March 2022, whose month a year earlier is missing, have none.
    no_prev  <- train$date < as.Date("2021-01-01") | train$date == as.Date("2022-03-01")
    expected <- ifelse(no_prev, NA_real_, train$value)
    expect_equal(model_fit$fit$data$.fitted, expected)

    # A calibration window inside the training data uses the fitted values
    in_window  <- function(data) {
        dplyr::filter(data, date >= as.Date("2021-06-01"), date <= as.Date("2022-02-01"))
    }
    calib_data <- in_window(train)
    calib_tbl  <- fc_table(model_fit) %>% fc_calibrate(calib_data)
    expect_equal(calib_tbl$.type, "Fitted")
    expect_equal(fc_accuracy(calib_tbl)$mae, 0)

    # The same for one series of a panel
    panel <- dplyr::bind_rows(month_tbl(36, "A"), month_tbl(36, "B")[-15, ])
    panel_fit <- naive_reg(id = "id", seasonal_period = 12) %>%
        parsnip::set_engine("snaive") %>%
        parsnip::fit(value ~ date + id, data = panel)
    expect_equal(panel_fit$fit$data$.fitted[panel$id == "B"], expected)

    calib_panel <- fc_table(panel_fit) %>%
        fc_calibrate(in_window(panel), id = "id")
    expect_equal(calib_panel$.type, "Fitted")
    expect_equal(fc_accuracy(calib_panel, acc_by_id = TRUE)$mae, c(0, 0))

    # Business-day data placed by row order still lags by rows
    days <- seq(as.Date("2024-01-01"), by = "day", length.out = 60)
    days <- days[!format(days, "%u") %in% c("6", "7")]
    day_tbl <- tibble::tibble(date = days, value = seq_along(days) * 1.0)
    day_fit <- naive_reg(seasonal_period = 5) %>%
        parsnip::set_engine("snaive") %>%
        parsnip::fit(value ~ date, data = day_tbl)
    expect_equal(day_fit$fit$extras$step$unit, "rows")
    expect_equal(day_fit$fit$data$.fitted, c(rep(NA, 5), head(day_tbl$value, -5)))

})

test_that("snaive follows row order for business-day data", {

    # Weekdays only; value = day of the week (1 = Monday). Weekends are
    # gaps in the calendar, not missing rows.
    weekdays_tbl <- function(from, to) {
        dates <- seq(as.Date(from), as.Date(to), by = "day")
        dates <- dates[!format(dates, "%u") %in% c("6", "7")]
        tibble::tibble(date = dates, value = as.numeric(format(dates, "%u")))
    }
    train <- weekdays_tbl("2024-01-01", "2024-03-29")
    test  <- weekdays_tbl("2024-04-01", "2024-04-12")

    for (period in list(5, "auto", "1 week")) {
        model_fit <- naive_reg(seasonal_period = !!period) %>%
            parsnip::set_engine("snaive") %>%
            parsnip::fit(value ~ date, data = train)

        expect_equal(model_fit$fit$extras$period, 5)
        expect_equal(predict(model_fit, test)$.pred, test$value)
    }

    # Forecasts follow the order of the dates, not of the rows
    expect_equal(predict(model_fit, test[10:1, ])$.pred, test$value[10:1])

    # A missing last value takes the value one season earlier
    train_na <- train
    train_na$value[nrow(train_na)] <- NA
    expect_warning(
        model_fit <- naive_reg(seasonal_period = 5) %>%
            parsnip::set_engine("snaive") %>%
            parsnip::fit_xy(x = train_na[, "date"], y = train_na$value),
        "last season"
    )
    expect_equal(predict(model_fit, test)$.pred, test$value)

    # Panel of business-day series
    panel <- dplyr::bind_rows(
        dplyr::mutate(train, id = "A"),
        dplyr::mutate(train, id = "B", value = value + 100)
    )
    new_data <- dplyr::bind_rows(
        dplyr::mutate(test, id = "A"),
        dplyr::mutate(test, id = "B", value = value + 100)
    )
    model_fit <- naive_reg(id = "id", seasonal_period = 5) %>%
        parsnip::set_engine("snaive") %>%
        parsnip::fit(value ~ date + id, data = panel)

    expect_equal(predict(model_fit, new_data)$.pred, new_data$value)

    # Calibration on the business days after the training data
    accuracy_tbl <- fc_table(
        naive_reg(seasonal_period = 5) %>%
            parsnip::set_engine("snaive") %>%
            parsnip::fit(value ~ date, data = train)
    ) %>%
        fc_calibrate(test) %>%
        fc_accuracy()

    expect_equal(accuracy_tbl$mae, 0)

})

test_that("snaive keeps business-day rows with missing values through fit_xy and recipes", {

    # Row order places business days, so a row missing from the last season
    # would shift it. fit_xy() and a workflow with a recipe keep rows with a
    # missing value, as the naive_reg() docs advise.
    weekdays_tbl <- function(from, to) {
        dates <- seq(as.Date(from), as.Date(to), by = "day")
        dates <- dates[!format(dates, "%u") %in% c("6", "7")]
        tibble::tibble(date = dates, value = as.numeric(format(dates, "%u")))
    }
    train <- weekdays_tbl("2024-01-01", "2024-03-29")
    test  <- weekdays_tbl("2024-04-01", "2024-04-12")

    # Missing Wednesday inside the last season
    train_na <- train
    train_na$value[nrow(train_na) - 2] <- NA
    expect_warning(
        model_fit <- naive_reg(seasonal_period = 5) %>%
            parsnip::set_engine("snaive") %>%
            parsnip::fit_xy(x = train_na[, "date"], y = train_na$value),
        "last season"
    )
    expect_equal(model_fit$fit$extras$step$unit, "rows")
    expect_equal(predict(model_fit, test)$.pred, test$value)

    # Missing last value, fitted through a workflow with a recipe
    train_na <- train
    train_na$value[nrow(train_na)] <- NA
    expect_warning(
        wflw_fit <- workflows::workflow() %>%
            workflows::add_model(naive_reg(seasonal_period = 5) %>% parsnip::set_engine("snaive")) %>%
            workflows::add_recipe(recipes::recipe(value ~ date, data = train_na)) %>%
            parsnip::fit(train_na),
        "last season"
    )
    expect_equal(predict(wflw_fit, test)$.pred, test$value)

})

test_that("snaive follows row order for semi-monthly data", {

    # Semi-monthly data (1st and 15th): spacings of 13 to 17 days, 24 rows
    # a year; value = position in the year
    dates <- sort(c(
        seq(as.Date("2020-01-01"), by = "month", length.out = 60),
        seq(as.Date("2020-01-15"), by = "month", length.out = 60)
    ))
    semi <- tibble::tibble(
        date  = dates,
        value = as.numeric((lubridate::month(dates) - 1) * 2 + (lubridate::day(dates) == 15) + 1)
    )
    train <- semi[1:96, ]
    test  <- semi[97:108, ]

    for (period in list(24, "auto")) {
        expect_no_warning(
            model_fit <- naive_reg(seasonal_period = !!period) %>%
                parsnip::set_engine("snaive") %>%
                parsnip::fit(value ~ date, data = train)
        )
        expect_equal(model_fit$fit$extras$period, 24)
        expect_equal(predict(model_fit, test)$.pred, test$value)
    }

})

test_that("snaive follows row order for dekadal data", {

    # Dekadal data (1st, 11th and 21st): spacings of 8 to 11 days, 36 rows a
    # year; value = position in the year
    dates <- sort(c(
        seq(as.Date("2018-01-01"), by = "month", length.out = 72),
        seq(as.Date("2018-01-11"), by = "month", length.out = 72),
        seq(as.Date("2018-01-21"), by = "month", length.out = 72)
    ))
    dekad <- tibble::tibble(
        date  = dates,
        value = as.numeric((lubridate::month(dates) - 1) * 3 + (lubridate::day(dates) - 1) %/% 10 + 1)
    )
    train <- dekad[1:180, ]
    test  <- dekad[181:192, ]

    model_fit <- naive_reg(seasonal_period = 36) %>%
        parsnip::set_engine("snaive") %>%
        parsnip::fit(value ~ date, data = train)

    expect_equal(predict(model_fit, test)$.pred, test$value)

})

test_that("snaive follows row order for intraday bars with overnight gaps", {

    # 30-minute bars from 09:30 to 15:30 on business days; value = bar 1 to 13
    days <- seq(as.Date("2024-01-01"), as.Date("2024-03-29"), by = "day")
    days <- days[!format(days, "%u") %in% c("6", "7")]
    times <- as.POSIXct(paste(rep(days, each = 13), "09:30:00"), tz = "UTC") +
        rep(0:12, length(days)) * 1800
    bars  <- tibble::tibble(date = times, value = as.numeric(rep(1:13, length(days))))
    train <- utils::head(bars, nrow(bars) - 26)
    test  <- utils::tail(bars, 26)

    model_fit <- naive_reg() %>%
        parsnip::set_engine("snaive") %>%
        parsnip::fit(value ~ date, data = train)

    expect_equal(model_fit$fit$extras$period, 13)
    expect_equal(predict(model_fit, test)$.pred, test$value)

})

test_that("snaive chooses row order for each series of a panel", {

    # Store A opens every day, store B on weekdays only
    days <- seq(as.Date("2024-01-01"), as.Date("2024-03-31"), by = "day")
    bdays <- days[!format(days, "%u") %in% c("6", "7")]
    future_days  <- seq(as.Date("2024-04-01"), as.Date("2024-04-14"), by = "day")
    future_bdays <- future_days[!format(future_days, "%u") %in% c("6", "7")]

    weekday <- function(d) as.numeric(format(d, "%u"))
    train <- dplyr::bind_rows(
        tibble::tibble(id = "A", date = days,  value = weekday(days)),
        tibble::tibble(id = "B", date = bdays, value = weekday(bdays) + 100)
    )
    new_data <- dplyr::bind_rows(
        tibble::tibble(id = "A", date = future_days,  value = weekday(future_days)),
        tibble::tibble(id = "B", date = future_bdays, value = weekday(future_bdays) + 100)
    )

    model_fit <- naive_reg(id = "id", seasonal_period = 5) %>%
        parsnip::set_engine("snaive") %>%
        parsnip::fit(value ~ date + id, data = train)
    preds <- predict(model_fit, new_data)$.pred

    # Each series forecasts as it does when fitted alone
    fit_alone <- function(tbl) {
        naive_reg(seasonal_period = 5) %>%
            parsnip::set_engine("snaive") %>%
            parsnip::fit(value ~ date, data = tbl)
    }
    is_a <- new_data$id == "A"
    expect_equal(preds[!is_a], new_data$value[!is_a])
    expect_equal(
        preds[is_a],
        predict(fit_alone(train[train$id == "A", ]), new_data[is_a, ])$.pred
    )

})

test_that("snaive follows row order for a 6-day week with the auto period", {

    # Open Monday to Saturday; value = weekday 1 to 6
    days  <- seq(as.Date("2024-01-01"), as.Date("2024-03-30"), by = "day")
    days  <- days[format(days, "%u") != "7"]
    train <- tibble::tibble(date = days, value = as.numeric(format(days, "%u")))
    future_days <- seq(as.Date("2024-04-01"), as.Date("2024-04-13"), by = "day")
    future_days <- future_days[format(future_days, "%u") != "7"]
    test  <- tibble::tibble(date = future_days, value = as.numeric(format(future_days, "%u")))

    model_fit <- naive_reg() %>%
        parsnip::set_engine("snaive") %>%
        parsnip::fit(value ~ date, data = train)

    expect_equal(model_fit$fit$extras$period, 6)
    expect_equal(predict(model_fit, test)$.pred, rep(1:6, 2))

    acc <- fc_table(model_fit) %>%
        fc_calibrate(test) %>%
        fc_accuracy()
    expect_equal(acc$mae, 0)

    # Two weeks per season
    model_fit_12 <- naive_reg(seasonal_period = 12) %>%
        parsnip::set_engine("snaive") %>%
        parsnip::fit(value ~ date, data = train)

    expect_equal(predict(model_fit_12, test)$.pred, rep(1:6, 2))

})

test_that("snaive follows row order for intraday sessions shorter than a day", {

    # Hourly bars from 00:00 to 20:00 every day; value = bar 1 to 21
    days  <- seq(as.Date("2024-01-01"), as.Date("2024-01-31"), by = "day")
    times <- as.POSIXct(paste(rep(days, each = 21), "00:00:00"), tz = "UTC") +
        rep(0:20, length(days)) * 3600
    bars  <- tibble::tibble(date = times, value = as.numeric(rep(1:21, length(days))))
    train <- utils::head(bars, nrow(bars) - 25)
    test  <- utils::tail(bars, 25)

    model_fit <- naive_reg() %>%
        parsnip::set_engine("snaive") %>%
        parsnip::fit(value ~ date, data = train)

    expect_equal(model_fit$fit$extras$period, 21)
    expect_equal(predict(model_fit, test)$.pred, test$value)

})

test_that("snaive lists a 6-day series of a panel in rows_ids", {

    # Store A opens Monday to Saturday, store B every day
    days  <- seq(as.Date("2024-01-01"), as.Date("2024-03-30"), by = "day")
    sdays <- days[format(days, "%u") != "7"]
    future_days  <- seq(as.Date("2024-04-01"), as.Date("2024-04-13"), by = "day")
    future_sdays <- future_days[format(future_days, "%u") != "7"]

    weekday <- function(d) as.numeric(format(d, "%u"))
    train <- dplyr::bind_rows(
        tibble::tibble(id = "A", date = sdays, value = weekday(sdays)),
        tibble::tibble(id = "B", date = days,  value = as.numeric(seq_along(days)))
    )
    new_data <- dplyr::bind_rows(
        tibble::tibble(id = "A", date = future_sdays, value = weekday(future_sdays)),
        tibble::tibble(id = "B", date = future_days,  value = 0)
    )

    model_fit <- naive_reg(id = "id", seasonal_period = 6) %>%
        parsnip::set_engine("snaive") %>%
        parsnip::fit(value ~ date + id, data = train)

    expect_equal(model_fit$fit$extras$step$rows_ids, "A")

    preds <- predict(model_fit, new_data)$.pred
    is_a  <- new_data$id == "A"
    expect_equal(preds[is_a], rep(1:6, 2))

    # Store B forecasts as it does when fitted alone
    fit_b <- naive_reg(seasonal_period = 6) %>%
        parsnip::set_engine("snaive") %>%
        parsnip::fit(value ~ date, data = train[train$id == "B", ])
    expect_equal(preds[!is_a], predict(fit_b, new_data[!is_a, ])$.pred)

})

test_that("snaive places daily data with many missing values by date", {

    # 22 of 140 daily values missing, one of them in the last season; the
    # formula interface drops them
    dates <- seq(as.Date("2023-01-01"), by = "day", length.out = 147)
    daily <- tibble::tibble(date = dates, value = as.numeric(format(dates, "%u")))
    daily$value[c(3, 9, 14, 20, 22, 31, 37, 40, 48, 55, 59, 66, 71, 78, 84, 90,
                  97, 103, 111, 118, 125, 136)] <- NA
    train <- daily[1:140, ]
    test  <- daily[141:147, ]

    expect_warning(
        model_fit <- naive_reg(seasonal_period = 7) %>%
            parsnip::set_engine("snaive") %>%
            parsnip::fit(value ~ date, data = train),
        "last season"
    )
    expect_equal(predict(model_fit, test)$.pred, test$value)

})

test_that("snaive finds the auto period on the complete calendar of its step", {

    # 10 on Mondays and 0 on other days, with one day removed in each of 20
    # weeks: those weeks hold six dates, but the season is still a week
    dates <- seq(as.Date("2023-01-01"), by = "day", length.out = 200)
    kept  <- dates[-(3 + 7 * (0:19) + (0:19) %% 7)]
    train <- tibble::tibble(date = kept, value = ifelse(format(kept, "%u") == "1", 10, 0))
    future <- tibble::tibble(date = max(dates) + 1:14)
    for (period in list("auto", "1 week")) {
        model_fit <- naive_reg(seasonal_period = period) %>%
            parsnip::set_engine("snaive") %>%
            parsnip::fit(value ~ date, data = train)
        expect_equal(model_fit$fit$extras$period, 7, info = period)
        expect_equal(
            predict(model_fit, future)$.pred,
            ifelse(format(future$date, "%u") == "1", 10, 0),
            info = period
        )
    }
    expect_identical(as.character(model_fit$fit$desc), "SNAIVE [7]")

    # Monthly data without one month in each of nine years keep 12 months
    months <- seq(as.Date("2010-01-01"), by = "month", length.out = 120)
    kept   <- months[-(5 + 12 * (0:8))]
    train  <- tibble::tibble(date = kept, value = as.numeric(format(kept, "%m")))
    model_fit <- expect_message(
        naive_reg() %>% parsnip::set_engine("snaive") %>% parsnip::fit(value ~ date, data = train),
        "frequency = 12"
    )
    expect_equal(model_fit$fit$extras$period, 12)
    future <- tibble::tibble(date = seq(as.Date("2020-01-01"), by = "month", length.out = 12))
    expect_equal(predict(model_fit, future)$.pred, 1:12)

    # Business days keep the period of their dates, and a numeric period
    # stays
    business <- dates[!format(dates, "%u") %in% c("6", "7")]
    train    <- tibble::tibble(date = business, value = as.numeric(format(business, "%u")))
    model_fit <- naive_reg() %>% parsnip::set_engine("snaive") %>% parsnip::fit(value ~ date, data = train)
    expect_equal(model_fit$fit$extras$period, 5)
    model_fit <- naive_reg(seasonal_period = 3) %>% parsnip::set_engine("snaive") %>% parsnip::fit(value ~ date, data = train)
    expect_equal(model_fit$fit$extras$period, 3)
})

test_that("snaive keeps date positions for a six-day week with rows missing at random", {

    # Monday to Saturday over 400 days, with one in ten rows removed at
    # random: the period on the complete calendar is a week, and the dates
    # keep their positions in it
    dates <- seq(as.Date("2023-01-02"), by = "day", length.out = 400)
    six   <- dates[format(dates, "%u") != "7"]
    set.seed(1)
    n     <- length(six)
    kept  <- six[sort(c(1, n, sample(2:(n - 1), n - 2 - round(0.1 * (n - 2)))))]
    train <- tibble::tibble(date = kept, value = as.numeric(format(kept, "%u")) * 10)
    model_fit <- suppressWarnings(
        naive_reg() %>% parsnip::set_engine("snaive") %>% parsnip::fit(value ~ date, data = train)
    )
    expect_equal(model_fit$fit$extras$period, 7)
    expect_identical(model_fit$fit$extras$step$unit, "secs")
    future <- max(kept) + 1:14
    future <- tibble::tibble(date = future[format(future, "%u") != "7"][1:12])
    expect_equal(predict(model_fit, future)$.pred, as.numeric(format(future$date, "%u")) * 10)
})

test_that("snaive forecasts NA where a short series has no history", {

    # January to August only
    train <- month_tbl(8)

    expect_warning(
        model_fit <- naive_reg(seasonal_period = 12) %>%
            parsnip::set_engine("snaive") %>%
            parsnip::fit(value ~ date, data = train),
        "no value in the training data"
    )

    # September to December have no history; January to August repeat
    expect_equal(
        predict(model_fit, future_tbl(train$date[8]))$.pred,
        c(rep(NA, 4), 1:8)
    )

})


test_that("snaive fitted on one row returns one forecast per new_data row", {

    train <- month_tbl(1)

    expect_warning(
        model_fit <- naive_reg(seasonal_period = 12) %>%
            parsnip::set_engine("snaive") %>%
            parsnip::fit(value ~ date, data = train),
        "no value in the training data"
    )

    # The single value sits at the last position of the season
    preds <- predict(model_fit, future_tbl(train$date[1]))$.pred
    expect_length(preds, 12)
    expect_equal(preds, c(rep(NA, 11), 1))

    new_data <- future_tbl(train$date[1], 3)
    expect_length(predict(model_fit, new_data)$.pred, 3)

    forecast_tbl <- fc_table(model_fit) %>%
        fc_forecast(new_data = new_data, actual_data = train)
    expect_equal(nrow(forecast_tbl), 4)

    # Rows without a date forecast NA, one per row
    model_fit <- naive_reg(seasonal_period = 12) %>%
        parsnip::set_engine("snaive") %>%
        parsnip::fit(value ~ date, data = month_tbl(24))
    new_data <- tibble::tibble(date = as.Date(c(NA, NA)), value = c(1, 2))
    expect_equal(predict(model_fit, new_data)$.pred, c(NA_real_, NA_real_))

})

test_that("snaive builds the season fast for many series and long seasons", {

    skip_on_cran()

    # 150 daily series with a yearly season give 54,750 series and slot
    # pairs. Slicing each pair as a group took several seconds here; sorting
    # takes a fraction of a second.
    set.seed(1)
    n_id  <- 150
    dates <- seq(as.Date("2021-01-01"), by = "day", length.out = 400)
    data  <- tibble::tibble(
        id    = rep(sprintf("S%03d", seq_len(n_id)), each = length(dates)),
        date  = rep(dates, n_id),
        value = stats::rnorm(n_id * length(dates))
    )
    # The last value of the first series falls back to the season before
    data$value[400] <- NA
    step <- baseline_time_step(data$date, group = data$id, period = 365)

    elapsed <- system.time(
        expect_warning(
            season <- snaive_season(data, id = "id", idx_col = "date", period = 365, step = step),
            "1 value in the last season is missing"
        )
    )[["elapsed"]]
    expect_lt(elapsed, 2)

    # Slot s holds the value at s - 365 days from the last date: rows 36 to
    # 400 of each series
    expected <- data$value[rep((seq_len(n_id) - 1) * 400, each = 365) + rep(36:400, n_id)]
    expected[365] <- data$value[35]
    expect_equal(season$model$id, rep(sprintf("S%03d", seq_len(n_id)), each = 365))
    expect_equal(season$model$value, expected)

})


# P1-46: SEASONAL_REG CHECKS THE PARSED PERIOD ----

test_that("seasonal_reg checks the first period after parsing it", {

    # 30 weekly observations: "auto" resolves to a period of 1
    weekly <- tibble::tibble(
        date  = seq(as.Date("2020-01-06"), by = "week", length.out = 30),
        value = 100 + 5 * sin(2 * pi * (1:30) / 4) + (1:30) / 10
    )

    fit_seasonal <- function(engine, ...) {
        suppressMessages(
            seasonal_reg(...) %>%
                parsnip::set_engine(engine) %>%
                parsnip::fit(value ~ date, data = weekly)
        )
    }

    for (engine in c("tbats", "stlm_ets", "stlm_arima")) {
        expect_error(fit_seasonal(engine), "resolves to a period of 1")
        expect_error(fit_seasonal(engine, seasonal_period_1 = "1 week"), "resolves to a period of 1")
        expect_error(fit_seasonal(engine, seasonal_period_1 = NA), "must be a single number")
    }

    # A period greater than 1 still fits
    model_fit <- fit_seasonal("stlm_ets", seasonal_period_1 = 4)
    expect_equal(stats::frequency(model_fit$fit$models$model_1$x), 4)

})


# P1-46: WINDOW_REG CHECKS WINDOW_SIZE ----

test_that("window_reg rejects a missing or invalid window_size", {

    train <- m750[1:120, ]

    fit_window <- function(size) {
        suppressMessages(
            window_reg(window_size = !!size) %>%
                parsnip::set_engine("window_function") %>%
                parsnip::fit(value ~ date, data = train)
        )
    }

    # NA failed inside if(); 0 and -3 fitted on the wrong rows
    for (size in list(NA, 0, -3, 2.5, c(3, 6))) {
        expect_error(fit_window(size), "must be a single whole number")
    }

    # Valid sizes still fit
    expect_equal(fit_window(12)$fit$models$model_1$value, mean(utils::tail(train$value, 12)))
    expect_equal(fit_window("all")$fit$models$model_1$value, mean(train$value))

})
