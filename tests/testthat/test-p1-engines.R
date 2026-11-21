context("TEST P1 engine fixes")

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
