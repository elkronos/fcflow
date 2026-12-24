# fc_calibrate() on resamples, and intervals by horizon

quiet <- function(expr) suppressMessages(suppressWarnings(expr))

d_cv <- timetk::m4_monthly %>% dplyr::filter(id == "M750") %>% dplyr::select(date, value)

rs_cv <- quiet(timetk::time_series_cv(
    d_cv, date_var = date, assess = 12, skip = 6, cumulative = TRUE, slice_limit = 4, initial = 120
))

snaive_cv <- quiet(naive_reg(seasonal_period = 12) %>% parsnip::set_engine("snaive") %>% parsnip::fit(value ~ date, d_cv))
lm_cv     <- parsnip::linear_reg() %>% parsnip::set_engine("lm") %>%
    parsnip::fit(value ~ as.numeric(date), d_cv)

tbl_cv <- fc_table(snaive_cv, lm_cv)
cal_cv <- quiet(fc_calibrate(tbl_cv, rs_cv))

mae_set <- yardstick::metric_set(yardstick::mae, yardstick::mase, yardstick::rmse)

test_that("each model is refitted on every resample and predicts its assessment rows", {

    cal <- cal_cv$.calibration_data[[2]]
    expect_equal(cal_cv$.type, c("Test", "Test"))
    expect_named(cal, c("date", ".actual", ".prediction", ".residuals", ".resample", ".horizon"))
    expect_equal(cal$.horizon, rep(1:12, 4))
    expect_equal(unique(cal$.resample), rs_cv$id)

    for (i in 1:4) {
        train <- rsample::analysis(rs_cv$splits[[i]])
        test  <- rsample::assessment(rs_cv$splits[[i]])
        rows  <- cal[cal$.resample == rs_cv$id[i], ]
        by_hand <- stats::predict(stats::lm(value ~ as.numeric(date), train), test)
        expect_equal(rows$date, test$date)
        expect_equal(rows$.actual, test$value)
        expect_equal(rows$.prediction, unname(by_hand))
    }

    # The models in the table are not replaced
    expect_equal(cal_cv$.model, tbl_cv$.model)
    expect_equal(cal_cv$.model_desc, tbl_cv$.model_desc)
})

test_that("fc_accuracy() is the mean over the resamples", {

    acc <- fc_accuracy(cal_cv, metric_set = mae_set)
    by_resample <- cal_cv %>%
        fc_residuals() %>%
        dplyr::group_by(.model_id, .resample) %>%
        summarize_accuracy_metrics(.actual, .prediction, mae_set) %>%
        dplyr::group_by(.model_id) %>%
        dplyr::summarise(dplyr::across(c(mae, mase, rmse), mean))

    expect_equal(nrow(acc), 2)
    expect_equal(as.data.frame(acc[c("mae", "mase", "rmse")]), as.data.frame(by_resample[c("mae", "mase", "rmse")]))

    # The resamples can also go straight into the functions that calibrate
    expect_equal(quiet(fc_accuracy(tbl_cv, new_data = rs_cv, metric_set = mae_set)), acc)
})

test_that("resamples that lost their class after a dplyr verb still work", {
    some <- tibble::as_tibble(rs_cv)[2:3, ]
    cal  <- quiet(fc_calibrate(lm_cv, some))$.calibration_data[[1]]
    expect_equal(unique(cal$.resample), rs_cv$id[2:3])
})

test_that("`h` forecasts after the latest resample", {
    fc <- quiet(fc_forecast(cal_cv, h = 3))
    expect_equal(unique(fc$.index), max(d_cv$date) + months(1:3))

    # A second call form: after a refit, with dates as new_data
    refit <- quiet(fc_refit(cal_cv, d_cv))
    expect_equal(quiet(fc_forecast(refit, h = 3))$.value, fc$.value)
})

test_that("the refit note is not shown for a calibration on resamples", {
    withr::local_options(rlib_message_verbosity = "verbose")
    refit <- quiet(fc_refit(cal_cv, d_cv))
    expect_no_message(fc_accuracy(refit, metric_set = mae_set))
})

test_that("a forecast of the resampled rows is refused", {
    expect_error(fc_forecast(cal_cv), "new_data")
})

test_that("normal_by_horizon has one width per step, and it never shrinks", {

    fc  <- quiet(fc_forecast(cal_cv, h = 14, conf_method = "normal_by_horizon", conf_interval = 0.9))
    one <- fc[fc$.model_id %in% 1, ]
    width <- one$.conf_hi - one$.conf_lo

    cal   <- cal_cv$.calibration_data[[1]]
    mse   <- tapply(cal$.residuals^2, cal$.horizon, mean)
    sigma <- sqrt(stats::isoreg(1:12, mse)$yf)

    expect_equal(width[1:12], 2 * stats::qnorm(0.95) * sigma)
    expect_equal(width[13:14], rep(width[12], 2))
    expect_equal((one$.conf_hi + one$.conf_lo) / 2, one$.value)
    expect_false(is.unsorted(width))

    expect_message(
        fc_forecast(cal_cv, h = 14, conf_method = "normal_by_horizon"),
        "forecast for 14 dates and was calibrated on 12"
    )
    # Overlapping resamples do not count as a longer window
    expect_message(fc_forecast(cal_cv, h = 14), "forecast for 14 dates and was calibrated on 12")

    # Actual rows have no interval, and the order of new_data does not matter
    future <- timetk::future_frame(d_cv, date, .length_out = 5)
    fwd <- quiet(fc_forecast(cal_cv[2, ], new_data = future, actual_data = d_cv, conf_method = "normal_by_horizon"))
    bwd <- quiet(fc_forecast(cal_cv[2, ], new_data = future[5:1, ], conf_method = "normal_by_horizon"))
    expect_true(all(is.na(fwd$.conf_lo[fwd$.key == "actual"])))
    expect_equal(bwd$.conf_lo[5:1], fwd$.conf_lo[fwd$.key == "prediction"])
})

test_that("horizon_scale() weighs horizons by their residuals and fills gaps", {
    # Horizon 1: mean square 9 (1 value), horizon 2: mean square 1 (3 values)
    expect_equal(horizon_scale(c(3, 1, 1, 1), c(1, 2, 2, 2)), rep(sqrt(3), 2))
    expect_equal(horizon_scale(c(1, 2, 3), c(1, 3, 4)), c(1, 2, 2, 3))
    expect_equal(horizon_scale(c(1, NA, Inf, 2), c(1, 1, 2, 2)), c(1, 2))
    expect_null(horizon_scale(numeric(), integer()))
})

test_that("normal_by_horizon needs resamples, and more than a few", {

    one_set <- quiet(fc_calibrate(lm_cv, utils::tail(d_cv, 12)))
    expect_error(fc_forecast(one_set, h = 3, conf_method = "normal_by_horizon"), "resamples")

    # Without calibration there are no intervals to compute, as with the other methods
    expect_no_error(quiet(fc_forecast(tbl_cv, h = 3, actual_data = d_cv, conf_method = "normal_by_horizon")))

    two <- quiet(fc_calibrate(lm_cv, rs_cv[1:2, ]))
    expect_warning(
        suppressMessages(fc_forecast(two, h = 3, conf_method = "normal_by_horizon")),
        class = "fc_few_resamples"
    )
    expect_error(
        fc_nested_fit(tibble::tibble(), model_list = list(lm_cv), conf_method = "normal_by_horizon"),
        "nested forecasting"
    )
})

test_that("panel data: accuracy and intervals by id", {

    panel <- timetk::m4_monthly %>%
        dplyr::filter(date >= as.Date("2008-01-01"), id %in% c("M750", "M1")) %>%
        dplyr::mutate(id = as.character(id))
    rs <- quiet(timetk::time_series_cv(
        panel, date_var = date, assess = 6, skip = 6, cumulative = TRUE, slice_limit = 3, initial = 36
    ))
    fit_lm <- workflows::workflow() %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        workflows::add_recipe(recipes::recipe(value ~ id + date, panel)) %>%
        parsnip::fit(panel)

    cal  <- quiet(fc_calibrate(fc_table(fit_lm), rs, id = "id"))
    rows <- cal$.calibration_data[[1]]
    expect_equal(dplyr::count(rows, id, .resample)$n, rep(6, 6))
    expect_equal(range(rows$.horizon), c(1, 6))

    acc <- fc_accuracy(cal, metric_set = mae_set, acc_by_id = TRUE)
    expect_setequal(acc$id, c("M1", "M750"))
    expect_equal(acc$mae[acc$id == "M1"], mean(abs(rows$.residuals[rows$id == "M1"])))

    # Series can end on different dates, so steps are counted per series
    future <- dplyr::bind_rows(
        tibble::tibble(id = "M1",   date = as.Date("2015-07-01") + months(0:5)),
        tibble::tibble(id = "M750", date = as.Date("2015-10-01") + months(0:5))
    )
    fc <- quiet(fc_forecast(cal, new_data = future, conf_by_id = TRUE, conf_method = "normal_by_horizon"))
    for (i in c("M1", "M750")) {
        r <- rows[rows$id == i, ]
        expect_equal(
            fc$.conf_hi[fc$id == i] - fc$.value[fc$id == i],
            stats::qnorm(0.975) * horizon_scale(r$.residuals, r$.horizon)
        )
    }
})

test_that("a model that fails for some resamples is named, and keeps the others", {

    # Refits stop on the shortest training set
    failing <- lm_cv
    class(failing) <- c("fails_when_short", class(failing))
    n_short <- min(purrr::map_int(rs_cv$splits, ~ nrow(rsample::analysis(.x))))
    registerS3method("fc_model_refit", "fails_when_short", function(object, data, ...) {
        if (nrow(data) <= n_short) stop("too short")
        NextMethod()
    }, envir = asNamespace("fcflow"))

    tbl <- fc_table(lm_cv, failing)
    expect_warning(
        cal <- suppressMessages(fc_calibrate(tbl, rs_cv)),
        "Model 2 .*Slice4", class = "fc_models_failed"
    )
    expect_equal(purrr::map_int(cal$.calibration_data, nrow), c(48, 36))
    expect_equal(cal$.model_desc, tbl$.model_desc)

    # `h` starts at the same date for both models when the latest one failed
    cal$.calibration_data[[2]] <- dplyr::filter(cal$.calibration_data[[2]], .resample != "Slice1")
    fc <- quiet(fc_forecast(cal, h = 2))
    expect_equal(fc$.index[fc$.model_id == 1], fc$.index[fc$.model_id == 2])
})

test_that("unusable resamples and ids stop with a reason", {
    expect_error(fc_calibrate(lm_cv, rsample::vfold_cv(d_cv, v = 3)), "come after")
    expect_error(fc_calibrate(lm_cv, rs_cv, id = "nope"), "not a valid column name")
    expect_error(quiet(fc_calibrate(lm_cv, rs_cv[1, ], id = c("a", "b"))), "quoted")
})

test_that("each resample is a series in the residual tests and plots", {
    res   <- fc_residuals(cal_cv)
    tests <- fc_residuals_test(res)
    expect_equal(nrow(tests), 2 * 4)
    expect_true(".resample" %in% names(tests))
    expect_s3_class(plot_fc_residuals(res, .type = "acf", .interactive = FALSE), "ggplot")
})

test_that("parallel refits give the same calibration", {
    skip_on_cran()
    parallel_start(2)
    on.exit(parallel_stop(), add = TRUE)
    par <- quiet(fc_calibrate(tbl_cv, rs_cv[1:2, ], control = control_refit(allow_par = TRUE, cores = 2)))
    seq <- quiet(fc_calibrate(tbl_cv, rs_cv[1:2, ]))
    expect_equal(par$.calibration_data, seq$.calibration_data)
})
