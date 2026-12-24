# Regression tests for the engines. Expected values come from direct calls of
# the engine packages or from counting by hand.

air    <- tibble::tibble(date = seq(as.Date("1949-01-01"), by = "month", length.out = 144), value = as.numeric(AirPassengers))
air_nd <- function(h) tibble::tibble(date = seq(as.Date("1961-01-01"), by = "month", length.out = h))
quiet  <- function(expr) suppressWarnings(suppressMessages(expr))

test_that("the row order of the training data does not change a fit", {
    skip_if_quick()
    specs <- list(
        ets        = parsnip::set_engine(exp_smoothing(), "ets"),
        croston    = parsnip::set_engine(exp_smoothing(), "croston"),
        theta      = parsnip::set_engine(exp_smoothing(), "theta"),
        auto_arima = parsnip::set_engine(arima_reg(), "auto_arima"),
        arima      = parsnip::set_engine(arima_reg(seasonal_period = 12, non_seasonal_differences = 1, seasonal_ma = 1), "arima"),
        stlm_ets   = parsnip::set_engine(seasonal_reg(), "stlm_ets"),
        stlm_arima = parsnip::set_engine(seasonal_reg(), "stlm_arima")
    )
    if (rlang::is_installed("smooth")) {
        specs$smooth <- parsnip::set_engine(exp_smoothing(error = "additive", trend = "additive", season = "additive"), "smooth_es")
        specs$adam   <- parsnip::set_engine(adam_reg(ets_model = "AAA"), "adam")
    }
    if (rlang::is_installed("thief"))   specs$thief <- parsnip::set_engine(temporal_hierarchy(), "thief")
    if (rlang::is_installed("xgboost")) specs$boost <- parsnip::set_engine(arima_boost(seasonal_period = 12, non_seasonal_differences = 1), "arima_xgboost")

    set.seed(1)
    shuffled <- air[sample(nrow(air)), ]
    for (nm in names(specs)) {
        fit_sorted   <- quiet(parsnip::fit(specs[[nm]], value ~ date, air))
        fit_shuffled <- quiet(parsnip::fit(specs[[nm]], value ~ date, shuffled))
        expect_equal(
            quiet(predict(fit_shuffled, air_nd(14))), quiet(predict(fit_sorted, air_nd(14))), info = nm
        )
        # The stored rows keep the order of the training data
        stored <- fit_shuffled$fit$data
        expect_equal(stored$date, shuffled$date, info = nm)
        expect_equal(stored$.actual, shuffled$value, info = nm)
        expect_equal(stored$.fitted[order(stored$date)], fit_sorted$fit$data$.fitted, info = nm)
    }
    # Oracle outside of the package
    direct <- forecast::forecast(forecast::ets(AirPassengers), h = 14)$mean
    expect_equal(
        quiet(predict(parsnip::fit(specs$ets, value ~ date, shuffled), air_nd(14)))$.pred, as.numeric(direct)
    )
})

test_that("repeated training dates give a warning", {
    panel <- dplyr::bind_rows(air, dplyr::mutate(air, value = value * 10))
    spec  <- parsnip::set_engine(arima_reg(non_seasonal_differences = 1), "arima")
    expect_warning(suppressMessages(parsnip::fit(spec, value ~ date, panel)), class = "fc_repeated_dates")
})

test_that("a regressor with one level does not remove the others", {
    set.seed(1)
    d <- dplyr::mutate(air, x = rnorm(144), promo = "none", size = factor("a"), rank = factor("a", ordered = TRUE))
    d$value <- 100 + 20 * d$x + rnorm(144)
    nd   <- dplyr::mutate(air_nd(3), x = c(1, 0, -1), promo = "none", size = factor("a"), rank = factor("a", ordered = TRUE))
    spec <- parsnip::set_engine(arima_reg(seasonal_period = 1, non_seasonal_ar = 1), "arima")
    fitted <- expect_no_warning(suppressMessages(parsnip::fit(spec, value ~ ., d)))
    direct <- forecast::Arima(d$value, order = c(1, 0, 0), xreg = cbind(x = d$x))
    expect_equal(
        predict(fitted, nd)$.pred,
        as.numeric(forecast::forecast(direct, xreg = cbind(x = nd$x))$mean),
        tolerance = 1e-5
    )
})

test_that("regressors can have names that the engines use", {
    d  <- dplyr::mutate(air, z = rep(c(1, 2, 5, 3), 36))
    nd <- dplyr::mutate(air_nd(4), z = c(1, 2, 5, 3))
    for (engine in c("arima", "auto_arima")) {
        spec <- parsnip::set_engine(arima_reg(seasonal_period = 1), engine)
        expect_equal(
            predict(quiet(parsnip::fit(spec, value ~ date + drift, dplyr::rename(d, drift = z))), dplyr::rename(nd, drift = z)),
            predict(quiet(parsnip::fit(spec, value ~ date + z, d)), nd)
        )
    }

    skip_if_not_installed("prophet")
    spec <- parsnip::set_engine(prophet_reg(), "prophet")
    by_z <- predict(quiet(parsnip::fit(spec, value ~ date + z, d)), nd)
    for (nm in c("t", "trend")) {
        d2  <- stats::setNames(d, c("date", "value", nm))
        nd2 <- stats::setNames(nd, c("date", nm))
        expect_equal(predict(quiet(parsnip::fit(spec, value ~ ., d2)), nd2), by_z, tolerance = 1e-4)
    }
})

test_that("two equal seasonal periods count once", {
    spec <- function(p2) parsnip::set_engine(seasonal_reg(seasonal_period_1 = 12, seasonal_period_2 = p2), "stlm_ets")
    direct <- forecast::forecast(forecast::stlm(AirPassengers, method = "ets"), h = 6)$mean
    expect_equal(
        predict(quiet(parsnip::fit(spec("yearly"), value ~ date, air)), air_nd(6))$.pred, as.numeric(direct)
    )
})

test_that("phrases of several units count that many units", {
    rows <- function(idx, phrase) suppressMessages(parse_period_from_index(tibble::tibble(date = idx), phrase))
    monthly   <- air$date
    month_end <- as.Date("2015-02-01") + cumsum(c(0, lubridate::days_in_month(seq(as.Date("2015-02-01"), by = "month", length.out = 99)))) - 1
    quarterly <- seq(as.Date("2001-04-01"), by = "quarter", length.out = 60)
    hourly    <- seq(as.POSIXct("2024-01-03 05:00", tz = "UTC"), by = "hour", length.out = 2000)
    minutes   <- seq(as.POSIXct("2024-01-03 05:10", tz = "UTC"), by = "5 min", length.out = 2000)
    for (n in c(2:12, 18, 24)) {
        expect_equal(rows(monthly, paste(n, "months")), n)
        expect_equal(rows(month_end, paste(n, "months")), n)
        expect_equal(rows(hourly, paste(n, "hours")), n)
    }
    for (n in 2:6)            expect_equal(rows(quarterly, paste(n, "quarters")), n)
    for (n in c(16, 48, 168)) expect_equal(rows(hourly, paste(n, "hours")), n)
    for (n in c(35, 40, 90))  expect_equal(rows(minutes, paste(n, "minutes")), n / 5)
    expect_equal(rows(quarterly, "2 years"), 8)
    expect_equal(rows(quarterly, "6 months"), 2)
})

test_that("business month ends and weeks have whole counts per year", {
    rows <- function(idx, phrase) suppressMessages(parse_period_from_index(tibble::tibble(date = idx), phrase))
    starts <- seq(as.Date("2008-02-01"), by = "month", length.out = 24)
    for (start in as.list(starts)) {
        last    <- seq(start, by = "month", length.out = 60) - 1
        weekday <- (as.integer(last) + 3) %% 7  # 0 is Monday
        last    <- last - pmax(weekday - 4, 0)
        expect_equal(rows(last, "12 months"), 12)
        expect_equal(rows(last[1:18], "1 year"), 12)
        expect_equal(rows(last[1:18], "6 months"), 6)
        expect_equal(rows(last, "2 years"), 24)

        weekly <- seq(start, by = "week", length.out = 104)
        expect_equal(rows(weekly[1:80], "1 year"), 52)
        expect_equal(rows(weekly, "12 months"), 52)
        expect_equal(rows(weekly, "4 weeks"), 4)
    }
})

test_that("rows in order of one date column are not sorted by another", {
    d <- tibble::tibble(updated = rev(air$date), date = air$date, value = 1:144)
    spec   <- parsnip::set_engine(arima_reg(seasonal_period = 1, non_seasonal_differences = 1), "arima")
    fitted <- quiet(parsnip::fit(spec, value ~ updated + date, d))
    expect_equal(predict(fitted, dplyr::mutate(air_nd(1), updated = date))$.pred, 144)
    same <- dplyr::mutate(d, updated = as.Date("2000-01-01"))
    expect_no_warning(suppressMessages(parsnip::fit(spec, value ~ updated + date, same)))
})

test_that("one year is counted in a series that touches two calendar years", {
    rows <- function(idx, phrase) suppressMessages(parse_period_from_index(tibble::tibble(date = idx), phrase))
    expect_equal(rows(seq(as.Date("2020-02-01"), by = "month", length.out = 22), "1 year"), 12)
    expect_equal(rows(seq(as.Date("2020-02-01"), by = "month", length.out = 11), "1 year"), 11)
    expect_equal(rows(seq(as.Date("2021-03-10"), by = "day", length.out = 500), "1 year"), 365)
    expect_equal(rows(seq(as.POSIXct("2024-01-03 12:00", tz = "UTC"), by = "hour", length.out = 31), "1 day"), 24)
})

test_that("yearmon dates work with period phrases", {
    d    <- dplyr::mutate(air, date = structure(1949 + 0:143 / 12, class = "yearmon"))
    spec <- parsnip::set_engine(exp_smoothing(), "ets")
    fitted <- quiet(parsnip::fit(spec, value ~ date, d))
    expect_equal(as.numeric(fitted$fit$models$model_1$fitted), as.numeric(forecast::ets(AirPassengers)$fitted))
})

test_that("saved adam fits forecast when parts of the model hold a C++ object", {
    skip_if_quick()
    skip_if_not_installed("smooth")
    set.seed(1)
    counts <- dplyr::mutate(air, value = rpois(144, 0.8))
    cases <- list(
        list(spec = parsnip::set_engine(adam_reg(ets_model = "CCC"), "adam"), data = air),
        list(spec = parsnip::set_engine(adam_reg(ets_model = "MNN", probability_model = "fixed"), "adam"), data = counts),
        list(spec = parsnip::set_engine(adam_reg(ets_model = "MNN", probability_model = "general"), "adam"), data = counts),
        list(spec = parsnip::set_engine(adam_reg(ets_model = "AAA", loss = "MSEh"), "adam", h = 6), data = air),
        list(spec = parsnip::set_engine(adam_reg(ets_model = "AAA"), "adam", loss = "MAEh", h = 6), data = air)
    )
    # The occurrence part of a model with regressors uses them too
    z <- rnorm(144)
    for (type in c("fixed", "odds-ratio", "inverse-odds-ratio", "direct", "general")) {
        cases[[length(cases) + 1]] <- list(
            spec = parsnip::set_engine(adam_reg(ets_model = "MNN", probability_model = type), "adam"),
            data = dplyr::mutate(counts, z = z), formula = value ~ date + z
        )
    }
    nd <- dplyr::mutate(air_nd(6), z = z[1:6])
    file <- withr::local_tempfile(fileext = ".rds")
    for (case in cases) {
        fitted <- quiet(parsnip::fit(case$spec, if (is.null(case$formula)) value ~ date else case$formula, case$data))
        before <- quiet(predict(fitted, nd))
        saveRDS(fitted, file)
        expect_equal(quiet(predict(readRDS(file), nd)), before)
    }
})

test_that("id and date columns with a name of the stored model are refused", {
    d <- dplyr::mutate(air, sales = value, value = "a")
    for (spec in list(
        parsnip::set_engine(naive_reg(id = "value"), "naive"),
        parsnip::set_engine(naive_reg(id = "value"), "snaive"),
        parsnip::set_engine(window_reg(id = "value", window_size = 3), "window_function", window_function = mean)
    )) {
        expect_error(quiet(parsnip::fit(spec, sales ~ date + value, d)), "cannot be named")
    }
})

test_that("tuning ranges hold valid and distinct values", {
    expect_equal(damping_smooth()$range, list(lower = 0.8, upper = 1))
    for (spec in list(
        parsnip::set_engine(prophet_reg(season = tune::tune()), "prophet"),
        parsnip::set_engine(prophet_boost(season = tune::tune()), "prophet_xgboost")
    )) {
        param <- hardhat::extract_parameter_set_dials(spec)$object[[1]]
        expect_setequal(param$values, c("additive", "multiplicative"))
    }
})

test_that("predict() with no rows returns no rows", {
    spec <- parsnip::set_engine(arima_reg(non_seasonal_differences = 1), "arima")
    expect_equal(nrow(predict(quiet(parsnip::fit(spec, value ~ date, air)), air[0, ])), 0)
})
