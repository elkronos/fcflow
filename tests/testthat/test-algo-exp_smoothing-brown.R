# ---- BROWN DOUBLE EXPONENTIAL SMOOTHING: NUMERICAL REFERENCES ----
#
# Brown's method with weight a is Holt's linear method with level weight
# a * (2 - a) and trend weight a / (2 - a). stats::HoltWinters() starts at the
# second observation from the level y[2] and the slope y[2] - y[1], which is
# the state that init = "first" reaches there, so it is an exact reference.
# forecast::ets() estimates its own initial states, so it only agrees once
# their effect has died out (a loose check).
#
# The helpers below recompute the method in Holt's error-correction form, not
# with the engine's two smoothed series.

brown_m750 <- timetk::m4_monthly %>%
    dplyr::filter(id == "M750") %>%
    dplyr::select(date, value)

brown_grid_ref <- seq_len(999) / 1000

brown_monthly <- function(value, start = "2010-01-01") {
    tibble::tibble(
        date  = seq(as.Date(start), by = "month", length.out = length(value)),
        value = value
    )
}

brown_future <- function(data, h) {
    tibble::tibble(date = seq(max(data$date), by = "month", length.out = h + 1)[-1])
}

brown_spec <- function(alpha = NULL, ...) {
    exp_smoothing(smooth_level = !!alpha) %>%
        parsnip::set_engine("brown", ...)
}

brown_fit_data <- function(data, alpha = NULL, ...) {
    brown_spec(alpha, ...) %>%
        fit(value ~ date, data = data)
}

brown_hw <- function(y, a, l.start = NULL, b.start = NULL) {
    stats::HoltWinters(
        stats::ts(y), alpha = a * (2 - a), beta = a / (2 - a), gamma = FALSE,
        l.start = l.start, b.start = b.start
    )
}

# Level and slope at the first observation from the least-squares line
# through the first k observations (its value at time 1)
brown_line_start <- function(y, k) {
    k   <- min(k, length(y))
    fit <- stats::lm(v ~ t, data = data.frame(t = seq_len(k), v = y[seq_len(k)]))
    c(level = unname(stats::predict(fit, data.frame(t = 1))), slope = unname(stats::coef(fit)[2]))
}

# Holt-form states after each observation, starting from `start` at time 1.
# Adding a constant to y adds it to the level and changes no error, so the
# recursion runs on y - y[1]: a large level then costs no precision.
brown_holt_states <- function(y, a, start) {
    shift <- y[1]
    y <- y - shift
    n <- length(y)
    level <- slope <- numeric(n)
    level[1] <- start[["level"]] - shift
    slope[1] <- start[["slope"]]
    for (t in seq_len(n)[-1]) {
        e <- y[t] - (level[t - 1] + slope[t - 1])
        level[t] <- level[t - 1] + slope[t - 1] + a * (2 - a) * e
        slope[t] <- slope[t - 1] + a^2 * e
    }
    list(level = level + shift, slope = slope)
}

# Sum of squared `lead`-step in-sample errors
brown_sse_ref <- function(y, a, start, lead = 1) {
    st <- brown_holt_states(y, a, start)
    t  <- seq_len(length(y) - lead)
    sum((y[t + lead] - (st$level[t] + lead * st$slope[t]))^2)
}


# HOLTWINTERS: EXACT REFERENCE ----

test_that("brown with init = 'first' equals stats::HoltWinters() for fixed weights", {

    y <- brown_m750$value
    n <- length(y)
    future <- brown_future(brown_m750, 24)

    for (a in c(0.05, 0.2, 0.5, 0.8, 0.95)) {
        model_fit <- brown_fit_data(brown_m750, alpha = a, init = "first")
        hw        <- brown_hw(y, a)
        info      <- paste("alpha", a)

        bridge <- model_fit$fit
        expect_s3_class(bridge, "brown_fit_impl")
        expect_identical(bridge$models$model_1$alpha, a, info = info)

        # One-step fitted values: none for the first observation, the second
        # is the line through the first two
        expect_true(is.na(bridge$data$.fitted[1]), info = info)
        expect_equal(bridge$data$.fitted[2], y[2], tolerance = 1e-12, info = info)
        expect_equal(bridge$data$.fitted[3:n], as.numeric(hw$fitted[, "xhat"]), tolerance = 1e-12, info = info)
        expect_equal(bridge$data$.residuals, y - bridge$data$.fitted, info = info)
        expect_equal(bridge$models$model_1$sse, hw$SSE, tolerance = 1e-10, info = info)

        # Forecasts
        preds <- predict(model_fit, new_data = future)$.pred
        expect_equal(preds, as.numeric(stats::predict(hw, n.ahead = 24)), tolerance = 1e-12, info = info)
    }
})

test_that("brown with init = 'regression' starts from the fitted line's value at the first time point", {

    y <- brown_m750$value[1:120]
    n <- length(y)
    future <- brown_future(brown_m750[1:120, ], 12)

    for (k in c(10, 4)) {
        start <- brown_line_start(y, k)
        for (a in c(0.1, 0.3, 0.7)) {
            model_fit <- brown_fit_data(brown_m750[1:120, ], alpha = a, init = "regression", init_k = k)
            bridge    <- model_fit$fit
            info      <- paste("k", k, "alpha", a)

            expect_equal(bridge$models$model_1$init_level, start[["level"]], tolerance = 1e-12, info = info)
            expect_equal(bridge$models$model_1$init_slope, start[["slope"]], tolerance = 1e-12, info = info)

            # The first fitted value is the forecast from the start state
            expect_equal(bridge$data$.fitted[2], start[["level"]] + start[["slope"]], tolerance = 1e-12, info = info)

            # From the state after the second observation on, HoltWinters
            # reproduces the fit
            st <- brown_holt_states(y, a, start)
            hw <- brown_hw(y, a, l.start = st$level[2], b.start = st$slope[2])
            expect_equal(bridge$data$.fitted[3:n], as.numeric(hw$fitted[, "xhat"]), tolerance = 1e-12, info = info)

            preds <- predict(model_fit, new_data = future)$.pred
            expect_equal(preds, as.numeric(stats::predict(hw, n.ahead = 12)), tolerance = 1e-12, info = info)
            expect_equal(bridge$models$model_1$level, st$level[n], tolerance = 1e-12, info = info)
            expect_equal(bridge$models$model_1$slope, st$slope[n], tolerance = 1e-12, info = info)
        }
    }
})

test_that("brown continues a perfect line exactly, whatever alpha", {

    data   <- brown_monthly(5 + 3 * (0:49))
    future <- brown_future(data, 5)
    expected <- data$value[50] + 3 * (1:5)

    for (init in c("regression", "first")) {
        for (a in list(NULL, 0.02, 0.5, 0.98)) {
            info  <- paste(init, if (is.null(a)) "searched" else a)
            fit   <- brown_fit_data(data, alpha = a, init = init)
            preds <- predict(fit, new_data = future)$.pred
            expect_equal(preds, expected, tolerance = 1e-10, info = info)
            expect_equal(fit$fit$data$.residuals[-1], rep(0, 49), tolerance = 1e-8, info = info)
        }
    }
})

test_that("brown fits two observations with their line", {

    data   <- brown_monthly(c(10, 12))
    future <- brown_future(data, 2)

    for (init in c("regression", "first")) {
        fit <- brown_fit_data(data, init = init)
        expect_equal(predict(fit, new_data = future)$.pred, c(14, 16), tolerance = 1e-12, info = init)
        # Every alpha fits two observations exactly, so none is searched
        expect_identical(fit$fit$models$model_1$alpha, 0.5, info = init)
        expect_false(fit$fit$models$model_1$alpha_fixed, info = init)
    }

    fit <- brown_fit_data(data, alpha = 0.3)
    expect_identical(fit$fit$models$model_1$alpha, 0.3)
    expect_true(fit$fit$models$model_1$alpha_fixed)
    expect_equal(predict(fit, new_data = future)$.pred, c(14, 16), tolerance = 1e-12)
})

test_that("brown fits a single observation with a flat forecast", {

    data   <- brown_monthly(42)
    future <- brown_future(data, 3)

    fit <- brown_fit_data(data)
    expect_identical(fit$fit$models$model_1$alpha, 0.5)
    expect_equal(predict(fit, new_data = future)$.pred, rep(42, 3))
    expect_true(is.na(fit$fit$data$.fitted))
    expect_true(is.na(fit$fit$data$.residuals))
    expect_true(is.na(fit$fit$models$model_1$sse))

    fit <- brown_fit_data(data, alpha = 0.3, init = "first")
    expect_identical(fit$fit$models$model_1$alpha, 0.3)
    expect_equal(predict(fit, new_data = future)$.pred, rep(42, 3))
})

test_that("brown searches alpha on three observations only when alpha changes an error", {

    data   <- brown_monthly(c(10, 13, 15))
    future <- brown_future(data, 2)
    y      <- data$value

    # init = "regression": the line through the 3 points misses the second,
    # so the error of the third depends on alpha
    fit   <- brown_fit_data(data, init = "regression")
    start <- brown_line_start(y, 3)
    sse   <- vapply(brown_grid_ref, brown_sse_ref, numeric(1), y = y, start = start)
    alpha <- fit$fit$models$model_1$alpha
    expect_false(fit$fit$models$model_1$alpha_fixed)
    expect_lte(brown_sse_ref(y, alpha, start), min(sse) * (1 + 1e-9) + 1e-12)
    st <- brown_holt_states(y, alpha, start)
    expect_equal(predict(fit, new_data = future)$.pred, st$level[3] + st$slope[3] * 1:2, tolerance = 1e-12)

    # init = "first": the first two observations fix the state at the second,
    # so no error depends on alpha and the default 0.5 is used
    fit <- brown_fit_data(data, init = "first")
    expect_identical(fit$fit$models$model_1$alpha, 0.5)
    st <- brown_holt_states(y, 0.5, c(level = 10, slope = 3))
    expect_equal(predict(fit, new_data = future)$.pred, st$level[3] + st$slope[3] * 1:2, tolerance = 1e-12)

    # The same holds for a regression through only two points
    fit <- brown_fit_data(data, init = "regression", init_k = 2)
    expect_identical(fit$fit$models$model_1$alpha, 0.5)
})


# ALPHA SEARCH ----

test_that("brown picks the grid alpha with the smallest lead-step in-sample error", {

    data <- brown_m750[1:60, ]
    y    <- data$value

    cases <- list(
        list(init = "first", lead = 1L),
        list(init = "regression", lead = 1L),
        list(init = "regression", lead = 3L),
        list(init = "first", lead = 6L)
    )
    for (case in cases) {
        info  <- paste(case$init, "lead", case$lead)
        fit   <- brown_fit_data(data, init = case$init, lead = case$lead)
        model <- fit$fit$models$model_1
        start <- if (case$init == "first") c(level = y[1], slope = y[2] - y[1]) else brown_line_start(y, 10)

        sse <- vapply(brown_grid_ref, brown_sse_ref, numeric(1), y = y, start = start, lead = case$lead)
        expect_true(model$alpha %in% brown_grid_ref, info = info)
        expect_true(brown_sse_ref(y, model$alpha, start, case$lead) <= min(sse) * (1 + 1e-9), info = info)
        expect_equal(model$sse, brown_sse_ref(y, model$alpha, start, case$lead), tolerance = 1e-10, info = info)
        expect_identical(model$lead, case$lead, info = info)
        expect_false(model$alpha_fixed, info = info)

        # The stored fitted values stay one step ahead whatever the lead
        st <- brown_holt_states(y, model$alpha, start)
        expect_equal(fit$fit$data$.fitted[-1], st$level[-60] + st$slope[-60], tolerance = 1e-12, info = info)
    }

    # With init = "first" and lead = 1 the search criterion is HoltWinters' SSE
    fit <- brown_fit_data(data, init = "first")
    expect_equal(fit$fit$models$model_1$sse, brown_hw(y, fit$fit$models$model_1$alpha)$SSE, tolerance = 1e-10)
})

test_that("brown uses alpha = 0.5 when the lead leaves no error to score", {

    data <- brown_m750[1:8, ]
    fit  <- brown_fit_data(data, lead = 8L)
    expect_identical(fit$fit$models$model_1$alpha, 0.5)
    expect_true(is.na(fit$fit$models$model_1$sse))

    # Two scored errors, the second from a state that depends on alpha
    fit <- brown_fit_data(data, lead = 6L)
    expect_false(is.na(fit$fit$models$model_1$sse))
    y     <- data$value
    start <- brown_line_start(y, 8)
    sse   <- vapply(brown_grid_ref, brown_sse_ref, numeric(1), y = y, start = start, lead = 6)
    expect_lte(brown_sse_ref(y, fit$fit$models$model_1$alpha, start, 6), min(sse) * (1 + 1e-9))

    # A fixed alpha is kept and scored
    fit <- brown_fit_data(data, alpha = 0.25, lead = 8L)
    expect_identical(fit$fit$models$model_1$alpha, 0.25)
})

test_that("brown matches HoltWinters with alpha near the bounds of (0, 1)", {

    y <- brown_m750$value
    future <- brown_future(brown_m750, 12)

    for (a in c(0.001, 0.01, 0.99, 0.999)) {
        fit <- brown_fit_data(brown_m750, alpha = a, init = "first")
        hw  <- brown_hw(y, a)
        info <- paste("alpha", a)
        expect_equal(fit$fit$data$.fitted[-(1:2)], as.numeric(hw$fitted[, "xhat"]), tolerance = 1e-9, info = info)
        expect_equal(predict(fit, new_data = future)$.pred, as.numeric(stats::predict(hw, n.ahead = 12)),
                     tolerance = 1e-9, info = info)
    }
})

test_that("brown keeps its precision for a fixed alpha outside the tuning range", {

    # Fixed weights within 1e-9 of 0 or 1 are valid. The level and slope must
    # not be recovered from the difference of two nearly equal smoothed series.
    big <- brown_monthly(1e8 + 50 * sin(1:120) + 0.3 * (1:120))

    cases <- list(
        list(data = brown_m750, init = "first"),
        list(data = brown_m750, init = "regression"),
        list(data = big, init = "first")
    )
    for (case in cases) {
        y     <- case$data$value
        n     <- length(y)
        start <- if (case$init == "first") c(level = y[1], slope = y[2] - y[1]) else brown_line_start(y, 10)
        h     <- 12
        new   <- brown_future(case$data, h)
        for (a in c(1 - 1e-12, 1 - 1e-9, 1e-9, 1e-12)) {
            info  <- paste(case$init, n, "alpha", format(a, digits = 15))
            fit   <- brown_fit_data(case$data, alpha = a, init = case$init)
            model <- fit$fit$models$model_1
            st    <- brown_holt_states(y, a, start)
            expect_equal(model$level, st$level[n], tolerance = 1e-12, info = info)
            expect_equal(model$slope, st$slope[n], tolerance = 1e-10, info = info)
            expect_equal(fit$fit$data$.fitted[-1], st$level[-n] + st$slope[-n], tolerance = 1e-12, info = info)
            expect_equal(predict(fit, new_data = new)$.pred, st$level[n] + st$slope[n] * seq_len(h),
                         tolerance = 1e-12, info = info)
        }
    }
})


test_that("brown gives the same fit when a constant is added to the series", {

    # Adding a constant to y adds it to the level and changes no error, so the
    # search, the slope and the SSE must not depend on it, however large the
    # level. Whole numbers stay exact after the shift, so both fits see the
    # same errors.
    set.seed(7)
    z      <- cumsum(sample(-3:5, 200, replace = TRUE))
    data_z <- brown_monthly(z)
    new    <- brown_future(data_z, 12)

    cases <- list(
        list(alpha = NULL, init = "regression", lead = 1L),
        list(alpha = NULL, init = "first", lead = 3L),
        list(alpha = 0.3, init = "regression", lead = 1L)
    )
    for (case in cases) {
        ref   <- brown_fit_data(data_z, alpha = case$alpha, init = case$init, lead = case$lead)
        m0    <- ref$fit$models$model_1
        pred0 <- predict(ref, new_data = new)$.pred
        for (shift in c(1e12, 1e13)) {
            info <- paste(case$init, "lead", case$lead, "alpha", if (is.null(case$alpha)) "searched" else case$alpha,
                          "shift", shift)
            fit  <- brown_fit_data(brown_monthly(z + shift), alpha = case$alpha, init = case$init, lead = case$lead)
            m1   <- fit$fit$models$model_1
            # Rounding of the shifted values themselves (a few units in the
            # last place of the shift)
            tol  <- 4 * .Machine$double.eps * shift

            expect_identical(m1$alpha, m0$alpha, info = info)
            expect_identical(fit$fit$desc, ref$fit$desc, info = info)
            expect_equal(m1$slope, m0$slope, tolerance = 1e-12, info = info)
            expect_equal(m1$sse, m0$sse, tolerance = 1e-12, info = info)
            expect_lte(abs(m1$level - shift - m0$level), tol)
            expect_lte(max(abs(fit$fit$data$.fitted[-1] - shift - ref$fit$data$.fitted[-1])), tol)
            expect_lte(max(abs(predict(fit, new_data = new)$.pred - shift - pred0)), tol)
        }
    }
})


# FORECAST::ETS: LOOSE CHECK ----

test_that("brown agrees with forecast::ets(model = 'AAN') on a long series once ets's start has died out", {

    skip_if_not_installed("forecast")

    y      <- brown_m750$value
    future <- brown_future(brown_m750, 12)

    for (a in c(0.2, 0.5, 0.8)) {
        fit <- brown_fit_data(brown_m750, alpha = a, init = "first")
        ets <- forecast::ets(stats::ts(y), model = "AAN", damped = FALSE, alpha = a * (2 - a), beta = a^2)
        ref <- as.numeric(forecast::forecast(ets, h = 12)$mean)
        expect_equal(predict(fit, new_data = future)$.pred, ref, tolerance = 1e-3, info = paste("alpha", a))
    }
})


# FIXED ALPHA ----

test_that("brown aborts on a fixed alpha outside (0, 1) instead of clamping it", {

    data <- brown_m750[1:24, ]
    for (a in list(0, 1, -0.2, 1.5, NA_real_, c(0.2, 0.4))) {
        expect_error(brown_fit_data(data, alpha = a), class = "fc_brown_args", info = deparse(a))
    }
    expect_error(brown_fit_data(data, alpha = 0), "strictly\\s+between\\s+0\\s+and\\s+1")
})


# BRIDGE ----

test_that("brown returns a positional bridge with its state and no extras", {

    data <- brown_m750[1:48, ]
    fit  <- brown_fit_data(data, alpha = 0.4)
    bridge <- fit$fit

    expect_s3_class(bridge, c("brown_fit_impl", "fc_bridge"))
    expect_null(bridge$extras)
    expect_identical(names(bridge$data), c("date", ".actual", ".fitted", ".residuals"))
    expect_identical(bridge$data$date, data$date)
    expect_identical(bridge$data$.actual, data$value)

    model <- bridge$models$model_1
    expect_identical(model$init, "regression")
    expect_identical(model$init_k, 10L)
    expect_identical(model$lead, 1L)
    expect_identical(model$n, 48L)
    expect_equal(model$sse, sum(bridge$data$.residuals^2, na.rm = TRUE))
    expect_equal(model$level, 2 * model$s1 - model$s2)
    expect_equal(model$slope, 0.4 / 0.6 * (model$s1 - model$s2))
    expect_identical(bridge$desc, "BROWN [0.400]")

    expect_true(inherits(bridge, fcflow:::positional_bridge_classes))
    expect_output(print(fit), "alpha")

    # Forecasts continue the last level and slope for nrow(new_data) steps
    future <- brown_future(data, 7)
    expect_equal(predict(fit, new_data = future)$.pred, model$level + model$slope * 1:7)
    expect_identical(nrow(predict(fit, new_data = future[0, ])), 0L)
})

test_that("the brown description never shows a valid alpha as 0 or 1", {

    data <- brown_m750[1:48, ]
    desc <- function(a) brown_fit_data(data, alpha = a)$fit$desc

    # Three decimals, or more when three would round alpha to 0 or 1
    expect_identical(desc(0.35), "BROWN [0.350]")
    expect_identical(desc(0.0004), "BROWN [0.0004]")
    expect_identical(desc(0.9996), "BROWN [0.9996]")
    expect_identical(desc(1 - 1e-9), "BROWN [0.999999999]")
    expect_identical(desc(1e-12), "BROWN [0.000000000001]")

    fit <- brown_fit_data(data, alpha = 0.0004)
    expect_identical(fc_table(fit)$.model_desc, "BROWN [0.0004]")

    # The printed alpha too
    expect_output(print(brown_fit_data(data, alpha = 1 - 1e-9)), "alpha: 0.999999999 (fixed)", fixed = TRUE)

    # Closer to 0 or 1 than 16 decimals show
    expect_identical(fcflow:::brown_format_alpha(1e-300), "1e-300")
    expect_identical(fcflow:::brown_format_alpha(1 - 2^-53), "0.9999999999999999")
})


# ENGINE ARGUMENTS ----

brown_in_data <- function(n = 36, start = "2015-01-01", by = "month", seed = 3) {
    set.seed(seed)
    tibble::tibble(
        date  = seq(as.Date(start), by = by, length.out = n),
        value = 50 + 1.5 * seq_len(n) + stats::rnorm(n, sd = 2)
    )
}

test_that("smooth_level is the only tunable argument of the brown engine", {

    skip_if_not_installed("tune")

    spec <- exp_smoothing() %>% parsnip::set_engine("brown")
    tun  <- tune::tunable(spec)
    expect_identical(tun$name, "smooth_level")
    expect_identical(tun$call_info[[1]], list(pkg = "fcflow", fun = "smooth_level"))

    # The other main arguments are not passed to the engine
    spec <- exp_smoothing(seasonal_period = 12, smooth_level = 0.3) %>% parsnip::set_engine("brown")
    expect_identical(names(parsnip::translate(spec)$method$fit$args), c("x", "y", "alpha"))
    expect_identical(parsnip::required_pkgs(spec, infra = FALSE), "fcflow")
})

test_that("brown engine arguments are validated", {

    data <- brown_in_data()
    fit_eng <- function(...) {
        exp_smoothing() %>% parsnip::set_engine("brown", ...) %>% fit(value ~ date, data = data)
    }

    expect_error(fit_eng(init = "last"), "init")
    expect_error(fit_eng(init_k = 1), class = "fc_brown_args")
    expect_error(fit_eng(init_k = 2.5), class = "fc_brown_args")
    expect_error(fit_eng(lead = 0), class = "fc_brown_args")
    expect_error(fit_eng(lead = 1.5), class = "fc_brown_args")
    expect_error(fit_eng(lead = NA), class = "fc_brown_args")

    # Infinite values and values beyond the integer range abort the same way,
    # without a coercion warning
    for (value in list(Inf, -Inf, NaN, 1e10, .Machine$integer.max + 1)) {
        info <- format(value)
        expect_no_warning(expect_error(fit_eng(init_k = value), class = "fc_brown_args", info = info))
        expect_no_warning(expect_error(fit_eng(lead = value), class = "fc_brown_args", info = info))
    }
    expect_error(fit_eng(init_k = Inf), "init_k", fixed = TRUE)
    expect_identical(fit_eng(init_k = .Machine$integer.max)$fit$models$model_1$init_k, .Machine$integer.max)

    model_fit <- fit_eng(init = "first", init_k = 5, lead = 2)
    model     <- model_fit$fit$models$model_1
    expect_identical(model$init, "first")
    expect_identical(model$init_k, 5L)
    expect_identical(model$lead, 2L)
})


# OTHER PREDICTORS ----

test_that("brown ignores other predictors without a message", {

    data <- brown_in_data(40)
    set.seed(9)
    data$x1  <- stats::rnorm(40)
    data$grp <- rep(c("a", "b"), 20)
    future   <- tibble::tibble(
        date = seq(max(data$date), by = "month", length.out = 7)[-1],
        x1   = stats::rnorm(6),
        grp  = "a"
    )

    spec <- exp_smoothing() %>% parsnip::set_engine("brown")
    ref  <- fit(spec, value ~ date, data = data)

    expect_no_warning(expect_no_message(
        with_x <- fit(spec, value ~ date + x1 + grp, data = data)
    ))
    expect_equal(with_x$fit$models, ref$fit$models)
    expect_equal(with_x$fit$data, ref$fit$data)
    expect_equal(predict(with_x, new_data = future), predict(ref, new_data = future[, "date"]))

    with_xy <- parsnip::fit_xy(spec, x = data[, c("x1", "date")], y = data$value)
    expect_equal(with_xy$fit$models, ref$fit$models)
})


# REFIT AND CALIBRATION ----

test_that("brown fits calibrate in-sample and refit with a fixed alpha kept fixed", {

    data  <- brown_in_data(48)
    train <- data[1:40, ]
    test  <- data[41:48, ]

    fixed    <- exp_smoothing(smooth_level = 0.35) %>% parsnip::set_engine("brown") %>% fit(value ~ date, data = train)
    searched <- exp_smoothing() %>% parsnip::set_engine("brown", init = "first") %>% fit(value ~ date, data = train)

    calib <- fc_table(fixed, searched) %>% fc_calibrate(test)
    expect_identical(calib$.type, c("Test", "Test"))
    acc <- fc_accuracy(calib)
    expect_true(all(is.finite(acc$rmse)))

    # In-sample calibration uses the stored one-step fitted values
    calib_in <- fc_table(fixed) %>% fc_calibrate(train)
    expect_identical(calib_in$.type, "Fitted")
    expect_equal(calib_in$.calibration_data[[1]]$.prediction, fixed$fit$data$.fitted)

    refit <- calib %>% fc_refit(data)
    alpha_fixed    <- refit$.model[[1]]$fit$models$model_1
    alpha_searched <- refit$.model[[2]]$fit$models$model_1
    expect_identical(alpha_fixed$alpha, 0.35)
    expect_true(alpha_fixed$alpha_fixed)
    expect_identical(alpha_fixed$n, 48L)
    expect_false(alpha_searched$alpha_fixed)
    expect_identical(alpha_searched$init, "first")
    expect_identical(alpha_searched$n, 48L)

    fc <- refit %>% fc_forecast(h = 6, actual_data = data)
    expect_identical(sum(fc$.key == "prediction"), 12L)
    expect_false(anyNA(fc$.value[fc$.key == "prediction"]))
})
