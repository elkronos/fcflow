# ---- INTERMITTENT_REG(): CROSTON, SBA, TSB AND ADIDA ----
#
# References:
# - croston: forecast::croston() (fitted values and forecasts). Both start
#   from the first demand (its size, and its interval from the start of the
#   series), so they agree to rounding after it. Fitted values up to the
#   first demand are compared with hand-written values only: versions of
#   forecast differ there (0 up to 9.0.2, NA in its development version),
#   and the engine gives NA for the first row and 0 until the first demand.
# - sba: forecast::croston() times 1 - alpha / 2 (Syntetos and Boylan, 2005).
# - tsb: im_ref_tsb() below, written from Teunter, Syntetos and Babai (2011),
#   started at the first demand from Croston's state.
# - adida: im_ref_adida() below, which recomputes the method from scratch at
#   every forecast origin (Nikolopoulos et al., 2011), and forecast::ses()
#   with initial = "simple" on the bucket sums.

im_monthly <- function(y, start = "2015-01-01") {
    tibble::tibble(
        date  = seq(as.Date(start), by = "month", length.out = length(y)),
        value = y
    )
}

# Intermittent series: zeros in most periods, leading and trailing zeros.
# Each has at least two demands and ends in a zero, as forecast::croston()
# 9.0.2 needs: it stops on a series with fewer than two demands, and its
# forecast is the last fitted value, which misses a demand in the last
# period.
im_series <- list(
    random   = local({
        set.seed(101)
        ifelse(stats::runif(72) < 0.3, stats::rpois(72, 4) + 1, 0)
    }),
    leading  = c(0, 0, 0, 5, 0, 0, 3, 0, 0, 0, 0, 7, 0, 2, 0, 0, 0, 0, 0, 4, 0, 0),
    first    = c(3, 0, 0, 0, 1, 2, 0, 0, 0, 0, 6, 0, 0, 1, 0, 0),
    fraction = c(0, 1.5, 0, 0, 0.25, 0, 0, 0, 2.75, 0, 0, 0, 0, 0, 0.5, 0, 0, 0)
)

im_spec <- function(engine, ...) {
    intermittent_reg(...) %>% parsnip::set_engine(engine)
}

im_fit <- function(engine, data, ...) {
    im_spec(engine, ...) %>% fit(value ~ date, data = data)
}

im_bridge <- function(model_fit) {
    if (inherits(model_fit, "workflow")) model_fit$fit$fit$fit else model_fit$fit
}

im_croston <- function(y, alpha, h = 3) {
    r <- forecast::croston(y, h = h, alpha = alpha)
    list(fitted = as.numeric(r$fitted), mean = as.numeric(r$mean))
}

# Rows after the first demand, where the fitted values of forecast::croston()
# do not depend on its version
im_after_first_demand <- function(y) {
    seq_along(y) > which(y != 0)[1]
}

# The engine's fitted values up to the first demand: NA for the first row,
# then 0
im_before_first_demand <- function(y) {
    c(NA_real_, rep(0, which(y != 0)[1] - 1))
}

# TSB written out for one series: no forecast before the first demand (0),
# then size z and probability p from the first demand, both smoothed after it
im_ref_tsb <- function(y, alpha, beta) {
    n       <- length(y)
    fitted  <- rep(NA_real_, n)
    started <- FALSE
    z <- NA_real_
    p <- NA_real_
    for (t in seq_len(n)) {
        if (t > 1) fitted[t] <- if (started) p * z else 0
        if (!started) {
            if (y[t] > 0) {
                started <- TRUE
                z <- y[t]
                p <- 1 / t
            }
        } else {
            p <- (1 - beta) * p + beta * (y[t] > 0)
            if (y[t] > 0) z <- (1 - alpha) * z + alpha * y[t]
        }
    }
    list(fitted = fitted, mean = if (started) p * z else 0)
}

# ADIDA from the values up to a forecast origin: sum buckets of m values that
# end at the origin (the oldest values that do not fill a bucket are left
# out), smooth the sums with SES started at the first sum, divide by m
im_ref_adida_origin <- function(y, m, alpha) {
    n <- length(y)
    if (n < m) return(NA_real_)
    sums  <- colSums(matrix(y[(n %% m + 1):n], nrow = m))
    level <- sums[1]
    for (b in sums[-1]) level <- alpha * b + (1 - alpha) * level
    level / m
}

im_ref_adida <- function(y, m, alpha) {
    n <- length(y)
    list(
        fitted = c(NA_real_, vapply(seq_len(n - 1), function(t) im_ref_adida_origin(y[1:t], m, alpha), numeric(1))),
        mean   = im_ref_adida_origin(y, m, alpha)
    )
}

# Average inter-demand interval rounded half up: the default ADIDA period
im_adi_period <- function(y) {
    if (!any(y != 0)) return(1L)
    as.integer(floor(max(which(y != 0)) / sum(y != 0) + 0.5))
}


# REFERENCES ----

test_that("croston matches forecast::croston() on several series", {

    for (nm in names(im_series)) {
        y    <- im_series[[nm]]
        data <- im_monthly(y)
        for (alpha in c(0.1, 0.3)) {
            info      <- paste(nm, alpha)
            model_fit <- im_fit("croston", data, smooth_level = alpha)
            bridge    <- im_bridge(model_fit)
            ref       <- im_croston(y, alpha, h = 4)
            keep      <- im_after_first_demand(y)

            expect_s3_class(bridge, "intermittent_fit_impl")
            expect_equal(bridge$data$.fitted[keep], ref$fitted[keep], tolerance = 1e-10, info = info)
            expect_equal(bridge$data$.residuals[keep], (y - ref$fitted)[keep], tolerance = 1e-10, info = info)
            expect_identical(bridge$data$.fitted[!keep], im_before_first_demand(y), info = info)

            future <- tibble::tibble(date = seq(max(data$date), by = "month", length.out = 5)[-1])
            expect_equal(predict(model_fit, future)$.pred, ref$mean, tolerance = 1e-10, info = info)
        }
    }

    # The default weight is 0.1, as in forecast::croston()
    y <- im_series$random
    expect_equal(
        im_bridge(im_fit("croston", im_monthly(y)))$models$model_1$forecast,
        im_croston(y, 0.1)$mean[1],
        tolerance = 1e-10
    )
})

test_that("sba is croston times 1 - alpha / 2", {

    for (nm in names(im_series)) {
        y <- im_series[[nm]]
        for (alpha in c(0.1, 0.25)) {
            info   <- paste(nm, alpha)
            bridge <- im_bridge(im_fit("sba", im_monthly(y), smooth_level = alpha))
            ref    <- im_croston(y, alpha)
            keep   <- im_after_first_demand(y)
            expect_equal(bridge$data$.fitted[keep], (1 - alpha / 2) * ref$fitted[keep], tolerance = 1e-10, info = info)
            expect_identical(bridge$data$.fitted[!keep], im_before_first_demand(y), info = info)
            expect_equal(bridge$models$model_1$forecast, (1 - alpha / 2) * ref$mean[1], tolerance = 1e-10, info = info)

            croston <- im_bridge(im_fit("croston", im_monthly(y), smooth_level = alpha))$models$model_1
            expect_equal(bridge$models$model_1$size, croston$size, info = info)
            expect_equal(bridge$models$model_1$interval, croston$interval, info = info)
        }
    }
})

test_that("tsb matches the method written out from the paper", {

    for (nm in names(im_series)) {
        y <- im_series[[nm]]
        for (w in list(c(0.1, 0.1), c(0.3, 0.05), c(0.05, 0.4))) {
            info      <- paste(nm, w[1], w[2])
            model_fit <- im_fit("tsb", im_monthly(y), smooth_level = w[1], smooth_probability = w[2])
            bridge    <- im_bridge(model_fit)
            ref       <- im_ref_tsb(y, alpha = w[1], beta = w[2])
            expect_equal(bridge$data$.fitted, ref$fitted, tolerance = 1e-10, info = info)
            expect_equal(bridge$models$model_1$forecast, ref$mean, tolerance = 1e-10, info = info)

            future <- tibble::tibble(date = max(im_monthly(y)$date) + c(31, 62))
            expect_equal(predict(model_fit, future)$.pred, rep(ref$mean, 2), tolerance = 1e-10, info = info)
        }
    }

    # At the first demand TSB and Croston forecast the same value
    y <- im_series$leading
    first <- which(y > 0)[1]
    tsb     <- im_bridge(im_fit("tsb", im_monthly(y)))$data$.fitted
    croston <- im_bridge(im_fit("croston", im_monthly(y)))$data$.fitted
    expect_equal(tsb[first + 1], croston[first + 1])
    expect_equal(tsb[first + 1], y[first] / first)

    # Unlike Croston's forecast, TSB's decreases during a run of zeros
    run <- (first + 2):(first + 3)
    expect_true(all(diff(tsb[run]) < 0))
    expect_true(all(diff(croston[run]) == 0))
})

test_that("adida matches the method recomputed at every origin and forecast::ses() on the bucket sums", {

    for (nm in names(im_series)) {
        y <- im_series[[nm]]
        for (m in c(1L, 2L, 3L, 5L)) {
            for (alpha in c(0.1, 0.4)) {
                info   <- paste(nm, m, alpha)
                bridge <- im_bridge(im_fit("adida", im_monthly(y), aggregation_period = m, smooth_level = alpha))
                ref    <- im_ref_adida(y, m, alpha)
                expect_equal(bridge$data$.fitted, ref$fitted, tolerance = 1e-10, info = info)
                expect_equal(bridge$models$model_1$forecast, ref$mean, tolerance = 1e-10, info = info)
                expect_true(all(is.na(bridge$data$.fitted[seq_len(m)])), info = info)

                n    <- length(y)
                sums <- colSums(matrix(y[(n %% m + 1):n], nrow = m))
                ses  <- forecast::ses(sums, alpha = alpha, initial = "simple", h = 1)
                expect_equal(bridge$models$model_1$forecast, as.numeric(ses$mean) / m, tolerance = 1e-10, info = info)
            }
        }
    }
})

test_that("adida uses each series' average inter-demand interval, rounded, by default", {

    for (nm in names(im_series)) {
        y      <- im_series[[nm]]
        m      <- im_adi_period(y)
        bridge <- im_bridge(im_fit("adida", im_monthly(y)))
        expect_identical(bridge$models$model_1$aggregation_period, m, info = nm)
        expect_equal(bridge$models$model_1$forecast, im_ref_adida(y, m, 0.1)$mean, tolerance = 1e-10, info = nm)
        expect_null(bridge$extras$aggregation_period)
    }

    # Halves round up: demands at positions 3 and 5 give an interval of 2.5
    y <- c(0, 0, 4, 0, 2, 0, 0, 0)
    expect_identical(im_bridge(im_fit("adida", im_monthly(y)))$models$model_1$aggregation_period, 3L)
})


# EDGE CASES ----

test_that("a series without demand forecasts 0 with every engine", {

    y    <- rep(0, 12)
    data <- im_monthly(y)
    for (engine in c("croston", "sba", "tsb", "adida")) {
        model_fit <- im_fit(engine, data)
        bridge    <- im_bridge(model_fit)
        expect_identical(bridge$models$model_1$forecast, 0, info = engine)
        expect_identical(bridge$models$model_1$n_demand, 0L, info = engine)
        expect_true(is.na(bridge$data$.fitted[1]), info = engine)
        expect_true(all(bridge$data$.fitted[-1] == 0), info = engine)
        expect_equal(predict(model_fit, data[1:3, ])$.pred, rep(0, 3), info = engine)
    }
    expect_identical(im_bridge(im_fit("adida", data))$models$model_1$aggregation_period, 1L)
})

test_that("a single demand sets the state, after leading zeros and before trailing zeros", {

    y    <- c(0, 0, 0, 6, 0, 0, 0, 0)
    data <- im_monthly(y)

    # Croston and SBA: size 6 over an interval of 4 periods, kept through the
    # trailing zeros
    croston <- im_bridge(im_fit("croston", data))
    expect_equal(croston$data$.fitted, c(NA, 0, 0, 0, rep(6 / 4, 4)))
    expect_equal(croston$models$model_1$size, 6)
    expect_equal(croston$models$model_1$interval, 4)
    expect_identical(croston$models$model_1$since, 4L)
    expect_equal(im_bridge(im_fit("sba", data))$models$model_1$forecast, 0.95 * 6 / 4)

    # TSB: the probability falls in each trailing zero
    tsb <- im_bridge(im_fit("tsb", data, smooth_probability = 0.2))
    expect_equal(tsb$data$.fitted, c(NA, 0, 0, 0, 6 * 0.25 * 0.8^(0:3)))
    expect_equal(tsb$models$model_1$probability, 0.25 * 0.8^4)

    # ADIDA: the default period is 4, so two buckets of 4
    adida <- im_bridge(im_fit("adida", data))
    expect_identical(adida$models$model_1$aggregation_period, 4L)
    expect_equal(adida$models$model_1$forecast, (0.1 * 0 + 0.9 * 6) / 4)

    # A demand in the first period
    first <- im_bridge(im_fit("croston", im_monthly(c(2, 0, 0))))
    expect_equal(first$data$.fitted, c(NA, 2, 2))
    expect_equal(first$models$model_1$forecast, 2)

    # A demand in the last period updates the forecast (forecast::croston()
    # 9.0.2 leaves it out): size 5 + 0.1 * (1 - 5) = 4.6 over an interval
    # of 1 + 0.1 * (3 - 1) = 1.2
    last <- im_bridge(im_fit("croston", im_monthly(c(5, 0, 0, 1))))
    expect_equal(last$data$.fitted, c(NA, 5, 5, 5))
    expect_equal(last$models$model_1$forecast, 4.6 / 1.2, tolerance = 1e-12)
})

test_that("an adida series shorter than its aggregation period forecasts NA with a warning", {

    data <- im_monthly(c(0, 2, 0, 1))
    expect_warning(
        model_fit <- im_fit("adida", data, aggregation_period = 6),
        "fewer rows than"
    )
    expect_true(is.na(im_bridge(model_fit)$models$model_1$forecast))
    expect_true(all(is.na(im_bridge(model_fit)$data$.fitted)))
    expect_true(all(is.na(predict(model_fit, data)$.pred)))

    # Exactly one bucket: its mean
    model_fit <- expect_no_warning(im_fit("adida", data, aggregation_period = 4))
    expect_equal(im_bridge(model_fit)$models$model_1$forecast, 3 / 4)
})

test_that("a series with one row fits every engine", {

    for (engine in c("croston", "sba", "tsb", "adida")) {
        bridge <- im_bridge(im_fit(engine, im_monthly(5)))
        expect_true(is.na(bridge$data$.fitted), info = engine)
        expected <- if (engine == "sba") 5 * 0.95 else 5
        expect_equal(bridge$models$model_1$forecast, expected, info = engine)
    }
})


# DATA THAT ABORTS ----

test_that("negative values abort", {

    data <- im_monthly(c(0, 3, -1, 0, 2, 0))
    for (engine in c("croston", "sba", "tsb", "adida")) {
        expect_error(im_fit(engine, data), class = "fc_intermittent_negative_values", info = engine)
    }
    panel <- dplyr::bind_rows(
        dplyr::mutate(im_monthly(c(0, 1, 0, 2)), id = "ok"),
        dplyr::mutate(im_monthly(c(0, -4, 0, 2)), id = "returns")
    )
    expect_error(
        im_spec("croston", id = "id") %>% fit(value ~ date + id, data = panel),
        "series returns"
    )
})

test_that("missing values abort on every fitting path", {

    data <- im_monthly(im_series$leading)
    data$value[c(5, 9)] <- NA

    for (engine in c("croston", "sba", "tsb", "adida")) {
        # fit_xy() and a recipe workflow keep the rows
        expect_error(
            parsnip::fit_xy(im_spec(engine), x = data[, "date"], y = data$value),
            class = "fc_intermittent_missing_values",
            info  = engine
        )
        wf <- workflows::workflow() %>%
            workflows::add_model(im_spec(engine)) %>%
            workflows::add_recipe(recipes::recipe(value ~ date, data = data))
        expect_error(fit(wf, data), class = "fc_intermittent_missing_values", info = engine)

        # The formula drops them, which leaves gaps in the dates
        expect_error(im_fit(engine, data), class = "fc_intermittent_missing_periods", info = engine)
    }

    expect_error(
        parsnip::fit_xy(im_spec("croston"), x = data[1:4, "date"], y = c(0, Inf, 1, 0)),
        class = "fc_intermittent_data"
    )
})

test_that("dates that skip periods or repeat abort, and calendars with regular gaps do not", {

    data <- im_monthly(im_series$random)
    expect_error(im_fit("tsb", data[-c(10, 11), ]), "skip 2 periods")
    expect_error(im_fit("tsb", data[-c(10, 11), ]), class = "fc_intermittent_missing_periods")

    # A panel without id repeats dates
    stacked <- dplyr::bind_rows(data, data)
    expect_error(im_fit("croston", stacked), class = "fc_intermittent_dates")
    expect_error(im_fit("croston", stacked), "name the column")

    # Within a series of a panel
    panel <- dplyr::bind_rows(
        dplyr::mutate(data, id = "a"),
        dplyr::mutate(data[c(1:20, 20:30), ], id = "b")
    )
    expect_error(
        im_spec("croston", id = "id") %>% fit(value ~ date + id, data = panel),
        "more than once in series b"
    )

    # A gap in one series of a panel names that series
    panel <- dplyr::bind_rows(
        dplyr::mutate(data, id = "a"),
        dplyr::mutate(data[-30, ], id = "b")
    )
    expect_error(
        im_spec("adida", id = "id") %>% fit(value ~ date + id, data = panel),
        "series b"
    )

    # Business days skip weekends in every week: not missing periods
    days <- seq(as.Date("2023-01-02"), by = "day", length.out = 120)
    days <- days[!format(days, "%u") %in% c("6", "7")]
    set.seed(3)
    business <- tibble::tibble(date = days, value = ifelse(stats::runif(length(days)) < 0.2, 2, 0))
    model_fit <- expect_no_error(im_fit("croston", business))
    keep      <- im_after_first_demand(business$value)
    expect_equal(
        im_bridge(model_fit)$data$.fitted[keep],
        im_croston(business$value, 0.1)$fitted[keep],
        tolerance = 1e-10
    )

    # Weekly data and month-end data are equally spaced
    weekly <- tibble::tibble(
        date  = seq(as.Date("2022-01-03"), by = "week", length.out = 30),
        value = im_series$random[1:30]
    )
    expect_no_error(im_fit("tsb", weekly))
    month_end <- tibble::tibble(
        date  = seq(as.Date("2020-02-01"), by = "month", length.out = 30) - 1,
        value = im_series$random[1:30]
    )
    expect_no_error(im_fit("tsb", month_end))
})


test_that("rows only for the periods with a demand abort at any frequency", {

    set.seed(42)
    demand <- function(n) ifelse(stats::runif(n) < 0.35, stats::rpois(n, 3) + 1, 0)
    full <- list(
        monthly = tibble::tibble(date = seq(as.Date("2018-01-01"), by = "month", length.out = 48), value = demand(48)),
        weekly  = tibble::tibble(date = seq(as.Date("2018-01-01"), by = "week", length.out = 80), value = demand(80)),
        daily   = tibble::tibble(date = seq(as.Date("2018-01-01"), by = "day", length.out = 120), value = demand(120))
    )
    for (nm in names(full)) {
        expect_no_error(im_fit("croston", full[[nm]]))
        only <- full[[nm]][full[[nm]]$value > 0, ]
        for (engine in c("croston", "sba", "tsb", "adida")) {
            expect_error(im_fit(engine, only), class = "fc_intermittent_missing_periods", info = paste(nm, engine))
        }
    }

    # In a panel, the error names the series
    panel <- dplyr::bind_rows(
        dplyr::mutate(full$weekly, id = "complete"),
        dplyr::mutate(full$weekly[full$weekly$value > 0, ], id = "demand_only")
    )
    expect_error(
        im_spec("croston", id = "id") %>% fit(value ~ date + id, data = panel),
        "series demand_only"
    )

    # The formula interface drops the rows with a missing value
    monthly <- full$monthly
    monthly$value[seq_len(48) %% 2 == 0 | seq_len(48) %% 3 == 0] <- NA
    expect_error(im_fit("croston", monthly), class = "fc_intermittent_missing_periods")
    daily <- full$daily
    set.seed(8)
    daily$value[sample(120, 80)] <- NA
    expect_error(im_fit("tsb", daily), class = "fc_intermittent_missing_periods")

    # Three months with a gap of two
    three <- tibble::tibble(date = as.Date(c("2020-01-01", "2020-02-01", "2020-05-01")), value = c(1, 0, 2))
    expect_error(im_fit("croston", three), "skip 2 periods")

    # Rows only in the months with a demand, 3 or 4 months apart: 4 months
    # is less than 1.5 times 3, but not a whole number of 3-month steps.
    # Alone and next to a complete monthly series.
    months <- seq(as.Date("2015-01-01"), by = "month", length.out = 48)
    txn    <- tibble::tibble(
        date  = months[cumsum(rep(c(3, 4), 6))],
        value = c(5, 4, 6, 5, 4, 5, 6, 4, 5, 5, 4, 6)
    )
    for (engine in c("croston", "sba", "tsb", "adida")) {
        expect_error(im_fit(engine, txn), class = "fc_intermittent_missing_periods", info = engine)
    }
    panel <- dplyr::bind_rows(
        dplyr::mutate(full$monthly, id = "full"),
        dplyr::mutate(txn, id = "txn")
    )
    err <- expect_error(
        im_spec("croston", id = "id") %>% fit(value ~ date + id, data = panel),
        class = "fc_intermittent_missing_periods"
    )
    expect_match(conditionMessage(err), "skip 28 periods")
    expect_match(conditionMessage(err), "series txn")
    # Quarterly data with a missing quarter still find the gap, and
    # complete quarterly data fit
    quarters <- tibble::tibble(
        date  = seq(as.Date("2015-01-01"), by = "quarter", length.out = 12),
        value = demand(12)
    )
    expect_no_error(im_fit("croston", quarters))
    expect_error(im_fit("croston", quarters[-5, ]), "skip 1 period")
})

test_that("calendars with closed periods fit, and so do short series next to them", {

    set.seed(5)
    demand <- function(dates) tibble::tibble(date = dates, value = ifelse(stats::runif(length(dates)) < 0.3, 2, 0))
    days  <- seq(as.Date("2023-01-02"), by = "day", length.out = 120)
    month_days <- function(...) {
        sort(do.call(c, lapply(list(...), function(d) seq(as.Date(d), by = "month", length.out = 12))))
    }
    hours <- seq(as.POSIXct("2023-03-06 09:00", tz = "America/New_York"), by = "hour", length.out = 24 * 21)

    calendars <- list(
        six_day_week   = days[format(days, "%u") != "7"],
        quarterly      = seq(as.Date("2015-01-01"), by = "quarter", length.out = 24),
        semi_monthly   = month_days("2020-01-01", "2020-01-15"),
        semi_monthly_5 = month_days("2020-01-01", "2020-01-15")[1:5],
        dekadal        = month_days("2020-01-01", "2020-01-11", "2020-01-21"),
        mon_wed_fri    = days[format(days, "%u") %in% c("1", "3", "5")],
        tue_thu        = days[format(days, "%u") %in% c("2", "4")],
        sessions_dst   = hours[as.integer(format(hours, "%H")) %in% 9:16 & !format(hours, "%u") %in% c("6", "7")],
        weekly_dst     = seq(as.POSIXct("2023-01-02", tz = "America/New_York"), by = "week", length.out = 60),
        daily_dst      = seq(as.POSIXct("2023-03-01", tz = "America/New_York"), by = "day", length.out = 60)
    )
    for (nm in names(calendars)) {
        expect_error(im_fit("croston", demand(calendars[[nm]])), NA, info = nm)
    }

    # A quarterly series without one quarter skips a period
    expect_error(im_fit("croston", demand(calendars$quarterly[-10])), "skip 1 period")

    # Two weeks of business days do not show the calendar on their own; next
    # to longer business-day series they do
    business <- days[!format(days, "%u") %in% c("6", "7")]
    short    <- demand(business[1:8])
    expect_error(im_fit("croston", short), class = "fc_intermittent_missing_periods")
    panel <- dplyr::bind_rows(
        dplyr::mutate(demand(business), id = "long"),
        dplyr::mutate(short, id = "short")
    )
    model_fit <- expect_no_error(im_spec("croston", id = "id") %>% fit(value ~ date + id, data = panel))
    expect_equal(
        im_bridge(model_fit)$models$model_1$forecast[2],
        im_bridge(im_fit("croston", im_monthly(short$value)))$models$model_1$forecast
    )

    # Business days at midnight in New York across the clock change of
    # 2023-11-05 give the same fit as the same days as dates, and so do
    # Mon/Wed/Fri
    bdays <- seq(as.Date("2023-09-01"), as.Date("2023-12-15"), by = "day")
    for (open in list(1:5, c(1, 3, 5))) {
        dated <- demand(bdays[as.integer(format(bdays, "%u")) %in% open])
        local <- dplyr::mutate(dated, date = as.POSIXct(format(date), tz = "America/New_York"))
        for (engine in c("croston", "tsb")) {
            expect_equal(
                dplyr::select(im_bridge(im_fit(engine, local))$models$model_1, -date),
                dplyr::select(im_bridge(im_fit(engine, dated))$models$model_1, -date),
                info = paste(engine, length(open))
            )
        }
    }
})

test_that("gaps that the closures of a calendar do not explain abort", {

    set.seed(5)
    demand <- function(dates) tibble::tibble(date = dates, value = ifelse(stats::runif(length(dates)) < 0.3, 2, 0))
    days     <- seq(as.Date("2023-01-02"), by = "day", length.out = 126)
    business <- days[!format(days, "%u") %in% c("6", "7")]

    # A few holidays in business days, and a day missing from Mon/Wed/Fri
    # data, cannot be told from closed periods: at most one in 20
    expect_no_error(im_fit("croston", demand(business[-c(15, 40, 66)])))
    mwf <- days[format(days, "%u") %in% c("1", "3", "5")]
    expect_no_error(im_fit("tsb", demand(mwf[-30])))

    # More missing weekdays abort
    expect_error(
        im_fit("croston", demand(business[-seq(4, 90, by = 9)])),
        class = "fc_intermittent_missing_periods"
    )

    # Four holidays in 53 business days, more than one in 20: the message
    # counts the open periods, names the first missing one and does not ask
    # for zeros on weekends
    span <- seq(as.Date("2023-11-20"), as.Date("2024-01-31"), by = "day")
    open <- span[!format(span, "%u") %in% c("6", "7")]
    hol  <- as.Date(c("2023-11-23", "2023-12-25", "2024-01-01", "2024-01-15"))
    err  <- expect_error(im_fit("croston", demand(open[!open %in% hol])), class = "fc_intermittent_missing_periods")
    expect_match(conditionMessage(err), "lack\\s+4\\s+of\\s+its\\s+53\\s+open\\s+periods")
    expect_match(conditionMessage(err), "2023-11-23")
    expect_no_match(conditionMessage(err), "pad_value")
    # In a panel the message names the series
    panel <- dplyr::bind_rows(
        dplyr::mutate(demand(business), id = "full"),
        dplyr::mutate(demand(open[!open %in% hol]), id = "holidays")
    )
    err <- expect_error(
        im_spec("tsb", id = "id") %>% fit(value ~ date + id, data = panel),
        class = "fc_intermittent_missing_periods"
    )
    expect_match(conditionMessage(err), "2023-11-23")
    expect_match(conditionMessage(err), "in\\s+series\\s+holidays")
    # Gaps in daily data, which has no closed periods, keep the message that
    # suggests padding
    err <- expect_error(im_fit("croston", demand(days[-c(5, 6, 7, 20)])), class = "fc_intermittent_missing_periods")
    expect_match(conditionMessage(err), "skip\\s+4\\s+periods")
    expect_match(conditionMessage(err), "pad_value")

    # Two weeks of hours with 12 missing at random, one of them at 10:00 on
    # Tuesday of both weeks: that hour is never used, but it does not make
    # the other gaps closed periods
    hours <- as.POSIXct("2024-03-04", tz = "UTC") + 3600 * (0:335)
    drop  <- c(34, 34 + 168, 7, 50, 77, 95, 120, 150, 190, 230, 260, 300)
    for (engine in c("croston", "tsb")) {
        expect_error(
            im_fit(engine, demand(hours[-(drop + 1)])),
            class = "fc_intermittent_missing_periods",
            info = engine
        )
    }

    # Hours missing at random, dropped by the formula interface
    counts <- demand(hours)
    counts$value[sample(336, 40)] <- NA
    expect_error(im_fit("croston", counts), class = "fc_intermittent_missing_periods")
})


test_that("calendars whose dates are a little off their periods do not skip periods", {

    # Hourly bars from 09:00 to 16:00 on weekdays, business days at 16:00,
    # Mon/Wed/Fri at 09:00 and Tue/Thu at 09:00 in Sydney, each time stamp
    # up to two seconds off: the same fit as for exact time stamps
    days <- seq(as.Date("2024-03-04"), by = "day", length.out = 84)
    d    <- days[1:56][!format(days[1:56], "%u") %in% c("6", "7")]
    calendars <- list(
        sessions = as.POSIXct(paste(rep(format(d), each = 8), sprintf("%02d:00:00", 9:16)), tz = "UTC"),
        closes   = as.POSIXct(paste(format(d), "16:00:00"), tz = "UTC"),
        mon_wed_fri = as.POSIXct(paste(format(days[format(days, "%u") %in% c("1", "3", "5")]), "09:00:00"), tz = "UTC"),
        tue_thu  = as.POSIXct(paste(format(days[format(days, "%u") %in% c("2", "4")]), "09:00:00"), tz = "Australia/Sydney")
    )
    set.seed(3)
    for (kind in names(calendars)) {
        exact <- calendars[[kind]]
        data  <- tibble::tibble(date = exact, value = as.numeric(stats::rpois(length(exact), 0.4)))
        jittered <- dplyr::mutate(data, date = date + round(stats::runif(dplyr::n(), -2, 2), 1))
        for (engine in c("croston", "tsb")) {
            # The models keep the last date of the series, which is off too
            expect_equal(
                dplyr::select(im_bridge(im_fit(engine, jittered))$models$model_1, -date),
                dplyr::select(im_bridge(im_fit(engine, data))$models$model_1, -date),
                info = paste(kind, engine)
            )
        }
    }

    # Mon/Thu data with some Mondays moved to Tuesday by holidays: each
    # moved date stands for the Monday of its week
    mt    <- seq(as.Date("2022-01-03"), by = "day", length.out = 364)
    mt    <- mt[format(mt, "%u") %in% c("1", "4")]
    moved <- mt %in% as.Date(c("2022-01-17", "2022-05-30", "2022-09-05"))
    data  <- tibble::tibble(date = mt, value = as.numeric(stats::rpois(length(mt), 0.5)))
    expect_equal(
        dplyr::select(im_bridge(im_fit("croston", dplyr::mutate(data, date = date + moved)))$models$model_1, -date),
        dplyr::select(im_bridge(im_fit("croston", data))$models$model_1, -date)
    )
    # Also when the first date is a moved one: the calendar continues from
    # that Tuesday, and a later moved Monday is still within half a step of
    # its period
    first_moved <- mt %in% mt[c(1, 41)]
    for (engine in c("croston", "tsb")) {
        expect_equal(
            dplyr::select(im_bridge(im_fit(engine, dplyr::mutate(data, date = date + first_moved)))$models$model_1, -date),
            dplyr::select(im_bridge(im_fit(engine, data))$models$model_1, -date),
            info = engine
        )
    }
    # A Tuesday next to its Monday is a second row for that period
    extra <- dplyr::bind_rows(data, tibble::tibble(date = as.Date("2022-05-31"), value = 1))
    expect_error(im_fit("croston", extra), class = "fc_intermittent_missing_periods")
})

test_that("weekly dates that a holiday moves by up to three days do not skip periods", {

    # Weekly Mondays with two dates moved to the Friday or Saturday before,
    # or to Wednesday or Thursday: each moved date stands for the Monday of
    # its week, and the fit is the one of the Mondays
    mon  <- seq(as.Date("2022-01-03"), by = "week", length.out = 80)
    set.seed(31)
    data <- tibble::tibble(date = mon, value = as.numeric(stats::rpois(80, 0.6)))
    for (move in c(-3, -2, 2, 3)) {
        moved <- dplyr::mutate(data, date = dplyr::if_else(dplyr::row_number() %in% c(25, 50), date + move, date))
        for (engine in c("croston", "tsb")) {
            expect_equal(
                dplyr::select(im_bridge(im_fit(engine, moved))$models$model_1, -date),
                dplyr::select(im_bridge(im_fit(engine, data))$models$model_1, -date),
                info = paste(move, engine)
            )
        }
    }

    # Mondays at 10:00 in New York, moved across the clock changes, and a
    # series of a panel
    ny <- dplyr::mutate(data, date = as.POSIXct(paste(format(date), "10:00:00"), tz = "America/New_York"))
    ny$date[c(10, 62)] <- ny$date[c(10, 62)] + c(-3, 3) * 86400
    expect_no_error(im_fit("sba", ny))
    panel <- dplyr::bind_rows(
        dplyr::mutate(data, id = "a", date = dplyr::if_else(dplyr::row_number() == 30, date - 3, date)),
        dplyr::mutate(data, id = "b")
    )
    expect_no_error(intermittent_reg(id = "id") %>% parsnip::set_engine("adida") %>% fit(value ~ date + id, data = panel))

    # A week without a row is still a gap, also next to a moved date
    gap <- dplyr::mutate(data, date = dplyr::if_else(dplyr::row_number() == 25, date - 3, date))[-40, ]
    err <- expect_error(im_fit("croston", gap), class = "fc_intermittent_missing_periods")
    expect_match(conditionMessage(err), "skip 1 period", fixed = TRUE)
})


# PANELS ----

test_that("with an id each series is fit on its own, whatever the row order", {

    panel <- dplyr::bind_rows(
        dplyr::mutate(im_monthly(im_series$random), id = "random"),
        dplyr::mutate(im_monthly(im_series$leading, start = "2018-06-01"), id = "leading"),
        dplyr::mutate(im_monthly(im_series$first, start = "2019-03-01"), id = "first"),
        dplyr::mutate(im_monthly(rep(0, 10), start = "2019-01-01"), id = "none")
    )
    set.seed(11)
    shuffled <- panel[sample(nrow(panel)), ]

    for (engine in c("croston", "sba", "tsb", "adida")) {
        model_fit <- im_spec(engine, id = "id") %>% fit(value ~ date + id, data = shuffled)
        bridge    <- im_bridge(model_fit)
        expect_identical(as.character(bridge$models$model_1$id), unique(shuffled$id), info = engine)
        expect_identical(as.character(bridge$extras$id_values), shuffled$id, info = engine)

        future <- tibble::tibble(
            id   = rep(c("first", "random", "none", "leading"), each = 2),
            date = as.Date("2030-01-01") + rep(c(0, 31), 4)
        )
        pred <- predict(model_fit, future)$.pred

        for (series in unique(panel$id)) {
            info   <- paste(engine, series)
            single <- im_bridge(im_fit(engine, panel[panel$id == series, ]))
            rows   <- which(shuffled$id == series)
            fitted <- bridge$data$.fitted[rows][order(shuffled$date[rows])]
            expect_equal(fitted, single$data$.fitted, info = info)
            state <- bridge$models$model_1[as.character(bridge$models$model_1$id) == series, -1]
            expect_equal(state, single$models$model_1, info = info)
            expect_equal(pred[future$id == series], rep(single$models$model_1$forecast, 2), info = info)
        }
    }

    # ADIDA: each series has its own default period, shown as "auto"
    adida <- im_bridge(im_spec("adida", id = "id") %>% fit(value ~ date + id, data = panel))
    expect_identical(
        adida$models$model_1$aggregation_period,
        vapply(split(panel$value, factor(panel$id, unique(panel$id))), im_adi_period, integer(1), USE.NAMES = FALSE)
    )
    expect_identical(adida$desc, "ADIDA [auto, 0.100]")
})

test_that("an id the model was not trained on gets NA forecasts with a warning", {

    train <- dplyr::bind_rows(
        dplyr::mutate(im_monthly(im_series$first), id = "a"),
        dplyr::mutate(im_monthly(im_series$first * 2), id = "b")
    )
    future <- tibble::tibble(
        date = rep(max(train$date) + c(31, 62), 2),
        id   = rep(c("a", "unseen"), each = 2)
    )
    model_fit <- im_spec("tsb", id = "id") %>% fit(value ~ date + id, data = train)

    expect_warning(
        fcast <- fc_table(model_fit) %>% fc_forecast(new_data = future, keep_data = TRUE),
        class = "fc_unknown_id"
    )
    expect_true(all(is.na(fcast$.value[fcast$id == "unseen"])))
    expect_equal(
        fcast$.value[fcast$id == "a"],
        rep(im_ref_tsb(im_series$first, 0.1, 0.1)$mean, 2),
        tolerance = 1e-10
    )

    # fc_calibrate() too
    test <- dplyr::mutate(future, value = 1)
    expect_warning(
        calib <- fc_table(model_fit) %>% fc_calibrate(test, id = "id"),
        class = "fc_unknown_id"
    )
    cal_data <- calib$.calibration_data[[1]]
    expect_true(all(is.na(cal_data$.prediction[cal_data$id == "unseen"])))

    # predict() on the formula fit stops on the new id (the formula keeps
    # the training ids as factor levels); a fit_xy() model gives NA
    expect_error(predict(model_fit, future))
    xy_fit <- parsnip::fit_xy(im_spec("tsb", id = "id"), x = train[, c("date", "id")], y = train$value)
    pred   <- predict(xy_fit, future)$.pred
    expect_true(all(is.na(pred[future$id == "unseen"])))
    expect_equal(pred[future$id == "a"], fcast$.value[fcast$id == "a"], tolerance = 1e-10)

    # With a factor id column, parsnip 1.7.0 and later give the new level
    # the training levels through hardhat, which warns and makes it NA;
    # earlier versions stop on the formula fit
    train_f  <- dplyr::mutate(train, id = factor(id))
    future_f <- dplyr::mutate(future, id = factor(id))
    fit_f    <- im_spec("tsb", id = "id") %>% fit(value ~ date + id, data = train_f)
    if (utils::packageVersion("parsnip") >= "1.7.0") {
        expect_warning(pred <- predict(fit_f, future_f)$.pred, "unseen")
        expect_true(all(is.na(pred[future$id == "unseen"])))
        expect_equal(pred[future$id == "a"], fcast$.value[fcast$id == "a"], tolerance = 1e-10)
    } else {
        expect_error(predict(fit_f, future_f))
    }
    xy_f <- parsnip::fit_xy(im_spec("tsb", id = "id"), x = train_f[, c("date", "id")], y = train_f$value)
    pred <- suppressWarnings(predict(xy_f, future_f)$.pred)
    expect_true(all(is.na(pred[future$id == "unseen"])))
})

test_that("new data for a single series warns only about rows on or before the last training date", {

    data  <- im_monthly(im_series$random)
    train <- data[1:60, ]
    test  <- data[61:72, ]

    for (engine in c("croston", "adida")) {
        model_fit <- im_fit(engine, train)
        expect_true(bridge_date_use(model_fit$fit)$constant, info = engine)
        forecast  <- im_bridge(model_fit)$models$model_1$forecast

        # Rows out of date order and gaps after the training data get the
        # same flat forecast, without a warning
        expect_no_warning(fcast <- fc_table(model_fit) %>% fc_forecast(new_data = test[c(12, 3, 7), ]))
        expect_equal(fcast$.value, rep(forecast, 3), info = engine)

        overlap <- dplyr::bind_rows(utils::tail(train, 2), utils::head(test, 2))
        expect_warning(
            fc_table(model_fit) %>% fc_forecast(new_data = overlap),
            "on or before the last training date"
        )
    }
})

test_that("id and date columns may have the names of state columns", {

    panel <- dplyr::bind_rows(
        dplyr::mutate(im_monthly(im_series$first), size = "S"),
        dplyr::mutate(im_monthly(im_series$leading), size = "M")
    ) %>%
        dplyr::rename(forecast = date)

    model_fit <- im_spec("croston", id = "size") %>% fit(value ~ forecast + size, data = panel)
    model     <- im_bridge(model_fit)$models$model_1
    expect_identical(
        names(model),
        c("size", "forecast", "n_obs", "n_demand", ".size", "interval", "since", ".forecast")
    )
    sizes <- vapply(
        list(im_series$first, im_series$leading),
        function(y) im_bridge(im_fit("croston", im_monthly(y)))$models$model_1$size,
        numeric(1)
    )
    expect_equal(model$.size, sizes)

    future <- tibble::tibble(forecast = as.Date("2030-01-01"), size = c("M", "S"))
    expect_equal(
        predict(model_fit, future)$.pred,
        c(im_croston(im_series$leading, 0.1)$mean[1], im_croston(im_series$first, 0.1)$mean[1]),
        tolerance = 1e-10
    )

    single <- dplyr::rename(im_monthly(im_series$first), forecast = date)
    model_fit <- im_spec("tsb") %>% fit(value ~ forecast, data = single)
    expect_equal(
        predict(model_fit, single[1:2, ])$.pred,
        rep(im_ref_tsb(im_series$first, 0.1, 0.1)$mean, 2),
        tolerance = 1e-10
    )
})

test_that("a missing id column aborts", {

    data <- im_monthly(im_series$first)
    expect_error(parsnip::fit_xy(im_spec("croston", id = "item"), x = data[, "date"], y = data$value), "item")

    model_fit <- parsnip::fit_xy(
        im_spec("croston", id = "item"),
        x = dplyr::mutate(data[, "date"], item = "a"),
        y = data$value
    )
    expect_error(intermittent_predict_impl(model_fit$fit, data[, "date"]), "item")
})


# ARGUMENTS ----

test_that("arguments that another engine uses abort on every fitting path", {

    data <- im_monthly(im_series$first)
    fit_path <- function(spec, path) {
        switch(path,
            fit    = fit(spec, value ~ date, data = data),
            fit_xy = parsnip::fit_xy(spec, x = data[, "date"], y = data$value),
            recipe_workflow = workflows::workflow() %>%
                workflows::add_model(spec) %>%
                workflows::add_recipe(recipes::recipe(value ~ date, data = data)) %>%
                fit(data)
        )
    }

    bad <- list(
        im_spec("croston", smooth_probability = 0.2),
        im_spec("sba", aggregation_period = 3),
        im_spec("tsb", aggregation_period = 3),
        im_spec("adida", smooth_probability = 0.2)
    )
    for (i in seq_along(bad)) {
        for (path in c("fit", "fit_xy", "recipe_workflow")) {
            expect_error(fit_path(bad[[i]], path), class = "fc_intermittent_args", info = paste(i, path))
        }
    }

    # A spec without an engine is checked as croston, the first engine
    expect_error(
        intermittent_check_spec(intermittent_reg(smooth_probability = 0.2)),
        class = "fc_intermittent_args"
    )
    expect_no_error(intermittent_check_spec(intermittent_reg(smooth_level = 0.2)))

    # Weights given as engine arguments of an engine that does not use them
    expect_error(
        fit_path(intermittent_reg() %>% parsnip::set_engine("croston", beta = 0.3), "fit"),
        class = "fc_intermittent_args"
    )
})

test_that("engine arguments that no engine uses warn once on every fitting path", {

    data <- im_monthly(im_series$random)
    fit_path <- function(spec, path) {
        switch(path,
            fit    = fit(spec, value ~ date, data = data),
            fit_xy = parsnip::fit_xy(spec, x = data[, "date"], y = data$value),
            recipe_workflow = workflows::workflow() %>%
                workflows::add_model(spec) %>%
                workflows::add_recipe(recipes::recipe(value ~ date, data = data)) %>%
                fit(data)
        )
    }

    for (engine in c("croston", "sba", "tsb", "adida")) {
        ref  <- im_bridge(im_fit(engine, data))$models$model_1$forecast
        spec <- intermittent_reg() %>% parsnip::set_engine(engine, alpah = 0.5)
        for (path in c("fit", "fit_xy", "recipe_workflow")) {
            info      <- paste(engine, path)
            warnings  <- list()
            model_fit <- withCallingHandlers(
                fit_path(spec, path),
                warning = function(w) {
                    warnings[[length(warnings) + 1]] <<- w
                    invokeRestart("muffleWarning")
                }
            )
            expect_length(warnings, 1)
            expect_s3_class(warnings[[1]], "fc_unused_engine_args")
            expect_match(conditionMessage(warnings[[1]]), "`alpah`", fixed = TRUE, info = info)
            expect_equal(im_bridge(model_fit)$models$model_1$forecast, ref, info = info)
        }
    }

    # Weights of another engine still abort, without the warning
    expect_no_warning(expect_error(
        fit_path(intermittent_reg() %>% parsnip::set_engine("croston", beta = 0.3, foo = 1), "fit"),
        class = "fc_intermittent_args"
    ))
})

test_that("weights and aggregation periods out of range abort", {

    data <- im_monthly(im_series$first)
    for (alpha in list(0, -0.1, 1.5, NA_real_, c(0.1, 0.2), "0.1")) {
        expect_error(im_fit("croston", data, smooth_level = !!alpha), class = "fc_intermittent_args", info = deparse(alpha))
    }
    for (beta in list(0, 2)) {
        expect_error(im_fit("tsb", data, smooth_probability = !!beta), class = "fc_intermittent_args")
    }
    for (m in list(0, 2.5, -1)) {
        expect_error(im_fit("adida", data, aggregation_period = !!m), class = "fc_intermittent_args")
    }

    # A weight of 1 is allowed: Croston's forecast is then the last size over
    # the last interval
    bridge <- im_bridge(im_fit("croston", data, smooth_level = 1))
    expect_equal(bridge$models$model_1$forecast, 1 / 3)
})

test_that("the fits describe their engine and weights", {

    data <- im_monthly(im_series$random)
    default_fit <- im_fit("croston", data)
    expect_identical(default_fit$fit$desc, "CROSTON [0.100]")

    expect_identical(im_bridge(im_fit("sba", data, smooth_level = 0.25))$desc, "SBA [0.250]")
    expect_identical(
        im_bridge(im_fit("tsb", data, smooth_level = 0.2, smooth_probability = 0.05))$desc,
        "TSB [0.200, 0.050]"
    )
    expect_identical(
        im_bridge(im_fit("adida", data, aggregation_period = 3))$desc,
        "ADIDA [3, 0.100]"
    )

    out <- utils::capture.output(print(im_bridge(default_fit)))
    expect_identical(out[1:2], c("CROSTON [0.100]", "---"))
    expect_true(any(grepl("interval", out)))

    spec_out <- utils::capture.output(print(intermittent_reg(smooth_level = 0.2) %>% parsnip::set_engine("tsb")))
    expect_identical(spec_out[1], "Intermittent Demand Model Specification (regression)")

    expect_message(parsnip::translate(intermittent_reg()), "croston")
})

test_that("update() changes the arguments and the engine arguments", {

    spec <- intermittent_reg(smooth_level = 0.1) %>% parsnip::set_engine("tsb")
    new  <- update(spec, smooth_level = 0.3, smooth_probability = 0.05)
    expect_equal(rlang::eval_tidy(new$args$smooth_level), 0.3)
    expect_equal(rlang::eval_tidy(new$args$smooth_probability), 0.05)
    expect_identical(new$engine, "tsb")

    params <- tibble::tibble(smooth_level = 0.2)
    expect_equal(rlang::eval_tidy(update(spec, parameters = params)$args$smooth_level), 0.2)

    fresh <- update(spec, smooth_probability = 0.2, fresh = TRUE)
    expect_null(rlang::eval_tidy(fresh$args$smooth_level))
})

test_that("the tuning parameters are registered for the engines that use them", {

    skip_if_not_installed("tune")

    tuned <- function(engine) tune::tunable(intermittent_reg() %>% parsnip::set_engine(engine))$name
    expect_setequal(setdiff(tuned("croston"), "id"), "smooth_level")
    expect_setequal(setdiff(tuned("sba"), "id"), "smooth_level")
    expect_setequal(setdiff(tuned("tsb"), "id"), c("smooth_level", "smooth_probability"))
    expect_setequal(setdiff(tuned("adida"), "id"), c("smooth_level", "aggregation_period"))

    params <- intermittent_reg(
        smooth_level = tune::tune(), smooth_probability = tune::tune()
    ) %>%
        parsnip::set_engine("tsb") %>%
        tune::extract_parameter_set_dials()
    expect_identical(params$id, c("smooth_level", "smooth_probability"))
    expect_equal(params$object[[2]]$range, list(lower = 0.001, upper = 0.999))

    params <- intermittent_reg(aggregation_period = tune::tune()) %>%
        parsnip::set_engine("adida") %>%
        tune::extract_parameter_set_dials()
    expect_equal(params$object[[1]]$range, list(lower = 1, upper = 12))
    grid <- dials::grid_regular(params, levels = 4)
    expect_true(is.integer(grid$aggregation_period))
    expect_equal(grid$aggregation_period, c(1, 4, 8, 12))

    exports <- getNamespaceExports("fcflow")
    args    <- parsnip::get_from_env("intermittent_reg_args")
    for (i in seq_len(nrow(args))) {
        if (args$parsnip[i] != "id") {
            expect_true(args$func[[i]]$fun %in% exports, info = args$parsnip[i])
        }
    }
})

test_that("the dials parameters have documented ranges", {

    expect_s3_class(smooth_probability(), "quant_param")
    expect_equal(smooth_probability()$range, list(lower = 0.001, upper = 0.999))
    expect_identical(aggregation_period()$type, "integer")
    expect_equal(aggregation_period(c(2, 6))$range, list(lower = 2, upper = 6))
})
