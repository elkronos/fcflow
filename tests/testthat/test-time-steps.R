# Shared time helpers (R/utils-time-step.R)
#
# The calendar logic that the baseline engines, the forecast code and later
# engines share: the time step of a date index, the horizon index of dates
# after a reference date, intermittency statistics and the time-ordered
# holdout split.

ts_days <- function(from, n) seq(as.Date(from), by = "day", length.out = n)
ts_wday <- function(d) as.POSIXlt(d)$wday  # 0 = Sunday

ts_business_days <- function(from, n) {
    d <- ts_days(from, ceiling(n * 7 / 5) + 7)
    d[!ts_wday(d) %in% c(0, 6)][seq_len(n)]
}


# HORIZON INDEX ----

test_that("time_horizon_index() counts calendar months after the reference", {
    train <- seq(as.Date("2020-01-01"), by = "month", length.out = 24)
    step  <- baseline_time_step(train)
    expect_identical(step$unit, "months")

    # In-sample positions end at 0 on the last training date
    expect_identical(time_horizon_index(train, step), -23:0)

    future <- seq(as.Date("2022-01-01"), by = "month", length.out = 6)
    expect_identical(time_horizon_index(future, step, ref = max(train)), 1:6)

    # Month ends step by calendar months too
    ends <- seq(as.Date("2020-02-01"), by = "month", length.out = 12) - 1
    expect_identical(time_horizon_index(ends, baseline_time_step(ends)), -11:0)
})

test_that("time_horizon_index() keeps date positions over a missing row", {
    train <- ts_days("2023-01-01", 30)[-c(10, 20)]
    step  <- baseline_time_step(train)
    expect_identical(step$unit, "secs")
    expect_identical(step$size, 86400)

    pos <- time_horizon_index(train, step)
    expect_identical(pos, (-29:0)[-c(10, 20)])

    # New dates are placed by their own date, in any row order
    future <- as.Date(c("2023-02-03", "2023-01-31", "2023-02-01"))
    expect_identical(time_horizon_index(future, step, ref = max(train)), c(4L, 1L, 2L))
})

test_that("time_horizon_index() follows row order on business days", {
    train <- ts_business_days("2023-01-02", 60)
    step  <- baseline_time_step(train, period = 5)
    expect_identical(step$unit, "rows")

    expect_identical(time_horizon_index(train, step), -59:0)

    # The Monday after the last Friday is the first step
    last   <- max(train)
    expect_identical(ts_wday(last), 5L)
    future <- ts_business_days(last + 3, 5)
    expect_identical(time_horizon_index(future, step, ref = last), 1:5)
})

test_that("time_horizon_index() applies each series' own rule in a panel", {
    daily    <- ts_days("2023-01-02", 60)
    business <- ts_business_days("2023-01-02", 60)
    idx      <- c(daily, business)
    id       <- rep(c("d", "b"), each = 60)

    step <- baseline_time_step(idx, group = id, period = 5)
    expect_identical(step$unit, "secs")
    expect_identical(step$rows_ids, "b")
    expect_true(time_step_uses_rows(step, "b"))
    expect_false(time_step_uses_rows(step, "d"))

    expect_identical(time_horizon_index(idx, step, group = id), c(-59:0, -59:0))

    # New rows of both series, interleaved, with one reference date per row
    new_idx <- c(max(daily) + 1:3, ts_business_days(max(business) + 3, 3))
    new_id  <- rep(c("d", "b"), each = 3)
    ord     <- c(1, 4, 2, 5, 3, 6)
    ref     <- c(d = max(daily), b = max(business))[new_id[ord]]
    expect_identical(
        time_horizon_index(new_idx[ord], step, ref = as.Date(unname(ref)), group = new_id[ord]),
        c(1L, 1L, 2L, 2L, 3L, 3L)
    )
})

test_that("time_horizon_index() gives NA for missing dates, references and series", {
    train <- seq(as.Date("2020-01-01"), by = "month", length.out = 12)
    step  <- baseline_time_step(train)

    idx <- c(train[1:3], NA)
    expect_identical(time_horizon_index(idx, step, ref = train[3]), c(-2L, -1L, 0L, NA))

    # An id without a reference date (not in the training data)
    expect_identical(
        time_horizon_index(train[1:2], step, ref = as.Date(c(NA, "2020-01-01")), group = c("x", "y")),
        c(NA, 1L)
    )

    # A series whose dates are all missing
    expect_identical(
        time_horizon_index(as.Date(c(NA, NA, "2020-03-01")), step, group = c("a", "a", "b")),
        c(NA, NA, 0L)
    )

    expect_identical(time_horizon_index(train[0], step, ref = train[1]), integer())
})


# ROW ORDER ----

test_that("rows missing at random never make a calendar of rows", {
    # Every third day missing: 9 rows span 13 days, more than 1.25 weeks,
    # but every weekday is used
    third <- ts_days("2024-01-01", 120)[-seq(3, 120, by = 3)]
    for (period in list(7, 1, NULL)) {
        expect_identical(baseline_time_step(third, period = period)$unit, "secs", info = format(period))
    }
    expect_false(snaive_gap_calendar(third, size = 86400, period = 7))

    # 30% of the days, of the weeks, and of the hours of three weeks
    set.seed(2)
    days  <- ts_days("2015-01-05", 300)
    weeks <- seq(as.Date("2015-01-05"), by = "week", length.out = 300)
    hours <- as.POSIXct("2024-03-04", tz = "UTC") + 3600 * (0:503)
    keep  <- function(n) sort(c(1, n, sample(2:(n - 1), round(0.7 * (n - 2)))))
    expect_identical(baseline_time_step(days[keep(300)], period = 7)$unit, "secs")
    expect_identical(baseline_time_step(weeks[keep(300)], period = 52)$unit, "secs")
    expect_identical(baseline_time_step(hours[keep(504)], period = 24)$unit, "secs")

    # 60% missing: the median spacing is two periods or more, and the step
    # is still one period (also for daily date-times across clock changes)
    set.seed(3)
    keep4  <- function(n) sort(c(1, n, sample(2:(n - 1), round(0.4 * (n - 2)))))
    hours5 <- as.POSIXct("2024-03-04", tz = "UTC") + 3600 * (0:839)
    months <- seq(as.Date("2000-01-01"), by = "month", length.out = 150)
    ny     <- seq(as.POSIXct("2024-01-01", tz = "America/New_York"), by = "day", length.out = 300)
    expect_identical(baseline_time_step(days[keep4(300)], period = 7), list(unit = "secs", size = 86400))
    expect_identical(baseline_time_step(weeks[keep4(300)], period = 52), list(unit = "secs", size = 604800))
    expect_identical(baseline_time_step(hours5[keep4(840)], period = 24), list(unit = "secs", size = 3600))
    expect_identical(baseline_time_step(months[keep4(150)], period = 12), list(unit = "months", size = 1))
    expect_identical(baseline_time_step(ny[keep4(300)], period = 7), list(unit = "secs", size = 86400))
})

test_that("a panel that mixes frequencies keeps the step of its coarser series", {
    q <- seq(as.Date("2010-01-01"), by = "quarter", length.out = 24)
    m <- seq(as.Date("2015-01-01"), by = "month", length.out = 36)
    y <- seq(as.Date("1980-01-01"), by = "year", length.out = 30)

    # Weekly series with a daily one: the daily spacings are no weeks
    # missing at random, so SNAIVE over 52 weeks repeats the year before
    wk   <- seq(as.Date("2020-01-05"), by = "week", length.out = 114)
    data <- tibble::tibble(
        id   = rep(c(paste0("w", 1:9), "d1"), each = 114),
        date = c(rep(wk, 9), ts_days("2022-01-01", 114))
    )
    data$value <- stats::ave(seq_along(data$id), data$id, FUN = seq_along)
    step <- baseline_time_step(data$date, group = data$id, period = 52)
    expect_identical(step[c("unit", "size")], list(unit = "secs", size = 604800))
    expect_identical(step$rows_ids, "d1")
    fit <- naive_reg(id = "id", seasonal_period = 52) %>%
        parsnip::set_engine("snaive") %>%
        fit(value ~ date + id, data = data)
    future <- tibble::tibble(id = "w1", date = max(wk) + 7 * (7:9))
    expect_equal(predict(fit, future)$.pred, c(69, 70, 71))

    # Quarterly series with two monthly ones
    step <- baseline_time_step(c(rep(q, 8), m, m), group = rep(c(paste0("q", 1:8), "m1", "m2"), c(rep(24, 8), 36, 36)), period = 4)
    expect_identical(step$unit, "secs")
    expect_setequal(step$rows_ids, c("m1", "m2"))

    # Yearly series with two quarterly ones: SNAIVE over 2 years repeats
    # the last two years
    data <- tibble::tibble(
        id   = rep(c(paste0("y", 1:8), "q1", "q2"), c(rep(30, 8), 24, 24)),
        date = c(rep(y, 8), q, q)
    )
    data$value <- stats::ave(seq_along(data$id), data$id, FUN = seq_along) %% 7 + 1
    fit <- expect_no_warning(
        naive_reg(id = "id", seasonal_period = 2) %>%
            parsnip::set_engine("snaive") %>%
            fit(value ~ date + id, data = data)
    )
    future <- tibble::tibble(id = "y1", date = seq(as.Date("2010-01-01"), by = "year", length.out = 4))
    expect_equal(predict(fit, future)$.pred, c(2, 3, 2, 3))
    expect_identical(sum(is.na(fit$fit$data$.fitted[data$id == "y1"])), 2L)

    # A panel of daily series that each lack rows at random still steps by
    # one day
    set.seed(6)
    days <- ts_days("2023-01-02", 200)
    keep <- lapply(1:5, function(i) sort(c(1, 200, sample(2:199, 80))))
    step <- baseline_time_step(
        do.call(c, lapply(keep, function(k) days[k])),
        group = rep(1:5, lengths(keep)), period = 7
    )
    expect_identical(step, list(unit = "secs", size = 86400))
})

test_that("a short series keeps the step of one day in a sparse daily panel", {
    # Three daily series that each lack 60% of their days at random, and a
    # new series with two or three dates: the series that step by one day
    # hold most spacings, so the panel keeps that step
    days <- ts_days("2023-01-02", 140)
    set.seed(1)
    keep  <- lapply(1:3, function(i) sort(c(1, 140, sample(2:139, 55))))
    base3 <- lapply(keep, function(k) days[k])
    for (new in list(as.Date(c("2023-05-10", "2023-05-13")), as.Date(c("2023-05-10", "2023-05-12", "2023-05-15")))) {
        parts <- c(base3, list(new))
        data  <- tibble::tibble(
            id   = rep(c("a", "b", "c", "new"), lengths(parts)),
            date = do.call(c, parts)
        )
        data$value <- ts_wday(data$date) * 10 + match(data$id, c("a", "b", "c", "new"))
        step <- baseline_time_step(data$date, group = data$id, period = 7)
        expect_identical(step[c("unit", "size")], list(unit = "secs", size = 86400))

        fit <- suppressWarnings(
            naive_reg(id = "id") %>%
                parsnip::set_engine("snaive") %>%
                fit(value ~ date + id, data = data)
        )
        expect_equal(fit$fit$extras$period, 7)
        future <- tibble::tibble(
            id   = rep(c("a", "b", "c"), each = 7),
            date = rep(vapply(base3, function(d) as.numeric(max(d)), numeric(1)), each = 7) + rep(1:7, 3)
        )
        future$date <- as.Date(future$date, origin = "1970-01-01")
        expect_equal(
            predict(fit, future)$.pred,
            ts_wday(future$date) * 10 + match(future$id, c("a", "b", "c"))
        )
    }
})

test_that("a series coarser than the step of its panel keeps row order", {
    # A monthly series in a daily panel: its gaps are neither closures nor
    # rows missing at random, so SNAIVE over 7 periods repeats its own last
    # seven months
    m    <- seq(as.Date("2015-01-01"), by = "month", length.out = 36)
    data <- tibble::tibble(
        id   = rep(c(paste0("d", 1:9), "m1"), c(rep(70, 9), 36)),
        date = c(rep(ts_days("2022-01-01", 70), 9), m)
    )
    data$value <- as.numeric(stats::ave(seq_along(data$id), data$id, FUN = seq_along))
    step <- baseline_time_step(data$date, group = data$id, period = 7)
    expect_identical(step[c("unit", "size")], list(unit = "secs", size = 86400))
    expect_identical(step$rows_ids, "m1")

    fit <- expect_no_warning(
        naive_reg(id = "id", seasonal_period = 7) %>%
            parsnip::set_engine("snaive") %>%
            fit(value ~ date + id, data = data)
    )
    future <- tibble::tibble(id = "m1", date = seq(as.Date("2018-01-01"), by = "month", length.out = 7))
    expect_equal(predict(fit, future)$.pred, 30:36)
    expect_identical(sum(is.na(fit$fit$data$.fitted[data$id == "m1"])), 7L)
})

test_that("a sparse series at uneven spacings keeps date positions in a daily panel", {
    # Sold every 2 to 4 days, never two days running: no step of its own
    # orders its rows, so SNAIVE places each date by its weekday
    sparse <- as.Date("2023-01-02") + cumsum(c(0, rep(c(2, 3, 4, 3, 2, 4), length.out = 45)))
    data   <- tibble::tibble(
        id   = rep(c("a", "b", "c", "s"), c(140, 140, 140, 46)),
        date = c(rep(ts_days("2023-01-02", 140), 3), sparse)
    )
    data$value <- ts_wday(data$date) * 10 + match(data$id, c("a", "b", "c", "s"))
    step <- baseline_time_step(data$date, group = data$id, period = 7)
    expect_identical(step, list(unit = "secs", size = 86400))

    # Its last week lacks some weekdays, which come from earlier weeks
    expect_warning(
        fit <- naive_reg(id = "id") %>%
            parsnip::set_engine("snaive") %>%
            fit(value ~ date + id, data = data),
        "last season"
    )
    future <- tibble::tibble(id = "s", date = max(sparse) + 1:14)
    expect_equal(predict(fit, future)$.pred, ts_wday(future$date) * 10 + 4)

    # A series every two days is regular on its own and keeps row order
    every2 <- seq(as.Date("2023-01-02"), by = "2 days", length.out = 70)
    step   <- baseline_time_step(
        c(rep(ts_days("2023-01-02", 140), 3), every2),
        group = rep(c("a", "b", "c", "s"), c(140, 140, 140, 70)), period = 7
    )
    expect_identical(step$rows_ids, "s")
})

test_that("time_base_spacing() keeps the median of calendars with uneven spacings", {
    day <- 86400
    # Mon/Wed/Fri, Tue/Thu, Mon/Thu and semi-monthly spacings are not whole
    # multiples of the smallest one
    expect_identical(time_base_spacing(rep(c(2, 2, 3), 10) * day), 2 * day)
    expect_identical(time_base_spacing(rep(c(2, 5), 10) * day), 3.5 * day)
    expect_identical(time_base_spacing(rep(c(3, 4), 10) * day), 3.5 * day)
    expect_identical(time_base_spacing(rep(c(14, 17, 14, 16, 13, 18), 4) * day), 15 * day)
    # One short spacing among many is no step
    expect_identical(time_base_spacing(c(3600, rep(day, 30))), day)
    # Spacings of 1 to 4 days, a fifth of them one day
    expect_identical(time_base_spacing(rep(c(1, 2, 2, 3, 4), 6) * day), day)
    expect_identical(time_base_spacing(numeric()), NA_real_)
})

test_that("calendars with closures in the week keep row order", {
    business <- ts_business_days("2023-01-02", 90)
    expect_identical(baseline_time_step(business, period = 5)$unit, "rows")
    # A few holidays do not change that
    expect_identical(baseline_time_step(business[-c(15, 40, 66)], period = 5)$unit, "rows")

    six_day <- ts_days("2023-01-02", 120)
    six_day <- six_day[ts_wday(six_day) != 0][1:90]
    expect_identical(baseline_time_step(six_day, period = 6)$unit, "rows")

    # 21 hourly bars every day of three weeks
    hours <- as.POSIXct("2023-03-06", tz = "UTC") + 3600 * (0:503)
    bars  <- hours[as.integer(format(hours, "%H")) %in% 2:22]
    expect_identical(baseline_time_step(bars, period = 21)$unit, "rows")

    # Mon/Wed/Fri: spacings off the grid of the median spacing
    mwf <- ts_days("2023-01-02", 200)
    mwf <- mwf[ts_wday(mwf) %in% c(1, 3, 5)][1:78]
    expect_identical(baseline_time_step(mwf, period = 3)$unit, "rows")

    # A single weekend does not show a closure
    expect_identical(baseline_time_step(business[1:8], period = 5)$unit, "secs")
})

test_that("time stamps with some jitter keep the calendar of their step", {
    # Hourly bars from 09:00 to 16:00 on 40 business days, and business days
    # at 16:00, each time stamp up to a second off
    d     <- ts_business_days("2024-03-04", 40)
    bars  <- as.POSIXct(paste(rep(format(d), each = 8), sprintf("%02d:00:00", 9:16)), tz = "UTC")
    close <- as.POSIXct(paste(format(d), "16:00:00"), tz = "UTC")
    set.seed(4)
    jitter <- function(x) x + round(stats::runif(length(x), -1, 1), 1)
    expect_identical(baseline_time_step(jitter(bars), period = 8)$unit, "rows")
    expect_identical(baseline_time_step(jitter(close), period = 5)$unit, "rows")

    # time_future_index() continues the sessions on the grid of the step
    expect_equal(
        time_future_index(jitter(bars), 3),
        as.POSIXct(paste("2024-04-29", c("09:00:00", "10:00:00", "11:00:00")), tz = "UTC")
    )

    # Exact time stamps, and daily dates that a clock change moves by an
    # hour of elapsed time, stay as they are
    expect_false(time_snap_grid(baseline_seconds(bars), 3600)$snapped)
    ny <- seq(as.POSIXct("2024-03-01 16:00", tz = "America/New_York"), by = "day", length.out = 30)
    expect_false(time_snap_grid(baseline_seconds(ny), 86400)$snapped)
    g <- time_snap_grid(baseline_seconds(close) + rep_len(c(0.4, -0.3, 0.2, 0), 40), 86400.1)
    expect_true(g$snapped)
    expect_identical(g$size, 86400)
    expect_equal(g$s, baseline_seconds(close))
})

test_that("time_week_closures() counts the steps skipped at closed and other positions", {
    business <- ts_business_days("2023-01-02", 90)
    s <- baseline_seconds(business)
    closures <- time_week_closures(s, 86400, "UTC")
    # Saturdays and Sundays, skipped in 17 weekends
    expect_setequal(closures$closed, c(0, 6) * 86400)
    expect_identical(closures$n_closed, 34L)
    expect_identical(closures$n_open, 0L)

    holidays <- time_week_closures(s[-c(15, 40, 66)], 86400, "UTC")
    expect_identical(holidays$n_closed, 34L)
    expect_identical(holidays$n_open, 3L)

    # No closure for steps that do not divide a week, or without gaps
    expect_null(time_week_closures(s, 2 * 86400, "UTC"))
    expect_null(time_week_closures(s, 7 * 86400, "UTC"))
    expect_null(time_week_closures(baseline_seconds(ts_days("2023-01-01", 30)), 86400, "UTC"))
})

test_that("time_week_pos() gives the weekday and time of day on the wall clock", {
    x <- as.POSIXct(c("2024-03-03 00:00:00", "2024-03-06 13:30:15", "1969-12-31 23:00:00"), tz = "UTC")
    expect_identical(time_week_pos(as.numeric(x), "UTC"), c(0, 3 * 86400 + 13 * 3600 + 1815, 3 * 86400 + 23 * 3600))
    # The same wall clock in New York, before and after the clock change
    ny <- as.POSIXct(c("2024-03-04 09:30:00", "2024-03-11 09:30:00"), tz = "America/New_York")
    expect_identical(time_week_pos(as.numeric(ny), "America/New_York"), rep(86400 + 9.5 * 3600, 2))
    expect_identical(time_gcd(c(2, 2, 3, 2)), 1)
    expect_identical(time_gcd(c(14, 21, 7)), 7)
    expect_identical(time_gcd(numeric()), NA_real_)
})


# INTERMITTENCY STATISTICS ----

test_that("intermittency_stats() follows Croston's intervals on one series", {
    y <- c(0, 0, 3, 0, 5, 0, 0, 0, 4, 0)
    s <- intermittency_stats(y)

    expect_named(s, c("n_obs", "n_demand", "zero_share", "adi", "cv2"))
    expect_identical(s$n_obs, 10L)
    expect_identical(s$n_demand, 3L)
    expect_equal(s$zero_share, 0.7)
    # Demands at positions 3, 5 and 9: intervals 3, 2 and 4
    expect_equal(s$adi, mean(diff(c(0, which(y != 0)))))
    expect_equal(s$adi, 3)
    # Sizes 3, 5 and 4: mean 4, sample variance 1
    expect_equal(s$cv2, stats::var(c(3, 5, 4)) / 4^2)
})

test_that("intermittency_stats() handles missing values and series without demand", {
    s <- intermittency_stats(
        value = c(NA, 2, 0, NA, 0, 0, 0, 7, NA, NA, 1, 1),
        group = c("a", "a", "a", "a", "b", "b", "b", "c", "d", "d", NA, NA)
    )
    expect_identical(s$group, c("a", "b", "c", "d", NA))
    expect_identical(s$n_obs, c(2L, 3L, 1L, 0L, 2L))
    expect_identical(s$n_demand, c(1L, 0L, 1L, 0L, 2L))
    expect_equal(s$zero_share, c(0.5, 1, 0, NA, 0))
    # Missing values are dropped before the positions are counted
    expect_equal(s$adi, c(1, NA, 1, NA, 1))
    expect_equal(s$cv2, c(NA, NA, NA, NA, 0))
})

test_that("intermittency_stats() orders each series by its dates", {
    set.seed(42)
    n_id  <- 30
    n     <- 40
    dates <- seq(as.Date("2022-01-01"), by = "week", length.out = n)
    data  <- tibble::tibble(
        id    = rep(sprintf("S%02d", seq_len(n_id)), each = n),
        date  = rep(dates, n_id),
        value = stats::rpois(n_id * n, 0.4) * stats::rpois(n_id * n, 5)
    )
    shuffled <- data[sample(nrow(data)), ]
    s <- intermittency_stats(shuffled$value, group = shuffled$id, idx = shuffled$date)
    s <- s[order(s$group), ]

    expected <- lapply(split(data$value, data$id), function(y) {
        nz <- y[y != 0]
        c(zero_share = mean(y == 0),
          adi = if (length(nz)) mean(diff(c(0, which(y != 0)))) else NA,
          cv2 = if (length(nz) > 1) stats::var(nz) / mean(nz)^2 else NA)
    })
    expected <- do.call(rbind, expected)
    expect_identical(s$group, rownames(expected))
    expect_equal(s$zero_share, unname(expected[, "zero_share"]))
    expect_equal(s$adi, unname(expected[, "adi"]))
    expect_equal(s$cv2, unname(expected[, "cv2"]))
})

test_that("intermittency_stats() is vectorized over many series", {
    skip_on_cran()
    set.seed(7)
    n_id  <- 10000
    n     <- 100
    value <- stats::rpois(n_id * n, 0.3)
    id    <- rep(seq_len(n_id), each = n)
    elapsed <- system.time(s <- intermittency_stats(value, group = id))[["elapsed"]]
    expect_identical(nrow(s), as.integer(n_id))
    expect_lt(elapsed, 2)
})


# TIME-ORDERED HOLDOUT SPLIT ----

test_that("time_holdout_split() holds out the last share of a single series", {
    idx <- seq(as.Date("2020-01-01"), by = "month", length.out = 50)
    s   <- time_holdout_split(idx, prop = 0.2)
    expect_identical(s$train, 1:40)
    expect_identical(s$holdout, 41:50)
    expect_identical(s$cutoff, idx[41])
    expect_null(s$no_train)

    # A share that is not a whole number of rows rounds the holdout up
    s <- time_holdout_split(idx[1:11], prop = 0.2)
    expect_identical(s$holdout, 9:11)

    # Row order does not matter; row numbers refer to the input
    set.seed(3)
    perm <- sample(50)
    s    <- time_holdout_split(idx[perm], prop = 0.2)
    expect_identical(sort(perm[s$holdout]), 41:50)
    expect_identical(s$holdout, sort(s$holdout))
})

test_that("time_holdout_split() uses one cutoff for every series of a panel", {
    dates <- as.Date("2021-01-04") + 7 * (0:29)
    panel <- tibble::tibble(id = rep(c("a", "b", "c"), each = 30), date = rep(dates, 3))
    set.seed(5)
    panel <- panel[sample(nrow(panel)), ]

    s <- time_holdout_split(panel$date, prop = 0.1, group = panel$id)
    expect_identical(s$cutoff, dates[28])
    expect_identical(length(s$holdout), 9L)
    expect_true(all(panel$date[s$holdout] >= dates[28]))
    expect_true(all(panel$date[s$train] < dates[28]))
    expect_identical(as.vector(table(panel$id[s$holdout])), c(3L, 3L, 3L))
    expect_identical(s$no_train, character())
    expect_identical(s$no_holdout, character())
    expect_identical(sort(c(s$train, s$holdout)), seq_len(nrow(panel)))
})

test_that("time_holdout_split() lists the series of a ragged panel left out of a part", {
    weekly <- function(id, from, n) {
        tibble::tibble(id = id, date = seq(as.Date(from), by = "week", length.out = n))
    }
    panel <- dplyr::bind_rows(
        weekly("long", "2021-01-03", 80),
        weekly("ends_early", "2021-01-03", 40),
        weekly("starts_late", "2022-06-26", 4)
    )
    s <- time_holdout_split(panel$date, prop = 0.1, group = panel$id)

    # 124 rows: the holdout starts at the 13th date from the end
    expect_identical(s$cutoff, sort(panel$date)[124 - 13 + 1])
    expect_true(all(panel$date[s$holdout] >= s$cutoff))
    expect_true(max(panel$date[s$train]) < s$cutoff)
    expect_identical(s$no_train, "starts_late")
    expect_identical(s$no_holdout, "ends_early")
})

test_that("time_holdout_split() splits mixed calendars at one date", {
    # Business days next to month-start and month-end series
    days <- seq(as.Date("2023-01-02"), by = "day", length.out = 200)
    bdays <- days[!as.POSIXlt(days)$wday %in% c(0, 6)][1:120]
    starts <- seq(as.Date("2023-01-01"), by = "month", length.out = 6)
    ends   <- seq(as.Date("2023-02-01"), by = "month", length.out = 6) - 1
    idx    <- c(bdays, starts, ends)
    id     <- rep(c("b", "s", "e"), c(120, 6, 6))

    s <- time_holdout_split(idx, prop = 0.25, group = id)
    cutoff <- sort(idx)[length(idx) - ceiling(0.25 * length(idx)) + 1]
    expect_identical(s$cutoff, cutoff)
    expect_identical(s$holdout, which(idx >= cutoff))
    expect_identical(s$train, which(idx < cutoff))

    # Date-times: intraday sessions split between two hours
    hours <- as.POSIXct("2023-03-06 09:00:00", tz = "UTC") + 3600 * (0:39)
    s <- time_holdout_split(hours, prop = 0.25)
    expect_identical(s$cutoff, hours[31])
    expect_s3_class(s$cutoff, "POSIXct")
})

test_that("time_holdout_split() keeps dates together and skips missing ones", {
    idx <- as.Date(c("2020-01-01", NA, "2020-01-02", "2020-01-03", "2020-01-03", "2020-01-03"))
    s   <- time_holdout_split(idx, prop = 0.2)
    expect_identical(s$holdout, 4:6)
    expect_identical(s$train, c(1L, 3L))

    # When the holdout would take every date, the training part keeps the first
    idx <- as.Date(c(rep("2020-01-01", 2), rep("2020-01-02", 8)))
    s   <- time_holdout_split(idx, prop = 0.9)
    expect_identical(s$train, 1:2)
    expect_identical(s$holdout, 3:10)

    expect_error(time_holdout_split(idx, prop = 1), "strictly between 0 and 1")
    expect_error(time_holdout_split(idx, prop = c(0.1, 0.2)), "single number")
    expect_error(time_holdout_split(rep(idx[1], 3), prop = 0.5), "two distinct dates")
    expect_error(time_holdout_split(idx, group = "a"), "one value per element")
})
