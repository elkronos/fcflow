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
    dates <- seq(as.Date("2021-01-04"), by = "week", length.out = 30)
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
