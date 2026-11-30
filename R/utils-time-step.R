# TIME STEPS ----
#
# Calendar logic shared by the baseline engines (naive_reg(), window_reg())
# and the forecast code: the time step of a date index, calendars that are
# regular in rows but not in calendar time, and dates as seconds.

#' Time step of a date index
#'
#' The step comes from the spacing of dates within each series of `group`
#' (never across series, whose dates can use different anchors such as month
#' starts and month ends). Monthly, quarterly and yearly data step by
#' calendar months (their length in days varies); other data by the median
#' spacing in seconds. Series whose dates are regular in rows but not in
#' calendar time (see `snaive_gap_calendar()`) place positions by the order
#' of their dates: the step is "rows" when every series does, and otherwise
#' `rows_ids` lists the ids of the series that do. The step is also "rows"
#' when no series has two dates to measure it from.
#'
#' @param idx A Date or POSIXct vector.
#' @param group Series of each element of `idx`, or `NULL` for one series.
#'   `NA` ids form one series.
#' @param period Seasonal period in steps, used to recognise gaps that recur
#'   in every season. `NULL` skips those checks.
#'
#' @return A list with `unit` ("months", "secs" or "rows") and `size` (months
#'   or seconds per step, 1 for "rows"), plus `rows_ids` when only some series
#'   use row order.
#' @noRd
baseline_time_step <- function(idx, group = NULL, period = NULL) {
    if (is.null(group)) {
        group <- rep(1L, length(idx))
    }
    keep  <- !is.na(idx)
    grp   <- match(group, unique(group))  # NA ids form one series
    parts <- lapply(split(idx[keep], grp[keep]), function(d) sort(unique(d)))
    parts <- parts[lengths(parts) >= 2]
    if (length(parts) == 0) {
        return(list(unit = "rows", size = 1))
    }
    dm <- unlist(lapply(parts, function(d) {
        lt <- as.POSIXlt(d)
        diff(lt$year * 12 + lt$mon)
    }))
    if (all(dm >= 1)) {
        size <- stats::median(dm)
        if (all(dm %% size == 0)) {
            return(list(unit = "months", size = size))
        }
    }
    ds   <- unlist(lapply(parts, function(d) diff(baseline_seconds(d))))
    size <- stats::median(ds)
    rows <- vapply(parts, snaive_gap_calendar, logical(1), size = size, period = period)
    if (all(rows)) {
        return(list(unit = "rows", size = 1))
    }
    step <- list(unit = "secs", size = size)
    if (any(rows)) {
        step$rows_ids <- unique(group)[as.integer(names(parts))[rows]]
    }
    step
}

#' Whether one series is regular in rows but not in calendar time
#'
#' TRUE when the sorted dates `d` of one series are regular in rows but not
#' in calendar time, so positions must follow row order:
#' - more than 10% of the spacings are not whole multiples of the step
#'   `size` (semi-monthly or dekadal data, whose spacings vary from 8 to 17
#'   days), or
#' - `period` consecutive rows span a median of more than 1.25 * `period`
#'   steps, because gaps recur in every season (weekends in business-day
#'   data, nights in intraday bars), or
#' - the series has at least 3 * `period` rows and rows `period` apart
#'   span the same number of steps more often than the date `period` steps
#'   before a date is present, because a smaller gap recurs in every season
#'   (Sundays in a 6-day week, 21 hourly bars a day).
#'
#' A series with no more than `period` rows uses row order when more than 10%
#' of its spacings exceed 1.5 steps. Occasional missing rows (for example
#' dropped by na.omit) keep date positions.
#'
#' @param d Sorted unique dates of one series.
#' @param size Step in seconds.
#' @param period Seasonal period in steps, or `NULL`.
#'
#' @return `TRUE` or `FALSE`.
#' @noRd
snaive_gap_calendar <- function(d, size, period = NULL) {
    s     <- baseline_seconds(d)
    n     <- length(s)
    ratio <- diff(s) / size
    if (mean(abs(ratio - round(ratio)) > 0.05) > 0.1) {
        return(TRUE)
    }
    period <- if (is.null(period)) 0L else as.integer(period)
    if (period >= 2 && n > period) {
        span <- (s[(period + 1):n] - s[seq_len(n - period)]) / size
        if (stats::median(span) > 1.25 * period) {
            return(TRUE)
        }
        # Gaps that recur in every cycle but cover less than a quarter of it
        # (a 6-day week, 21 hourly bars a day): rows `period` apart line up
        # (same span) more often than dates `period` steps apart exist.
        # Needs a few cycles, so a single long gap keeps date positions.
        if (n < 3 * period) {
            return(FALSE)
        }
        span    <- round(span)
        pos     <- round((s - s[1]) / size)
        by_row  <- max(tabulate(match(span, unique(span)))) / length(span)
        lagged  <- pos[pos >= period] - period
        by_date <- if (length(lagged) > 0) mean(lagged %in% pos) else 1
        return(by_row > by_date)
    }
    mean(ratio > 1.5) > 0.1
}

#' Dates as seconds
#'
#' @param x A Date or POSIXct vector.
#'
#' @return A numeric vector: seconds since 1970-01-01 (Dates count whole days
#'   of 86400 seconds).
#' @noRd
baseline_seconds <- function(x) {
    if (inherits(x, "Date")) as.numeric(x) * 86400 else as.numeric(x)
}

#' Whether a series places positions by row order
#'
#' @param step A time step from `baseline_time_step()`.
#' @param grp The id of one series (any value of the `group` given to
#'   `baseline_time_step()`).
#'
#' @return `TRUE` when the series `grp` places positions by the order of its
#'   dates (the step is "rows", or `grp` is in `step$rows_ids`), else `FALSE`.
#' @noRd
time_step_uses_rows <- function(step, grp) {
    identical(step$unit, "rows") || (!is.null(step$rows_ids) && isTRUE(grp %in% step$rows_ids))
}

#' Whole calendar steps between two dates
#'
#' Counts calendar months for a step in months and seconds otherwise. It
#' ignores row order: use `time_horizon_index()` for series placed by rows.
#'
#' @param idx,ref Date or POSIXct vectors of the same length, or `ref` of
#'   length one.
#' @param step A time step from `baseline_time_step()` with unit "months" or
#'   "secs".
#'
#' @return An integer vector: the number of whole steps from `ref` to `idx`,
#'   rounded (negative when `idx` is before `ref`), `NA` where a date is
#'   missing.
#' @noRd
baseline_step_offset <- function(idx, ref, step) {
    if (identical(step$unit, "months")) {
        a <- as.POSIXlt(idx)
        b <- as.POSIXlt(ref)
        delta <- (a$year * 12 + a$mon) - (b$year * 12 + b$mon)
    } else {
        delta <- baseline_seconds(idx) - baseline_seconds(ref)
    }
    as.integer(round(delta / step$size))
}

#' Horizon index: time steps after a reference date
#'
#' Places dates on the step grid of their series, for seasonal positions,
#' forecast horizons and drift slopes. A series on a calendar step counts
#' whole steps from its reference date (see `baseline_step_offset()`), so a
#' missing row does not shift later positions. A series placed by row order
#' (business days, 6-day weeks, intraday sessions, semi-monthly and dekadal
#' data; see `time_step_uses_rows()`) counts its distinct dates in order
#' instead and ignores `ref`.
#'
#' @param idx A Date or POSIXct vector.
#' @param step A time step from `baseline_time_step()`.
#' @param ref The reference date (usually the last training date): one value,
#'   or one per element of `idx`. `NULL` uses the last date of each series in
#'   `idx`.
#' @param group Series of each element of `idx`, or `NULL` for one series.
#'   `NA` ids form one series.
#' @param fit `TRUE` when `idx` holds the training dates that end at `ref`:
#'   row order then gives the last date 0 and counts earlier dates back from
#'   it. `FALSE` when `idx` holds new dates that follow `ref`: row order then
#'   gives the first date 1. Defaults to `TRUE` when `ref` is `NULL`.
#'
#' @return An integer vector as long as `idx`: 1 for the first step after
#'   `ref`, 0 for `ref` itself, negative values before it, and `NA` for a
#'   missing date, a missing `ref`, or a series whose dates are all missing.
#' @noRd
time_horizon_index <- function(idx, step, ref = NULL, group = NULL, fit = is.null(ref)) {
    n <- length(idx)
    if (is.null(group)) {
        group <- rep(1L, n)
    }
    if (!is.null(ref) && length(ref) == 1L) {
        ref <- rep(ref, n)
    }
    grp <- match(group, unique(group))  # NA ids form one series
    out <- rep(NA_integer_, n)
    for (rows in split(seq_len(n), grp)) {
        d <- idx[rows]
        if (all(is.na(d))) next
        if (time_step_uses_rows(step, group[rows[1]])) {
            rank <- dplyr::dense_rank(d)
            if (fit) {
                rank <- rank - dplyr::n_distinct(d, na.rm = TRUE)
            }
            out[rows] <- rank
        } else {
            r <- if (is.null(ref)) max(d, na.rm = TRUE) else ref[rows]
            out[rows] <- baseline_step_offset(d, r, step)
        }
    }
    out
}


# INTERMITTENCY ----

#' Intermittency statistics per series
#'
#' Statistics of intermittent demand (Syntetos and Boylan, 2005) for one
#' series or for each series of a panel, computed for all series at once.
#' Missing values are dropped first. Any value other than zero counts as a
#' demand. The intervals between demands follow Croston (1972): the first
#' interval runs from the start of the series to the first demand, so the
#' average inter-demand interval (ADI) is the position of the last demand
#' divided by the number of demands, and zeros after the last demand do not
#' count.
#'
#' @param value A numeric vector.
#' @param group Series of each element of `value`, or `NULL` for one series.
#'   `NA` ids form one series.
#' @param idx Optional dates (or any sortable values) that order the rows of
#'   each series. `NULL` keeps the order of `value`.
#'
#' @return A tibble with one row per series, in order of first appearance in
#'   `group` (with a `group` column holding the ids when `group` is given):
#'   `n_obs` (non-missing values), `n_demand` (values other than zero),
#'   `zero_share` (share of zeros among the non-missing values), `adi` (average
#'   inter-demand interval, `NA` without demand) and `cv2` (squared
#'   coefficient of variation of the demand sizes: sample variance over the
#'   squared mean, `NA` with fewer than two demands).
#' @noRd
intermittency_stats <- function(value, group = NULL, idx = NULL) {
    value   <- as.numeric(value)
    grouped <- !is.null(group)
    if (!grouped) {
        group <- rep(1L, length(value))
    }
    keys <- unique(group)
    k    <- length(keys)
    g    <- match(group, keys)  # NA ids form one series

    # Rows of each series together, in date order within a series
    ord <- if (is.null(idx)) order(g) else order(g, idx)
    v   <- value[ord]
    g   <- g[ord]
    ok  <- !is.na(v)
    v   <- v[ok]
    g   <- g[ok]

    n_obs  <- tabulate(g, nbins = k)
    pos    <- sequence(n_obs)  # position within the series
    demand <- v != 0
    n_dem  <- tabulate(g[demand], nbins = k)

    # Position of the last demand of each series (later rows overwrite)
    last_dem <- rep(0, k)
    last_dem[g[demand]] <- pos[demand]

    # Mean and sample variance of the demand sizes
    size_sum  <- rep(0, k)
    size_sum[sort(unique(g[demand]))] <- rowsum(v[demand], g[demand], reorder = TRUE)[, 1]
    size_mean <- size_sum / n_dem
    dev2      <- rep(0, k)
    if (any(demand)) {
        dev2[sort(unique(g[demand]))] <- rowsum(
            (v[demand] - size_mean[g[demand]])^2, g[demand], reorder = TRUE
        )[, 1]
    }

    out <- tibble::tibble(
        n_obs      = n_obs,
        n_demand   = n_dem,
        zero_share = ifelse(n_obs > 0, (n_obs - n_dem) / n_obs, NA_real_),
        adi        = ifelse(n_dem > 0, last_dem / n_dem, NA_real_),
        cv2        = ifelse(n_dem > 1, (dev2 / (n_dem - 1)) / size_mean^2, NA_real_)
    )
    if (grouped) {
        out <- tibble::add_column(out, group = keys, .before = 1)
    }
    out
}


# HOLDOUT SPLIT ----

#' Time-ordered holdout split
#'
#' Splits rows into a training part and a later holdout part at one cutoff
#' date for all series, so no holdout row is older than a training row of any
#' series. The holdout takes the last `prop` share of the rows by date: with
#' `k = ceiling(prop * n)` for `n` rows with a date, it starts at the date of
#' the `k`-th row from the end in date order (or at the second date, when
#' that row falls on the first date). Rows on the same date always go to the
#' same part, so the holdout can hold more or fewer than `k` rows. In a ragged
#' panel a series that ends before the cutoff has no holdout rows and one
#' that starts on or after it has no training rows; both are listed. Rows
#' with a missing date are in neither part.
#'
#' @param idx Dates of the rows (Date, POSIXct, or any vector that sorts).
#' @param prop Share of the rows to hold out, strictly between 0 and 1.
#' @param group Series of each row, or `NULL`. Only used to list the series
#'   left without training or holdout rows.
#'
#' @return A list with `train` and `holdout` (increasing row numbers),
#'   `cutoff` (the first holdout date, of the class of `idx`), and when
#'   `group` is given, `no_train` and `no_holdout` (the ids of the series
#'   with no row in that part, in order of first appearance).
#' @noRd
time_holdout_split <- function(idx, prop = 0.2, group = NULL) {
    valid_prop <- is.numeric(prop) && length(prop) == 1 && !is.na(prop) && prop > 0 && prop < 1
    if (!valid_prop) {
        cli::cli_abort("{.arg prop} must be a single number strictly between 0 and 1.")
    }
    if (!is.null(group) && length(group) != length(idx)) {
        cli::cli_abort("{.arg group} must have one value per element of {.arg idx}.")
    }

    rows <- which(!is.na(idx))
    n    <- length(rows)
    if (length(unique(idx[rows])) < 2) {
        cli::cli_abort("A holdout split needs at least two distinct dates.")
    }

    k      <- ceiling(prop * n)
    sorted <- sort(idx[rows])
    cutoff <- sorted[n - k + 1]
    if (cutoff == sorted[1]) {
        # The training part would be empty: hold out from the second date on
        cutoff <- sorted[sorted > sorted[1]][1]
    }

    out <- list(
        train   = rows[idx[rows] < cutoff],
        holdout = rows[idx[rows] >= cutoff],
        cutoff  = cutoff
    )
    if (!is.null(group)) {
        ids <- unique(group)
        out$no_train   <- ids[!ids %in% group[out$train]]
        out$no_holdout <- ids[!ids %in% group[out$holdout]]
    }
    out
}
