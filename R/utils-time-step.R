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
#' spacing in seconds. Rows missing at random raise the median above the
#' step, so the step is the spacing of one period when the spacings show it
#' and the series whose own step it is hold at least half of the spacings
#' (see `time_panel_base()`).
#' Series whose dates are regular in rows but
#' not in calendar time (see `snaive_gap_calendar()`) place positions by the
#' order of their dates: the step is "rows" when every series does, and
#' otherwise `rows_ids` lists the ids of the series that do. The step is also
#' "rows" when no series has two dates to measure it from.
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
    g <- rep(seq_along(parts), lengths(parts) - 1L)  # series of each spacing
    if (all(dm >= 1)) {
        size <- stats::median(dm)
        if (all(dm %% size == 0)) {
            return(list(unit = "months", size = size))
        }
        # Months missing at random raise the median above the step
        base <- time_panel_base(dm, g)
        if (base < size && all(dm %% base == 0)) {
            return(list(unit = "months", size = base))
        }
    }
    ds   <- unlist(lapply(parts, function(d) diff(baseline_seconds(d))))
    size <- time_panel_base(ds, g)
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

#' Step of a set of spacings
#'
#' The median spacing, or the spacing of one period when rows missing at
#' random raise the median above it (a daily series with more than half of
#' its days missing has a median spacing of two days or more). The spacing
#' of one period is the median of the spacings under 1.5 times the smallest
#' one (so a day of 23 or 25 hours at a clock change counts as a day). It
#' is the step when the median spacing is at least 1.5 times it, every
#' spacing is within 5% of a whole multiple of it, and at least one in ten
#' spacings is one period. Calendars whose spacings are not whole multiples
#' of their smallest one (Mon/Wed/Fri, Tue/Thu, semi-monthly) keep the
#' median.
#'
#' @param ds Spacings (positive), in seconds or calendar months.
#' @return The step.
#' @noRd
time_base_spacing <- function(ds) {
    if (length(ds) == 0) {
        return(NA_real_)
    }
    time_base_spacings(ds, rep(1L, length(ds)), 1L, stats::median(ds))
}

#' Step of the spacings of a panel
#'
#' `time_base_spacing()` of the spacings of all series together, when the
#' series whose own step (within 5%) is the spacing of one period that it
#' finds hold at least half of the spacings, and the median spacing
#' otherwise. In a panel that mixes frequencies (a few daily series with
#' weekly ones, quarterly and yearly ones) the spacings of a finer series
#' are no periods of the coarser ones missing at random. A series with
#' too few dates to show a step of its own does not change the step of a
#' panel of daily series that lack rows at random. A single series gives
#' `time_base_spacing()`.
#'
#' @param ds Spacings of all series (positive), in seconds or calendar
#'   months.
#' @param g Series of each spacing (1 to k).
#' @return The step.
#' @noRd
time_panel_base <- function(ds, g) {
    size <- stats::median(ds)
    base <- time_base_spacing(ds)
    if (is.na(base) || base >= size) {
        return(base)
    }
    k     <- max(g)
    own   <- time_base_spacings(ds, g, k, drift_group_median(ds, g, k))
    agree <- abs(own / base - 1) <= 0.05
    # The series whose own step it is must hold at least half of the
    # spacings: a short series (a new product with two or three dates)
    # shows no step of its own
    if (sum(tabulate(g, nbins = k)[agree]) >= length(ds) / 2) base else size
}

#' Step of the spacings of each series
#'
#' `time_base_spacing()` for the spacings `ds` of the series `g` (1 to `k`)
#' at once, given the median spacing `size` of each series.
#'
#' @return `size`, with the spacing of one period for each series whose
#'   spacings show rows missing at random.
#' @noRd
time_base_spacings <- function(ds, g, k, size) {
    if (length(ds) == 0) {
        return(size)
    }
    o     <- order(g, ds)
    first <- o[!duplicated(g[o])]
    lo    <- rep(NA_real_, k)
    lo[g[first]] <- ds[first]
    near  <- ds < 1.5 * lo[g]
    base  <- drift_group_median(ds[near], g[near], k)
    r     <- ds / base[g]
    n_off <- tabulate(g[abs(r - round(r)) > 0.05], nbins = k)
    n_one <- tabulate(g[round(r) == 1], nbins = k)
    use   <- !is.na(base) & base > 0 & size >= 1.5 * base & n_off == 0 &
        n_one >= 0.1 * tabulate(g, nbins = k)
    size[use] <- base[use]
    size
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
#' of its spacings exceed 1.5 steps.
#'
#' A series of a panel with no two dates one step apart uses row order when
#' one of these rules holds and it is regular on its own: its spacings are
#' whole multiples of its smallest spacing (within 5%), or whole multiples
#' of its smallest number of calendar months (a monthly series, or one
#' every two days, in a daily panel). Its gaps then need no closures.
#'
#' The last three rules also need gaps that come from closures in the week
#' (see `time_week_closures()`): positions in the week that the dates never
#' use and that gaps of at most a week skip at least twice must account for
#' at least half of the steps that those gaps skip. Rows missing at random
#' (for example dropped by na.omit) skip positions that other weeks use, so
#' they keep date positions, and so do steps that do not divide a week
#' (weekly data, for one). In a series of a few weeks, or one that lacks
#' most of its steps, a position can be missed in every week by chance and
#' look closed: series of at least four weeks that lack up to about 60% of
#' their steps keep date positions. Time stamps with some jitter
#' are put on the grid of their step first (see `time_snap_grid()`).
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
    recurring <- if (period >= 2 && n > period) {
        span <- (s[(period + 1):n] - s[seq_len(n - period)]) / size
        if (stats::median(span) > 1.25 * period) {
            TRUE
        } else if (n < 3 * period) {
            # The rule below needs a few cycles, so a single long gap keeps
            # date positions
            FALSE
        } else {
            # Gaps that recur in every cycle but cover less than a quarter
            # of it (a 6-day week, 21 hourly bars a day): rows `period`
            # apart line up (same span) more often than dates `period` steps
            # apart exist
            span    <- round(span)
            pos     <- round((s - s[1]) / size)
            by_row  <- max(tabulate(match(span, unique(span)))) / length(span)
            lagged  <- pos[pos >= period] - period
            by_date <- if (length(lagged) > 0) mean(lagged %in% pos) else 1
            by_row > by_date
        }
    } else {
        mean(ratio > 1.5) > 0.1
    }
    if (!recurring) {
        return(FALSE)
    }
    # A series without two dates one step apart that is regular on its own
    # (a monthly series, or one every two days, in a daily panel): its gaps
    # are neither closures nor rows missing at random. Its spacings are
    # whole multiples of its smallest one, or whole calendar months. One
    # sold every 2 to 4 days has no such step and keeps date positions
    # unless its gaps are closures.
    if (all(round(ratio) >= 2)) {
        sp <- diff(s) / min(diff(s))
        lt <- as.POSIXlt(d)
        dm <- diff(lt$year * 12 + lt$mon)
        if (all(abs(sp - round(sp)) <= 0.05) || (all(dm >= 1) && all(dm %% min(dm) == 0))) {
            return(TRUE)
        }
    }
    # The gaps must come from closures in the week (weekends, nights,
    # Sundays), not from rows missing at random. Time stamps with some
    # jitter go on the grid of their step first.
    tz <- if (inherits(d, "Date")) "UTC" else (attr(d, "tzone") %||% "")[1]
    g  <- time_snap_grid(s, size, tz)
    closures <- time_week_closures(g$s, g$size, tz)
    !is.null(closures) && closures$n_closed > 0 && closures$n_closed >= closures$n_open
}

#' Closures in the week
#'
#' Positions in the week (weekday and time of day on the wall clock) that
#' the dates never use and that gaps of at most a week skip at least twice:
#' weekends in business-day data, nights in intraday sessions, Sundays in a
#' 6-day week.
#'
#' @param s Sorted unique dates in seconds.
#' @param size The step in seconds.
#' @param tz Time zone of the wall clock ("UTC" for dates).
#'
#' @return `NULL` when the step does not divide a week (or is a week or
#'   more) or no gap of at most a week skips a step. Otherwise a list with
#'   `closed` (the closed positions, as `time_week_pos()` gives them), and
#'   `n_closed` and `n_open`: the number of steps that gaps of at most a
#'   week skip at a closed position and at another position.
#' @noRd
time_week_closures <- function(s, size, tz) {
    week     <- 7 * 86400
    per_week <- week / size
    if (size >= week || abs(per_week - round(per_week)) > 1e-8) {
        return(NULL)
    }
    ds   <- diff(s)
    jump <- round(ds / size)
    gap  <- which(jump >= 2 & ds <= week)
    if (length(gap) == 0) {
        return(NULL)
    }
    skipped <- rep(s[gap], jump[gap] - 1) + size * sequence(jump[gap] - 1)
    pos     <- time_week_pos(skipped, tz)
    at      <- unique(pos)
    closed  <- at[tabulate(match(pos, at), length(at)) >= 2]
    closed  <- closed[!closed %in% time_week_pos(s, tz)]
    shut    <- pos %in% closed
    list(closed = closed, n_closed = sum(shut), n_open = sum(!shut))
}

#' Position in the week on the wall clock
#'
#' @param x Seconds since 1970-01-01 UTC.
#' @param tz A time zone ("UTC" for dates).
#' @return Seconds from the start of the week (Sunday 00:00) on the wall
#'   clock of `tz`, rounded to whole seconds.
#' @noRd
time_week_pos <- function(x, tz) {
    if (identical(tz, "UTC") || identical(tz, "GMT")) {
        # 1970-01-01 was a Thursday
        return((round(x) + 4 * 86400) %% (7 * 86400))
    }
    lt <- time_parts(x, tz)
    lt$wday * 86400 + lt$hour * 3600 + lt$min * 60 + round(lt$sec)
}

#' Median steps under a day, snapped to a whole divisor of the day
#'
#' The median spacing of time stamps with some jitter misses the step a
#' little (59.99 seconds for 1 minute), and grid positions counted from such
#' a step drift by that error at every step. A step under a day within 0.5%
#' of a whole number of seconds that divides the day is that number. Exact
#' steps such as 101 seconds or 25 minutes are not near one and stay.
#' Shared by `fc_check_data()` and `time_snap_grid()`.
#'
#' @param size Steps in seconds.
#' @return `size`, with each step under a day near a divisor of the day
#'   replaced by that divisor.
#' @noRd
time_snap_day <- function(size) {
    day <- 86400
    sub <- which(size < day)
    if (length(sub) == 0) {
        return(size)
    }
    s1   <- round(size[sub])
    s2   <- day / round(day / size[sub])
    cand <- ifelse(s1 >= 1 & day %% s1 == 0, s1,
                   ifelse(abs(s2 - round(s2)) < 1e-9, round(s2), NA))
    hit  <- !is.na(cand) & abs(size[sub] / cand - 1) < 0.005
    size[sub[hit]] <- cand[hit]
    size
}

#' Dates on the grid of their step
#'
#' Time stamps with some jitter (bars a second off the hour) have a median
#' spacing a little off the step, and positions in the week that never
#' repeat exactly, so no position looks closed. The step is snapped to a
#' divisor of the day (`time_snap_day()`), or to a whole number of days
#' when it is within 0.5% of one, and each date to its nearest step on a
#' grid through the first date. The offsets from that grid are measured on
#' the wall clock of `tz`, so a clock change moves no date off the grid
#' (45-minute bars would be 15 minutes off a grid of elapsed time after a
#' change of an hour), and dates keep the hour of elapsed time that a
#' change gives them. Whole half hours off the grid are kept too. The rest
#' of each offset is jitter: the grid is moved by its median (and rounded
#' to a whole second for a step of whole seconds), and the jitter is
#' removed. Dates without jitter are left as they are.
#'
#' @param s Sorted unique dates in seconds.
#' @param size The step in seconds (the median spacing).
#' @param tz Time zone of the wall clock ("UTC" for dates).
#' @return A list with `s` (the dates on the grid, plus their clock
#'   changes), `size` (the step), `anchor` (a date of the grid) and
#'   `snapped` (`FALSE` when the dates and the step are returned as they
#'   were).
#' @noRd
time_snap_grid <- function(s, size, tz = "UTC") {
    snap <- time_snap_day(size)
    days <- snap / 86400
    if (days >= 1 && abs(days - round(days)) < 0.005 * days) {
        snap <- 86400 * round(days)
    }
    # Offsets on the wall clock, where a clock change moves no date off the
    # grid, whatever the step (45-minute bars are 15 minutes off a grid of
    # elapsed time after a change of an hour)
    w     <- if (tz %in% c("UTC", "GMT")) s else time_wall_seconds(s, tz)
    k     <- round((w - w[1]) / snap)
    off   <- w - w[1] - snap * k
    clock <- 1800 * round(off / 1800)
    jit   <- off - clock
    if (snap == size && all(abs(jit) < 1e-6)) {
        return(list(s = s, size = size, anchor = s[1], snapped = FALSE))
    }
    anchor <- s[1] + stats::median(jit)
    if (snap >= 1 && snap == round(snap)) {
        anchor <- round(anchor)
    }
    list(s = s - jit + (anchor - s[1]), size = snap, anchor = anchor, snapped = TRUE)
}

#' Greatest common divisor of whole numbers
#'
#' @param x Positive whole numbers.
#' @return Their greatest common divisor, or `NA` when `x` is empty.
#' @noRd
time_gcd <- function(x) {
    x <- unique(x)
    if (length(x) == 0) {
        return(NA_real_)
    }
    Reduce(function(a, b) {
        while (b > 0) {
            r <- a %% b
            a <- b
            b <- r
        }
        a
    }, x)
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


# FUTURE DATES ----

#' Future dates that continue an irregular calendar
#'
#' Extends a date index by `h` dates when its calendar is one that
#' `timetk::future_frame()` cannot continue:
#' - fixed days of the month, several per month (semi-monthly data on the 1st
#'   and 15th, dekadal data on the 1st, 11th and 21st, or a day and the month
#'   end): the dates continue those days. Needs two whole months between the
#'   first and the last month of the dates, each with the same days.
#' - a step of less than a week with gaps that recur every week (business
#'   days, a 6-day week, intraday sessions): the dates continue the step and
#'   skip each position in the week (weekday and time of day) that the dates
#'   never use and that gaps of at most a week skip at least twice (see
#'   `time_week_closures()`), when those positions account for at least
#'   half of the steps that such gaps skip. The step is the median spacing,
#'   or one day for dates whole days apart at uneven spacings of less than
#'   a week (Mon/Wed/Fri, Tue/Thu; see `future_uneven_days()`). Weekly data
#'   keep the week, also with dates moved to another weekday.
#'
#' @param idx A Date or POSIXct vector; the future starts after its last date.
#' @param h The number of future dates, a whole number.
#' @param history More dates of the same series (Date or POSIXct like `idx`),
#'   used only to learn the calendar, for example the actual data next to the
#'   calibration data of a forecast. `NULL` uses `idx` alone.
#'
#' @return A vector of `h` dates of the class (and time zone) of `idx`, or
#'   `NULL` when the calendar is regular (a calendar step in months, days or
#'   seconds without recurring gaps), when `h` is not a whole number, or when
#'   the dates show no pattern; callers then use `timetk::future_frame()`.
#' @noRd
time_future_index <- function(idx, h, history = NULL) {
    is_date <- inherits(idx, "Date")
    if (!is_date && !inherits(idx, "POSIXct")) {
        return(NULL)
    }
    if (!(is.numeric(h) && length(h) == 1 && is.finite(h) && h >= 1 && h == round(h))) {
        return(NULL)
    }
    idx <- idx[!is.na(idx)]
    if (length(idx) == 0) {
        return(NULL)
    }
    tz <- if (is_date) "UTC" else (attr(idx, "tzone") %||% "")[1]

    d <- idx
    if (!is.null(history) && inherits(history, if (is_date) "Date" else "POSIXct")) {
        if (!is_date) attr(history, "tzone") <- attr(idx, "tzone")
        d <- c(d, history[!is.na(history)])
    }
    s <- sort(unique(baseline_seconds(d)))
    if (length(s) < 3) {
        return(NULL)
    }
    last  <- max(baseline_seconds(idx))
    ds    <- diff(s)
    size  <- stats::median(ds)
    ratio <- ds / size
    # One step between all dates: a regular calendar, with no closure to
    # skip and no days of the month to continue
    if (all(abs(ratio - 1) <= 0.05)) {
        return(NULL)
    }
    off_grid <- abs(ratio - round(ratio)) > 0.05

    future <- if (mean(off_grid) > 0.1) {
        future_days_of_month(s, last, h, tz)
    } else {
        future_weekly_gaps(s, last, h, size, tz)
    }
    # Whole days at uneven spacings (Mon/Wed/Fri, Tue/Thu): the median
    # spacing is no step of such a calendar, but the greatest common divisor
    # of the spacings of at most a week (one day) is. Data with one date a
    # week keep the week as their step, also when holidays move some dates
    # to another weekday. Days are counted on the wall clock, so that dates
    # at midnight stay whole days apart across a clock change. Time stamps
    # with some jitter (spacings within 0.01 day, about 14 minutes, of whole
    # days, and at least a day) go on a grid of whole days first, and so
    # does the last date (one of them). Bars a few minutes apart are no
    # whole days apart.
    if (is.null(future) && size < 7 * 86400) {
        days <- if (tz %in% c("UTC", "GMT")) ds / 86400 else diff(time_wall_seconds(s, tz)) / 86400
        if (all(round(days) >= 1) && all(abs(days - round(days)) < 0.01)) {
            g      <- time_snap_grid(s, 86400, tz)
            future <- future_uneven_days(g$s, g$s[which.min(abs(s - last))], h, size, tz)
        }
    }
    if (is.null(future)) {
        return(NULL)
    }
    if (is_date) {
        as.Date(round(future / 86400), origin = "1970-01-01")
    } else {
        .POSIXct(future, tz = attr(idx, "tzone"))
    }
}

#' Future dates of weekly data whose last date was moved
#'
#' `timetk::future_frame()` steps 7 days from the last date, so weekly data
#' whose last date a holiday moved to another weekday would continue on
#' that weekday. When the dates are whole days apart with a median of 7
#' days and the last date falls on a weekday used in fewer than half of the
#' weeks, with at most one in ten dates on such weekdays (the rule of
#' `future_uneven_days()`), the future continues the week from the date on
#' the weekday used in most weeks that is nearest to the last date (at
#' most three days away). Dates in a time zone with clock changes are
#' compared on the wall clock.
#'
#' @inheritParams time_future_index
#' @return A vector of `h` dates of the class (and time zone) of `idx`, or
#'   `NULL` for any other data, when the last date is on a usual weekday,
#'   or when `h` is not a whole number.
#' @noRd
time_future_weeks <- function(idx, h, history = NULL) {
    is_date <- inherits(idx, "Date")
    if (!is_date && !inherits(idx, "POSIXct")) {
        return(NULL)
    }
    if (!(is.numeric(h) && length(h) == 1 && is.finite(h) && h >= 1 && h == round(h))) {
        return(NULL)
    }
    idx <- idx[!is.na(idx)]
    if (length(idx) == 0) {
        return(NULL)
    }
    tz <- if (is_date) "UTC" else (attr(idx, "tzone") %||% "")[1]

    d <- idx
    if (!is.null(history) && inherits(history, if (is_date) "Date" else "POSIXct")) {
        d <- c(baseline_seconds(d), baseline_seconds(history[!is.na(history)]))
    }
    s <- sort(unique(baseline_seconds(d)))
    if (length(s) < 3) {
        return(NULL)
    }
    local <- !tz %in% c("UTC", "GMT")
    wall  <- if (local) time_wall_seconds(s, tz) else s
    last  <- max(baseline_seconds(idx))
    last  <- if (local) time_wall_seconds(last, tz) else last
    days  <- diff(wall) / 86400
    if (any(abs(days - round(days)) > 1e-8) || abs(stats::median(days) - 7) > 1e-8) {
        return(NULL)
    }

    week   <- 7 * 86400
    used   <- time_week_pos(wall, "UTC")
    n_week <- diff(range(round((wall - used) / week))) + 1
    at     <- unique(used)
    n_at   <- tabulate(match(used, at), length(at))
    rare   <- at[n_at < n_week / 2]
    if (!time_week_pos(last, "UTC") %in% rare || sum(used %in% rare) > 0.1 * length(wall)) {
        return(NULL)
    }
    # Days to the nearest date on the usual weekday: -3 to 3
    shift  <- (at[which.max(n_at)] - time_week_pos(last, "UTC")) %% week
    shift  <- if (shift > week / 2) shift - week else shift
    future <- last + shift + week * seq_len(h)
    if (local) {
        future <- time_from_wall(future, tz)
        if (anyNA(future)) {
            return(NULL)
        }
    }
    if (is_date) {
        as.Date(round(future / 86400), origin = "1970-01-01")
    } else {
        .POSIXct(future, tz = attr(idx, "tzone"))
    }
}

#' Wall-clock parts of times given in seconds
#'
#' @param s Seconds since 1970-01-01 UTC.
#' @param tz A time zone ("UTC" for dates).
#' @return A POSIXlt vector of `s` on the wall clock of `tz`.
#' @noRd
time_parts <- function(s, tz) {
    as.POSIXlt(.POSIXct(s, tz = "UTC"), tz = tz)
}

#' Wall-clock time as seconds, and back
#'
#' `time_wall_seconds()` gives the wall-clock time of `s` in `tz` as the
#' seconds of that time on the UTC clock, so that steps of whole days or
#' hours keep the time of day across a clock change. `time_from_wall()`
#' turns such seconds back into times in `tz`, with `NA` for a time that
#' the wall clock skips when the clocks move forward.
#'
#' @param s,w Seconds since 1970-01-01 UTC.
#' @param tz A time zone.
#' @return Seconds since 1970-01-01 UTC.
#' @noRd
time_wall_seconds <- function(s, tz) {
    whole <- floor(s)
    clock <- format(time_parts(whole, tz), "%Y-%m-%d %H:%M:%S")
    as.numeric(as.POSIXct(clock, tz = "UTC", format = "%Y-%m-%d %H:%M:%S")) + (s - whole)
}

# The inverse of time_wall_seconds() (see there)
time_from_wall <- function(w, tz) {
    whole <- floor(w)
    clock <- format(.POSIXct(whole, tz = "UTC"), "%Y-%m-%d %H:%M:%S")
    out   <- as.numeric(as.POSIXct(clock, tz = tz, format = "%Y-%m-%d %H:%M:%S"))
    # Depending on the platform, a skipped time gives NA or another time
    out[!is.na(out) & time_wall_seconds(out, tz) != whole] <- NA
    out + (w - whole)
}

#' Days in the month of each date
#'
#' @param lt A POSIXlt vector.
#' @return An integer vector: the number of days in the month of each date.
#' @noRd
month_length <- function(lt) {
    y     <- lt$year + 1900
    m     <- lt$mon + 1
    first <- as.Date(sprintf("%04d-%02d-01", y, m))
    nxt   <- as.Date(sprintf("%04d-%02d-01", y + (m == 12), m %% 12 + 1))
    as.integer(nxt - first)
}

#' Future dates on fixed days of the month
#'
#' The part of `time_future_index()` for several dates per month.
#'
#' @param s Sorted unique dates in seconds.
#' @param last The last date to extend, in seconds.
#' @param h Number of future dates.
#' @param tz Time zone of the wall clock.
#' @return `h` future dates in seconds, or `NULL` when the dates do not fall
#'   on the same days of every month.
#' @noRd
future_days_of_month <- function(s, last, h, tz) {
    lt   <- time_parts(s, tz)
    tod  <- lt$hour * 3600 + lt$min * 60 + lt$sec
    if (any(tod != tod[1]) || tod[1] != round(tod[1])) {
        return(NULL)
    }
    mkey   <- (lt$year + 1900) * 12 + lt$mon
    months <- unique(mkey)
    if (length(months) < 4) {
        return(NULL)
    }
    counts <- tabulate(match(mkey, months))
    inner  <- seq_along(months)[-c(1, length(months))]
    m      <- counts[inner[1]]
    if (m < 2 || any(counts[inner] != m) || any(counts > m)) {
        return(NULL)
    }

    # Day of each slot (position within the month): a fixed day, or the month
    # end (coded 32)
    slot  <- sequence(counts)
    rows  <- mkey %in% months[inner]
    mday  <- lt$mday
    eom   <- mday == month_length(lt)
    days  <- vapply(seq_len(m), function(j) {
        k <- rows & slot == j
        if (all(mday[k] == mday[k][1])) mday[k][1] else if (all(eom[k])) 32L else NA_integer_
    }, integer(1))
    if (anyNA(days) || is.unsorted(days, strictly = TRUE)) {
        return(NULL)
    }

    # Slot of the last date
    last_lt <- time_parts(last, tz)
    last_eom <- last_lt$mday == month_length(last_lt)
    j <- which(days == last_lt$mday | (days == 32L & last_eom))[1]
    if (is.na(j)) {
        return(NULL)
    }

    # Walk the slots forward from the last date
    step   <- j + seq_len(h)
    month0 <- (last_lt$year + 1900) * 12 + last_lt$mon
    month  <- month0 + (step - 1) %/% m
    slot_h <- (step - 1) %% m + 1
    first  <- as.Date(sprintf("%04d-%02d-01", month %/% 12, month %% 12 + 1))
    dim    <- month_length(as.POSIXlt(first))
    day    <- pmin(ifelse(days[slot_h] == 32L, dim, days[slot_h]), dim)
    date   <- first + (day - 1)
    if (tz == "UTC") {
        return(as.numeric(date) * 86400 + tod[1])
    }
    clock <- sprintf("%02d:%02d:%02d", tod[1] %/% 3600, tod[1] %% 3600 %/% 60, tod[1] %% 60)
    as.numeric(as.POSIXct(paste(format(date), clock), tz = tz))
}

#' Future dates of whole days at uneven spacings
#'
#' The part of `time_future_index()` for dates whole days apart at uneven
#' spacings of less than a week (Mon/Wed/Fri, Tue/Thu, Mon/Thu): the dates
#' step by the greatest common divisor of their spacings of at most a week
#' (one day) and skip the weekdays that they never use. A weekday used in
#' fewer than half of the weeks that the dates span holds dates moved off
#' their weekday, as holidays move them: when such dates are at most one in
#' ten, the calendar is learned without them, so Mon/Thu data with some
#' Mondays moved to Tuesday continue on Mondays and Thursdays. Otherwise
#' each weekday used must recur.
#'
#' @inheritParams future_days_of_month
#' @param size The median spacing in seconds.
#' @return `h` future dates in seconds, or `NULL`.
#' @noRd
future_uneven_days <- function(s, last, h, size, tz) {
    used   <- time_week_pos(s, tz)
    week   <- round((s - used) / (7 * 86400))  # week of each date
    n_week <- max(week) - min(week) + 1
    at     <- unique(used)
    n_at   <- tabulate(match(used, at), length(at))
    moved  <- used %in% at[n_at < n_week / 2]
    if (any(moved) && sum(moved) <= 0.1 * length(s)) {
        s <- s[!moved]
    } else if (any(n_at < 2)) {
        return(NULL)
    }
    days <- diff(s) / 86400
    step <- time_gcd(round(days[days <= 7]))
    if (is.na(step) || step >= size / 86400) {
        return(NULL)
    }
    future_weekly_gaps(s, last, h, step * 86400, tz)
}

#' Future dates that skip recurring gaps in the week
#'
#' The part of `time_future_index()` for a step of less than a week.
#'
#' @inheritParams future_days_of_month
#' @param size The step in seconds.
#' @return `h` future dates in seconds, or `NULL` when no position in the
#'   week is closed (the calendar is regular), or when the closed positions
#'   account for less than half of the steps that gaps of at most a week
#'   skip (rows missing at random).
#' @noRd
future_weekly_gaps <- function(s, last, h, size, tz) {
    # Time stamps with some jitter go on the grid of their step, and so
    # does the last date (one of them)
    g <- time_snap_grid(s, size, tz)
    if (g$snapped) {
        last <- g$s[which.min(abs(s - last))]
        s    <- g$s
        size <- g$size
    }
    # The closures must account for at least half of the skipped steps: rows
    # missing at random can leave a position unused by chance
    closures <- time_week_closures(s, size, tz)
    if (is.null(closures) || closures$n_closed == 0 || closures$n_closed < closures$n_open) {
        return(NULL)
    }
    per_week <- round(7 * 86400 / size)
    closed   <- closures$closed
    open     <- max(1, per_week - length(closed))

    # Steps that a clock change of an hour is no whole number of (a day, two
    # hours) continue on the wall clock of the time zone, so that the dates
    # keep their time of day across a change; times that the wall clock
    # skips are left out. Shorter steps continue in elapsed time.
    wall <- !tz %in% c("UTC", "GMT") && 3600 %% size != 0
    base <- if (wall) time_wall_seconds(last, tz) else last

    # Each week has an open position (one that the dates use), so batches of
    # whole weeks always add dates: enough weeks for the dates still needed
    out  <- numeric()
    from <- 0
    while (length(out) < h) {
        cand <- base + size * (from + seq_len(per_week * (ceiling((h - length(out)) / open) + 1)))
        from <- from + length(cand)
        if (wall) {
            cand <- time_from_wall(cand, tz)
            cand <- cand[!is.na(cand)]
        }
        out  <- c(out, cand[!time_week_pos(cand, tz) %in% closed])
    }
    out[seq_len(h)]
}
