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
