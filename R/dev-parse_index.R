#' Find the date column and seasonal period of a data frame
#'
#' Use these functions when you write the fit function of a new model.
#' `parse_index_from_data()` finds the date column, and
#' `parse_period_from_index()` turns a period such as "1 year" into a number of rows.
#'
#' @param data A data frame with a date or date-time column.
#' @param period The period to calculate. One of:
#'
#'  - A number, returned as is.
#'  - `"auto"`, which picks a period from the time scale of the dates.
#'  - A time phrase, such as `"7 days"`, which gives the number of rows that a
#'    window of this length usually holds. `"daily"`, `"weekly"` and `"yearly"`
#'    stand for `"1 day"`, `"1 week"` and `"1 year"`.
#'    Rows that are missing from a regular series count as well.
#'  - `"none"`, which gives 1 (no seasonal period).
#'
#' @return
#' - `parse_index_from_data()`: A tibble with the first date or date-time column.
#'   It stops when `data` has none.
#' - `parse_period_from_index()`: The period as a number.
#'
#' @examples
#' library(dplyr)
#' library(timetk)
#'
#' predictors <- m4_monthly %>%
#'     filter(id == "M750") %>%
#'     select(-value)
#'
#' index_tbl <- parse_index_from_data(predictors)
#' index_tbl
#'
#' period <- parse_period_from_index(index_tbl, period = "1 year")
#' period
#'
#' @name parse_index
NULL

#' @rdname parse_index
#' @export
parse_index_from_data <- function(data) {
    UseMethod("parse_index_from_data", data)
}

#' @export
parse_index_from_data.default <- function(data) {
    rlang::abort(paste0("No method for class ", class(data)[1]))
}

#' @export
parse_index_from_data.data.frame <- function(data) {

    data <- posixlt_to_posixct(data)
    idx  <- NULL
    tryCatch({
        # Try to get a period from a user-provided index
        idx_col <- timetk::tk_get_timeseries_variables(data)[1]
        idx     <- data %>% timetk::tk_index() # Will generate an error if no time series index
    }, error = function(e) {
        rlang::abort(c(
            "No date or date-time variable provided. Please supply a date or date-time variable as a predictor.",
            i = "In a workflow, use `add_recipe()`: `add_formula()` converts dates to numbers."
        ))
    })

    return(tibble::tibble(!! idx_col := idx))
}


#' @rdname parse_index
#' @export
parse_period_from_index <- function(data, period) {
    UseMethod("parse_period_from_index", data)
}

#' @export
parse_period_from_index.default <- function(data, period) {
    rlang::abort(paste0("No method for class ", class(data)[1]))
}

#' @export
parse_period_from_index.data.frame <- function(data, period) {
    parse_period(data, period)
}

# parse_period_from_index() for one model of several series: `group` is the
# series of each row, or NULL
parse_period <- function(data, period, group = NULL) {

    data   <- posixlt_to_posixct(data)
    period <- switch_period(period)

    # If character, parse period / If numeric, pass over
    tryCatch({
        if (is.character(period)) {
            period <- tolower(period)
            if (period != "none") {
                idx     <- data %>% timetk::tk_index()
                period  <- index_frequency(if (is.null(group)) sort(unique(idx)) else idx, period, group)
            } else {
                # period = "none"
                message("Using period = 1 (no seasonal period).")
                period <- 1
            }
        }
    }, error = function(e) {
        rlang::abort("The `period` argument could not be parsed.", parent = e)
    })

    return(period)

}

# Number of observations per `period` in the sorted, unique dates `idx`.
#
# timetk::tk_get_frequency() takes the median number of rows over the calendar
# periods, which counts the incomplete first and last ones too. A short series
# that does not start in January then has a wrong season: 36 months from July
# give 6, 12, 12 and 6 rows per year, and a period of 9. Here the median leaves
# out the first and last period. With fewer than three periods, the fullest
# one counts, or the first full period from the first date.
#
# With several series, `idx` holds the dates of all rows and `group` the series
# of each row.
index_frequency <- function(idx, period, group = NULL) {

    if (!is.null(group)) {
        group <- group[!is.na(idx)]
        idx   <- idx[!is.na(idx)]
    }

    # timetk knows the periods of dates only. Both classes count in years.
    if (inherits(idx, c("yearmon", "yearqtr"))) {
        months <- round(as.numeric(idx) * 12)
        idx    <- as.Date(sprintf("%04d-%02d-01", months %/% 12, months %% 12 + 1))
    }

    dates <- if (is.null(group)) idx else sort(unique(idx))
    if (!inherits(dates, c("Date", "POSIXct")) || length(dates) <= 1) {
        return(timetk::tk_get_frequency(dates, period, message = TRUE))
    }

    result <- index_period(dates, period)
    if (!is.null(group)) result <- panel_period(result, dates, match(idx, dates), match(group, unique(group)), period)
    message("frequency = ", result$freq, result$text)
    result$freq
}

# The period of the sorted, unique dates `idx` of one series: `freq`, the number
# of rows, the `unit` it was counted in (NULL when the data has no season),
# `short` when "auto" fell back on a shorter season than usual, for lack of data,
# and the `text` that explains it
index_period <- function(idx, period) {

    clock  <- steady_clock(idx)
    result <- function(freq, unit, short = FALSE) {
        list(freq = freq, unit = unit, short = short, text = paste(" observations per", unit))
    }

    if (period != "auto") return(result(count_rows(clock, period)$freq, period))

    # "auto" follows timetk's time scale template: the usual period of the time
    # scale, or the next shorter one with fewer than three cycles of data
    template <- timetk::get_tk_time_scale_template()
    row      <- match(timetk::tk_get_timeseries_summary(idx)$scale, template$time_scale)

    # Yearly data has no season. timetk's "5 years" is a span for smoothing. A
    # template that the user changed is followed. timetk also gives this scale to
    # half-yearly and 4-monthly data, whose season is the year.
    if (identical(template$time_scale[row], "year") && identical(template$frequency[row], "5 years")) {
        per_year <- count_rows(clock, "1 year")
        if (per_year$freq > 1 && per_year$rows >= 3 * per_year$freq) return(result(per_year$freq, "1 year"))
        return(list(freq = 1, text = " (Yearly data has no season within the year."))
    }

    for (unit in template$frequency[row - 0:1]) {
        if (is.na(unit)) next
        count <- count_rows(clock, unit)
        if (count$rows >= 3 * count$freq) return(result(count$freq, unit, unit != template$frequency[row]))
    }
    list(freq = 1, text = " (Number of observations insufficient for higher frequencies.")
}

# The period of several series, given the period `together` of all their sorted
# `dates`. Each row has the `slot` of its date in `dates` and its series `group`.
#
# The dates of all series together show the season best, as short series and ones
# with gaps complete each other. That fails only for series that never have a row
# on each other's days: Mondays and Tuesdays are two rows a week together, and one
# in each series. So `together` stays the result unless most rows clearly belong
# to such different calendars.
panel_period <- function(together, dates, slot, group, period) {

    calendars <- panel_calendars(dates, slot, group)
    if (length(calendars) == 0) return(together)

    counts <- lapply(calendars, index_period, period)
    n_rows <- lengths(calendars)
    if (period == "auto") {
        # The season of the calendars with enough data for it. The others count
        # in the same unit, and not in the shorter one of a series on its own.
        short <- vapply(counts, function(x) !isFALSE(x$short), logical(1))
        if (any(short) && !all(short)) {
            units <- vapply(counts[!short], function(x) x$unit, character(1))
            unit  <- names(which.max(tapply(n_rows[!short], units, sum)))
            counts[short] <- lapply(calendars[short], index_period, unit)
        }
    }
    freq <- vapply(counts, function(x) x$freq, numeric(1))
    if (period == "auto" && all(freq == 1)) return(counts[[1]])

    # A calendar shorter than the period does not tell. "auto" gives 1 for it.
    known <- mapply(function(x, result) {
        days <- if (!is.null(result$unit)) unit_days(result$unit)
        secs <- as.numeric(as.POSIXct(x))
        !is.null(days) && (period != "auto" || result$freq > 1) &&
            diff(range(secs)) + stats::median(diff(secs)) >= 0.99 * days * 86400
    }, calendars, counts)
    if (!any(known)) return(together)
    counts <- counts[known]
    freq   <- freq[known]

    # The count of the most rows. Counts such as 4 and 5 Mondays per month, or 48
    # and 52 weeks per year in a series with gaps, are the same season.
    votes  <- tapply(n_rows[known], freq, sum)
    usual  <- as.numeric(names(votes)[max(which(votes == max(votes)))])
    result <- counts[[match(usual, freq)]]
    slack  <- if (unit_days(result$unit) >= 28 && max(freq) > 3) 1 else 0
    units  <- unique(vapply(counts, function(x) x$unit, character(1)))
    if (diff(range(freq)) == 0) return(result)
    if (length(units) == 1 && diff(range(freq)) <= max(slack, 0.2 * max(freq))) return(result)

    rlang::warn(c(
        paste0("The series have different numbers of rows per season: ", paste(sort(unique(freq)), collapse = ", "), "."),
        "x" = paste0("The model uses one period for all series, ", usual, " rows, which does not fit the others."),
        "i" = "Fit the series with different time scales in separate models, for example with `fc_nested_fit()`."
    ), class = "fc_mixed_periods")
    result
}

# The dates of each calendar of a panel. An empty list when all series have the
# same calendar, or when this is not certain.
panel_calendars <- function(dates, slot, group) {

    # One row per series and date, sorted
    row    <- sort(unique((group - 1) * length(dates) + slot)) - 1
    group  <- row %/% length(dates) + 1
    slot   <- row %% length(dates) + 1
    n_rows <- tabulate(group)
    share  <- function(test) tabulate(group[test], length(n_rows)) / n_rows

    # Series with at most one row a month are compared by month, as some have the
    # last day of it and others the first. Next to other series, they need a clear
    # yearly pattern, and dates that the other series do not have.
    lt      <- as.POSIXlt(dates)
    month   <- (lt$year * 12 + lt$mon)[slot]
    monthly <- share(c(FALSE, diff(group) == 0 & diff(month) == 0)) == 0
    if (!all(monthly)) {
        yearly  <- share(usual_rows(month, group, 12)) > 0
        monthly <- monthly & yearly & share(slot %in% slot[!monthly[group]]) < 0.5
    }
    rows   <- which(monthly[group])
    months <- split_calendars(month[rows], group[rows], 12)
    # Short series complete each other. One to three rows show no time scale.
    if (all(monthly) && length(months) < 2 && sum(n_rows[n_rows > 3]) >= length(slot) / 2) months <- list(rows)

    # Clock time, so that a day with a time change is one day. Data within the
    # day can be too short to compare its weeks.
    secs  <- as.numeric(if (inherits(dates, "POSIXct")) lubridate::force_tz(dates, "UTC") else as.POSIXct(dates))
    rest  <- which(!monthly[group])
    weeks <- split_calendars(secs[slot[rest]], group[rest], 14 * 86400)
    if (length(weeks) == 0) weeks <- split_calendars(secs[slot[rest]], group[rest], 86400)

    if (sum(lengths(months), lengths(weeks)) < length(slot) / 2) return(list())
    calendars <- c(
        lapply(months, function(i) {
            x <- sort(unique(month[rows[i]]))
            as.Date(sprintf("%04d-%02d-01", x %/% 12 + 1900, x %% 12 + 1))
        }),
        lapply(weeks, function(i) dates[sort(unique(slot[rest[i]]))])
    )
    calendars <- calendars[lengths(calendars) > 2]
    # One calendar has the dates of all series, except for months with two dates
    if (length(calendars) == 1 && (length(months) == 0 || length(calendars[[1]]) == length(dates))) return(list())
    # The calendars with the most rows are enough to find the usual count
    calendars[utils::head(order(-lengths(calendars)), 50)]
}

# Splits the rows of several series into calendars: series have the same one when
# they share a position of the `cycle` at which they usually have a row, such as
# the Monday. Gives the rows of each calendar, without the few rows at a position of
# another one, such as a Monday moved to Tuesday, and without series that have no
# clear pattern. An empty list when these have most rows.
split_calendars <- function(time, group, cycle) {

    usual <- usual_rows(time, group, cycle)
    clear <- group %in% group[usual]
    if (length(time) == 0 || sum(clear) < length(time) / 2) return(list())

    position  <- round(time %% cycle, 3)
    position  <- match(position, unique(position))
    # Each position starts as a calendar, and each different pattern joins some
    calendar  <- seq_len(max(position))
    for (pattern in unique(split(position[usual], group[usual]))) {
        joined <- unique(calendar[pattern])
        if (length(joined) > 1) calendar[calendar %in% joined] <- joined[1]
    }
    own  <- calendar[position[usual]][match(group, group[usual])]
    keep <- clear & (calendar[position] == own | !position %in% position[usual])
    unname(split(which(keep), own[keep]))
}

# TRUE for the rows at a position of the `cycle` at which their series usually has
# one: in more than 60% of its cycles, and at least two. All FALSE for series that
# have fewer than four such rows, or a fifth of their rows elsewhere. The rows are
# in the order of `group`, and of `time` within it.
usual_rows <- function(time, group, cycle) {

    if (length(time) == 0) return(logical(0))
    position <- round(time %% cycle, 3)
    key      <- (group - 1) * length(time) + match(position, unique(position))
    key      <- match(key, unique(key))
    first    <- time[match(group, group)]
    last     <- time[(length(group):1)[match(group, rev(group))]]
    # How often the position occurs between the first and last row of the series
    n_cycles <- floor((last - position) / cycle + 1e-6) - ceiling((first - position) / cycle - 1e-6) + 1
    usual    <- n_cycles >= 2 & tabulate(key)[key] > 0.6 * n_cycles

    n_usual  <- tabulate(group[usual], max(group))
    n_known  <- tabulate(group[n_cycles >= 2], max(group))
    usual & (n_usual >= 4 & n_usual > 0.8 * n_known)[group]
}

# `freq`, the number of rows per `unit` in the dates `idx` of a steady_clock(),
# and `rows`, the length of the series. Both include the rows that are missing.
count_rows <- function(idx, unit) {
    # floor_date() starts periods of several units again every month, day or
    # hour: it cuts a year into 8 and 4 months for "8 months"
    days   <- unit_days(unit)
    if (!is.null(days)) idx <- fill_missing_rows(idx, days)
    window <- period_windows(idx, unit)
    bucket <- if (is.null(window) || window$n == 1) lubridate::floor_date(idx, unit) else window$number
    n      <- tabulate(match(bucket, unique(bucket)))
    freq   <- if (length(n) < 3) {
        # 11 + 11 months in two calendar years, or 12 from July to June:
        # count the first 12 months from the first date
        first <- if (!is.null(window)) sum(window$number == 0) else 0
        min(max(n, first), window$most)
    } else {
        # Between two whole numbers, such as 13 and 14 weeks per quarter, the
        # lower one: ets() drops a season of 13.5
        count <- floor(stats::median(n[-c(1, length(n))]))
        if (is.null(window) || window$n == 1) count else min(count, window$most)
    }
    list(freq = freq, rows = length(idx))
}

# CLOCK CHANGES ----

# The dates on a clock without time changes, as UTC. A series with a fixed
# interval day and night, such as every 6 hours, passes a clock change without a
# gap: it has a day of 23 or 25 hours, and its local times shift. It counts on
# the clock of its first date. Any other series follows the local clock, such as
# opening hours or readings at 00:00, 04:00, ... local time.
steady_clock <- function(idx) {
    if (!inherits(idx, "POSIXct")) return(idx)
    secs  <- as.numeric(idx)
    local <- as.numeric(lubridate::force_tz(idx, "UTC"))
    if (any(diff(local - secs) != 0)) {
        rows  <- clock_change_rows(idx)
        step  <- stats::median(diff(secs))
        # Elapsed time keeps the interval, and the local clock does not, or keeps
        # it as well, such as an hour, and the series is not closed at any time
        # of day. Months at local midnight are neither.
        fixed <- is_regular_step(secs) && (!is_regular_step(local) ||
            (any(rows != 1) && step < 86400 && length(unique(round(local %% 86400, 3))) >= 86400 / step))
        if (fixed) {
            local <- secs + local[1] - secs[1]
        } else {
            # An hour of local time is skipped in spring and comes twice in autumn
            spring  <- which(rows >= 2)
            skipped <- Map(function(from, n) from + step * seq_len(n - 1), local[spring - 1], rows[spring])
            local   <- sort(unique(c(local, unlist(skipped))))
        }
    }
    as.POSIXct(local, origin = "1970-01-01", tz = "UTC")
}

# How many steps of the local clock each of the sorted dates `idx` stands for:
# 1, except at a clock change that a series passes without a gap. The first row
# after the change of an hourly series is 2 hours later on the clock in spring,
# and 0 hours in autumn.
clock_change_rows <- function(idx) {
    rows <- rep(1, length(idx))
    if (!inherits(idx, "POSIXct")) return(rows)

    secs   <- as.numeric(idx)
    change <- diff(as.numeric(lubridate::force_tz(idx, "UTC")) - secs)
    steps  <- diff(secs)
    step   <- stats::median(steps)
    at     <- which(change != 0 & abs(steps - step) < 1e-6 * step)
    rows[at + 1] <- 1 + change[at] / step
    rows
}

# TRUE when all times are a whole number of median steps apart
is_regular_step <- function(secs) {
    slot <- (secs - secs[1]) / stats::median(diff(secs))
    all(is.finite(slot)) && all(abs(slot - round(slot)) < 0.01)
}

# MISSING ROWS ----

# The time grid of the sorted dates `idx`: the times `at` from the first to
# the last date, one median step apart, and whether each is `present`. Dates at
# most once a month step by months, as `at` then does. NULL for irregular dates.
time_grid <- function(idx) {
    if (length(idx) < 3) return(NULL)

    lt     <- as.POSIXlt(idx)
    months <- lt$year * 12 + lt$mon
    step   <- stats::median(diff(months))
    if (min(diff(months)) >= 1) {
        if (any(diff(months) %% step != 0)) return(NULL)
        at <- seq(months[1], months[length(months)], by = step)
        return(list(unit = "months", step = step, at = at, present = at %in% months))
    }

    secs <- as.numeric(as.POSIXct(idx))
    step <- stats::median(diff(secs))
    if (!is_regular_step(secs)) return(NULL)
    slot <- round((secs - secs[1]) / step)
    # Bursts of data with long pauses have no grid worth building
    if (max(slot) > 10 * length(slot)) return(NULL)
    all_slots <- seq(0, max(slot))
    list(unit = "secs", step = step, at = secs[1] + all_slots * step, present = all_slots %in% slot)
}

# How often the grid has a row at each position of a cycle, such as a weekday:
# the share for each time of the grid. NA for a position that occurs only once.
position_share <- function(position, present) {
    position <- match(position, unique(position))
    n        <- tabulate(position)
    share    <- tabulate(position[present], nbins = length(n)) / n
    share[n < 2] <- NA
    share[position]
}

# The dates `idx` with their missing rows, to count the rows in a period of
# `days` days. A missing row would make its year or week shorter, and a short
# series has only one or two whole ones to count. A gap that recurs belongs to
# the calendar of the series and stays: weekends, nights, a holiday or a closed
# season. So a time counts as missing when the series usually has a row at its
# position in the week (or day), and not when it usually has none at its
# position in any cycle.
fill_missing_rows <- function(idx, days) {

    grid <- time_grid(idx)
    if (is.null(grid) || all(grid$present)) return(idx)
    present <- grid$present
    at      <- grid$at
    step    <- grid$step

    if (grid$unit == "months") {
        share <- position_share(at %% 12, present)
        # One missing month in a series of less than two years is not a pattern
        missing <- !present & (if (sum(!present) == 1) TRUE else !is.na(share) & share >= 0.5)
    } else {
        divides <- function(cycle) step < cycle && abs(cycle / step - round(cycle / step)) < 1e-6
        cycle   <- function(secs) {
            if (divides(secs)) position_share(round(at %% secs, 3), present) else rep(NA_real_, length(at))
        }
        span <- max(at) - min(at)
        lt   <- as.POSIXlt(as.POSIXct(at, origin = "1970-01-01", tz = "UTC"))
        # Position in a year of 12 x 31 days, so that leap years do not shift it.
        # February 29 is too rare to have a position of its own.
        month_day <- ifelse(lt$mon == 1, pmin(lt$mday, 28), lt$mday)
        year_day  <- (lt$mon * 31 + month_day - 1) * 86400 + at %% 86400
        week     <- if (divides(604800)) cycle(604800) else position_share(rep(0, length(at)), present)
        day      <- cycle(86400)
        # A weekend that is open every second week
        fortnight   <- cycle(1209600)
        within_week <- list(
            week, day, fortnight,
            if (span < 86400) cycle(3600),
            if (span < 3600) cycle(60)
        )
        within_year <- list(
            if (step <= 86400) position_share(lt$mday * 86400 + round(at %% 86400, 3), present),
            position_share(if (step < 86400) round(year_day, 3) else floor(year_day / step), present)
        )
        any_of <- function(shares, test) Reduce(`|`, lapply(Filter(Negate(is.null), shares), test))

        # The hours of one day say nothing about a weekend, so a period of more
        # than a day needs the position in the week
        known   <- any_of(if (days <= 1) within_week else list(week), function(x) !is.na(x))
        closed  <- any_of(c(within_week, within_year), function(x) !is.na(x) & x < 0.5)
        missing <- !present & known & !closed

        if (days >= 28) {
            # The business days of a year do not include its holidays. In other
            # data, holidays that move, such as Easter, are gaps at about the
            # same time of another year.
            if (any(c(week, day) < 0.5, na.rm = TRUE)) return(idx)
            gap_days <- unique(at[missing] %/% 86400)
            recurs   <- vapply(gap_days, function(x) {
                apart <- abs(gap_days - x)
                any(apart > 183 & abs(apart - 365.25 * round(apart / 365.25)) <= 35)
            }, logical(1))
            if (all(recurs)) return(idx)
        }
    }

    # Data with more gaps than this has no usual number of rows
    if (!any(missing) || sum(missing) > max(1, length(idx) / 5)) return(idx)

    rows <- if (grid$unit == "months") {
        first <- as.POSIXlt(idx[1])
        start <- as.Date(sprintf("%04d-%02d-01", at[missing] %/% 12 + 1900, at[missing] %% 12 + 1))
        start <- start + pmin(first$mday, lubridate::days_in_month(start)) - 1
        as.numeric(start) * 86400 + as.numeric(as.POSIXct(idx[1])) %% 86400
    } else {
        at[missing]
    }
    rows <- as.POSIXct(rows, origin = "1970-01-01", tz = "UTC")
    sort(c(idx, if (inherits(idx, "Date")) as.Date(rows) else rows))
}

# Splits a period such as "8 months" into `n` and `size`. NULL for a period that
# is not a whole number of units.
split_period <- function(unit) {
    parts <- regmatches(unit, regexec(
        "^\\s*([0-9]*)\\s*(sec|second|min|minute|hour|day|week|month|quarter|year)s?\\s*$",
        unit, ignore.case = TRUE
    ))[[1]]
    if (length(parts) == 0) return(NULL)
    n <- if (nzchar(parts[2])) as.numeric(parts[2]) else 1
    if (n < 1) return(NULL)
    list(n = n, size = tolower(parts[3]))
}

# Length of a period in days, on average. NULL as in split_period().
unit_days <- function(unit) {
    parts <- split_period(unit)
    if (is.null(parts)) return(NULL)
    parts$n * c(
        sec = 1 / 86400, second = 1 / 86400, min = 1 / 1440, minute = 1 / 1440, hour = 1 / 24,
        day = 1, week = 7, month = 365.25 / 12, quarter = 365.25 / 4, year = 365.25
    )[[parts$size]]
}

# Windows of a period such as "8 months", counted from the first of the sorted
# dates: the window number of each date, from 0, `n`, the number of units, and
# `most`, the most rows a window can hold.
# NULL for a period that is not a whole number of units.
period_windows <- function(idx, unit) {

    parts <- split_period(unit)
    if (is.null(parts)) return(NULL)
    n    <- parts$n
    size <- parts$size

    # A window that starts on a date holds 53 weekly dates of a year with 52.2
    # weeks. Months have no fixed length, so monthly data has no such limit.
    lt     <- as.POSIXlt(idx)
    months <- lt$year * 12 + lt$mon
    sparse <- anyDuplicated(months) == 0
    step   <- stats::median(diff(as.numeric(as.POSIXct(idx)))) / 86400
    days   <- unit_days(unit)
    most   <- if (sparse || step <= 1.01) Inf else max(floor(days / step + 0.01), 1)

    if (size %in% c("month", "quarter", "year")) {
        # Whole months since the first date. A series of month ends reaches the
        # next month at its last day, also when that month is shorter. The day
        # of data with at most one row per month does not matter: the last
        # business day varies from the 28th to the 31st.
        day     <- lt$mday + (lt$hour * 3600 + lt$min * 60 + lt$sec) / 86400
        start   <- pmin(day[1], lubridate::days_in_month(idx) + day[1] %% 1)
        elapsed <- months - months[1] - (!sparse & day < start - 1e-6)
        return(list(number = elapsed %/% (n * c(month = 1, quarter = 3, year = 12)[[size]]), n = n, most = most))
    }

    # Clock time, so that a day with a time change is one day
    secs <- if (inherits(idx, "POSIXct")) {
        as.numeric(lubridate::force_tz(idx, "UTC"))
    } else {
        as.numeric(idx) * 86400
    }
    length_secs <- n * c(
        sec = 1, second = 1, min = 60, minute = 60, hour = 3600, day = 86400, week = 604800
    )[[size]]
    # A tenth of a second, against rounding at the window ends
    list(number = floor((secs - secs[1] + 0.1) / length_secs), n = n, most = most)
}

# ROW ORDER ----

# The order that puts the rows of `x` in date order, or NULL when they are, or
# when missing or repeated dates (several series) leave no single order. Rows
# that are in order of any date column stay as they are.
training_date_order <- function(x) {
    is_sorted <- vapply(x, function(col) {
        timetk::is_date_class(col) && !anyNA(col) && !is.unsorted(col, strictly = TRUE)
    }, logical(1))
    if (any(is_sorted)) return(NULL)

    idx <- parse_index_from_data(x)[[1]]
    if (anyNA(idx)) return(NULL)
    if (anyDuplicated(idx) > 0) {
        rlang::warn(c(
            "The training data repeats dates.",
            "x" = "The model takes the rows as consecutive periods of one series.",
            "i" = "For several series, fit one model per series, for example with `fc_nested_fit()`."
        ), class = "fc_repeated_dates")
        return(NULL)
    }
    if (!is.unsorted(idx)) return(NULL)
    order(idx)
}

# Puts the stored rows of a fit back in the order of the training data. `kept`:
# the rows of the date-ordered data that `data` holds.
restore_row_order <- function(data, row_order, kept = seq_len(nrow(data))) {
    if (is.null(row_order)) return(data)
    data[order(row_order[kept]), ]
}

# SKIPPED PERIODS ----

# Period-based engines read the outcome as consecutive periods. When dates are
# missing inside the series, every later value moves to an earlier season.
# The usual cause is fit(value ~ date) with missing outcomes: parsnip's
# formula interface drops those rows before the engine sees them. Calendars
# whose gaps recur (weekends, nights) are consecutive periods on purpose.
warn_skipped_periods <- function(idx, period) {

    if (!inherits(idx, c("Date", "POSIXct")) || length(idx) < 5) return(invisible(NULL))
    if (anyNA(idx) || anyDuplicated(idx) > 0) return(invisible(NULL))

    idx  <- sort(idx)
    step <- baseline_time_step(idx, period = if (is.finite(period)) round(period) else NULL)
    if (identical(step$unit, "rows")) return(invisible(NULL))

    spans <- if (identical(step$unit, "months")) {
        lt <- as.POSIXlt(idx)
        diff(lt$year * 12 + lt$mon) / step$size
    } else {
        diff(baseline_seconds(idx)) / step$size
    }
    gaps <- which(spans > 1.5)

    # Gaps in more than a tenth of the rows, or spaced evenly, belong to the
    # calendar of the series
    n_gaps <- length(gaps)
    if (n_gaps == 0 || n_gaps > length(spans) / 10) return(invisible(NULL))
    if (n_gaps >= 3 && diff(range(diff(gaps))) <= 1) return(invisible(NULL))

    if (inherits(idx, "POSIXct") && identical(step$unit, "secs") && step$size < 86400) {
        gaps <- gaps[!vapply(gaps, is_closed_time, logical(1), idx = idx, size = step$size, period = period)]
        if (length(gaps) == 0) return(invisible(NULL))
    }

    n_missing <- sum(round(spans[gaps]) - 1)
    rlang::warn(c(
        paste0("The training data skips ", n_missing, " period(s), the first after ", format(idx[gaps[1]]), "."),
        "x" = "The model treats the rows as consecutive periods, so the season and trend after a gap are shifted.",
        "i" = "`fit()` with a formula drops the rows with a missing outcome. Use a workflow with a recipe or `fit_xy()` to keep them, or fill the gaps, for example with `timetk::pad_by_time()` and `timetk::ts_impute_vec()`."
    ), class = "fc_skipped_periods")
    invisible(NULL)
}

# TRUE for a gap in data within the day that does not shift the season: the
# series never has rows at these hours (nights) or at these hours of a
# weekend, or the gap is a whole number of seasons long (a closed day).
is_closed_time <- function(gap, idx, size, period) {

    missing <- idx[gap] + size * seq_len(round(as.numeric(idx[gap + 1] - idx[gap], units = "secs") / size) - 1)
    if (is.finite(period) && period > 1 && length(missing) %% period == 0) return(TRUE)

    hour    <- function(x) format(x, "%H:%M")
    weekday <- function(x) format(x, "%u")
    closed  <- !hour(missing) %in% hour(idx) |
        (weekday(missing) %in% c("6", "7") &
             !paste(weekday(missing), hour(missing)) %in% paste(weekday(idx), hour(idx)))
    # Friday evening and Sunday evening belong to the weekend of a market
    mean(closed) > 0.5
}

switch_period <- function(period) {
    if (tolower(period) == "daily") {
        period <- "1 day"
    }
    if (tolower(period) == "weekly") {
        period <- "1 week"
    }
    if (tolower(period) == "yearly") {
        period <- "1 year"
    }

    return(period)
}
