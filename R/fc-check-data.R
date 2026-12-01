# DATA CHECKS ----

#' Check time series data before modelling
#'
#' @description
#' `fc_check_data()` reports the data problems of each series in one table:
#' missing and duplicated dates, missing periods, irregular steps, missing or
#' constant values and short series. With future rows it also reports rows
#' that overlap the history, leave a gap after it or lack regressors.
#'
#' It only reports. No other function calls it, and it changes no data.
#'
#' @param .data A data frame with a date column, or nested data from
#'   [nest_timeseries()]: the actual rows then come from `.actual_data`, the
#'   future rows from `.future_data` and the id from the nesting, or from
#'   `.id_var` when the data no longer records it (after a join, or from
#'   `tidyr::nest()`). Grouped data without `.id_var` uses its grouping
#'   column as the id.
#' @param .date_var The date column, of class Date or POSIXct.
#' @param .id_var The id column of a panel (character, factor, integer, double
#'   or logical), or `NULL` for one series. Combine a composite key into one
#'   column first, for example with `tidyr::unite()`.
#' @param .value The numeric outcome column, or `NULL`. Without it the value
#'   checks (`n_na_value` and `constant`) are `NA` and `short` counts dates.
#' @param new_data Future rows, or `NULL`: a data frame with the date column,
#'   the id column and the regressors. Leave it `NULL` for nested data, whose
#'   future rows come from `.future_data`.
#' @param .xregs The regressor columns of `.data` that the future rows need.
#'   `NULL` (the default) uses every column other than the date, id and value
#'   columns when `.value` is given, and none when it is not, because the
#'   outcome cannot then be told apart from the regressors. A selection picks
#'   among the columns other than the date, id and value columns, so
#'   `.xregs = -promo`, `everything()` and `where(is.numeric)` leave those out;
#'   a selection that names one of them is an error. Positions count every
#'   column of `.data`, so the position of the date, id or value column is an
#'   error too.
#' @param min_n A series with fewer distinct dates that have a value (any date
#'   when `.value` is `NULL`) is `short`. The default, 10, flags series too short
#'   for most models. Raise it to two seasonal cycles (24 for monthly data) when
#'   the models estimate seasonality, or to the training size of the resampling
#'   folds you plan.
#'
#' @return A tibble of class `fc_data_check` with one row per series, sorted by
#'   id (factor levels, strings in the C locale, numbers, then a missing id):
#'
#'   - the id column, when there is one;
#'   - `n_obs`: rows of the series;
#'   - `start`, `end`: first and last date, of the class of the date column;
#'   - `step`: the time step, such as "1 day", "30 minutes", "1 week",
#'     "3 months", "1 year" or "2 per month";
#'   - `calendar`: "regular", "weekly closures", "days of month" (see Details),
#'     or `NA` when the dates are too few or too irregular to tell;
#'   - `irregular`: some spacings are not whole steps of the calendar;
#'   - `n_duplicated_dates`: rows that repeat a date of the series;
#'   - `n_missing_periods`: steps of the calendar between `start` and `end`
#'     without a row (`NA` without a calendar);
#'   - `n_na_date`: rows with a missing date, in the data or in the future
#'     rows;
#'   - `n_na_value`: rows with a missing value;
#'   - `constant`: at least two values, all equal;
#'   - `short`: fewer than `min_n` dates with a value;
#'   - `n_future`: future rows;
#'   - `future_overlap`: a future date on or before `end`;
#'   - `future_gap`: whether steps of the calendar are skipped between `end`
#'     and the first later future date (`NA` without a calendar);
#'   - `xregs_missing`: regressors absent from the future rows or missing in
#'     the rows of the series, separated by commas ("" when none, `NA` when
#'     no regressors are checked);
#'   - `issues`: the problems found, separated by commas ("" when none):
#'     "NA dates", "duplicated dates", "missing periods", "irregular steps",
#'     "NA values", "constant", "short", "no future rows", "future overlap",
#'     "future gap" and "missing regressors".
#'
#'   Without future rows the last four columns before `issues` are `NA`. The
#'   attributes `date_var`, `id_var`, `value_var`, `xregs`, `min_n`, `future`
#'   and, with future rows, `unknown_ids` (ids of future rows that have no
#'   history) describe the check. Printing shows a summary of the issues before
#'   the table.
#'
#' @details
#' Each series is checked on its own calendar, learned from its sorted distinct
#' dates with the rules of the baseline engines ([naive_reg()],
#' [window_reg()]) and of [fc_forecast()] with `h`:
#'
#' - Monthly, quarterly and yearly dates step by calendar months, so month
#'   ends are regular.
#' - Other dates step by their median spacing. A median under a day within
#'   0.5% of a whole number of seconds that divides the day is that step, so
#'   time stamps with some jitter step by 1 minute, not 59.99 seconds. A
#'   spacing within 5% of a whole number of steps is on the calendar; a
#'   spacing of less than half a step, such as two rows for one month, is
#'   not. Missing periods are counted on a grid of steps through a date in
#'   the middle of the series: each date takes its nearest step, the later
#'   one when it is half a step off. Steps of about a day or more follow
#'   the wall clock of the time zone. Shorter steps follow elapsed time, so
#'   that a clock change is neither a gap nor a duplicate, unless the wall
#'   clock puts fewer spacings off the step, as for rows at fixed local times
#'   every two or six hours. Dates whole days apart at uneven spacings of
#'   less than a week that leave a weekday unused and use each other
#'   weekday in at least half of the weeks (Mon/Wed/Fri, Tue/Thu) step by
#'   one day. Weekly dates keep the week, also when holidays move some of
#'   them to another weekday (irregular steps).
#' - "weekly closures": for steps shorter than a week, a time of the week
#'   (weekday and time of day) that the series never uses and that gaps of up
#'   to a week skip at least twice is closed, not missing. A median step a
#'   little off a divisor of the week, as with time stamps that have some
#'   jitter, is taken as that divisor. For steps that divide a day, a time of
#'   day that the series never
#'   uses and that two such gaps skip is closed on every day; one gap counts
#'   once, however many days it spans. Weekends of business days, nights of
#'   intraday sessions and Sundays of a 6-day week are closures; a holiday on
#'   an open weekday is a missing period. A series that spans a single weekend
#'   counts that weekend as missing periods. Closures follow the wall clock
#'   of the time zone of the date column, so store intraday data in the
#'   market's own time zone (for example with `lubridate::with_tz()`): in UTC,
#'   the sessions of a market with daylight saving time start an hour
#'   earlier for part of the year, and the times of day that they use only
#'   in part of the year count as missing periods in the rest of it.
#' - "days of month": dates on fixed days of the month (semi-monthly on the
#'   1st and 15th, dekadal, the 15th and the month end). A day, or the month
#'   end, is part of the calendar when at least half of the months spanned
#'   (and at least two) have a date on it. A day after the 28th falls on the
#'   month end of shorter months, so a 15th and 30th calendar expects the
#'   last day of February. This needs three months, two such
#'   days per month, 90% of the dates on them and one time of day.
#' - When more than 10% of the spacings are off the step and the dates do not
#'   follow days of the month, the calendar is `NA` and missing periods are
#'   not counted.
#'
#' The checks are vectorized over all series: 10,000 series of 100 rows take
#' a second or two.
#'
#' @seealso [nest_timeseries()], [fc_forecast()]
#'
#' @examples
#' library(dplyr)
#'
#' data_tbl <- timetk::walmart_sales_weekly %>%
#'     select(id, date = Date, value = Weekly_Sales)
#'
#' fc_check_data(data_tbl, date, id, value)
#'
#' # A missing week, a missing value, and future rows that start too late
#' messy_tbl <- data_tbl %>%
#'     filter(!(id == "1_1" & date == as.Date("2011-06-03"))) %>%
#'     mutate(value = ifelse(id == "1_3" & date == as.Date("2012-01-06"), NA, value))
#'
#' future_tbl <- tibble::tibble(
#'     id   = "1_1",
#'     date = seq(as.Date("2012-11-09"), by = "week", length.out = 4)
#' )
#'
#' fc_check_data(messy_tbl, date, id, value, new_data = future_tbl)
#'
#' # Business days are a calendar, not missing weekends
#' days <- seq(as.Date("2024-01-01"), by = "day", length.out = 60)
#' biz  <- tibble::tibble(date = days[!format(days, "%u") %in% c("6", "7")]) %>%
#'     mutate(value = row_number() + 0)
#' fc_check_data(biz, date, .value = value)
#'
#' @export
fc_check_data <- function(.data, .date_var, .id_var = NULL, .value = NULL,
                          new_data = NULL, .xregs = NULL, min_n = 10L) {

    date_quo  <- rlang::enquo(.date_var)
    id_quo    <- rlang::enquo(.id_var)
    value_quo <- rlang::enquo(.value)
    xregs_quo <- rlang::enquo(.xregs)
    # Errors from the helpers name fc_check_data()
    call <- rlang::current_env()

    if (!is.data.frame(.data)) {
        cli::cli_abort("{.arg .data} must be a data frame, not {.cls {class(.data)[1]}}.")
    }
    if (rlang::quo_is_missing(date_quo)) {
        cli::cli_abort("{.arg .date_var} is missing: name the date column.")
    }
    valid_min_n <- is.numeric(min_n) && length(min_n) == 1 && !is.na(min_n) && min_n >= 0
    if (!valid_min_n) {
        cli::cli_abort("{.arg min_n} must be a single number of 0 or more.")
    }

    parts <- if (check_data_is_nested(.data)) {
        check_data_nested_parts(.data, date_quo, id_quo, value_quo, xregs_quo, new_data, call)
    } else {
        check_data_flat_parts(.data, date_quo, id_quo, value_quo, xregs_quo, new_data, call)
    }
    if (length(parts$idx) == 0) {
        cli::cli_abort("{.arg .data} has no rows.")
    }

    res <- check_data_series(parts, min_n)

    cols <- res$cols
    if (!is.null(parts$id_name)) {
        cols <- c(stats::setNames(list(res$keys), parts$id_name), cols)
    }
    out <- tibble::new_tibble(cols, nrow = length(cols$n_obs), class = "fc_data_check")
    attr(out, "date_var")  <- parts$date_name
    attr(out, "id_var")    <- parts$id_name
    attr(out, "value_var") <- parts$value_name
    attr(out, "xregs")     <- parts$xregs
    attr(out, "min_n")     <- min_n
    attr(out, "future")    <- !is.null(parts$future)
    if (!is.null(parts$future)) {
        attr(out, "unknown_ids") <- res$unknown_ids
    }
    out
}

#' @export
print.fc_data_check <- function(x, ...) {
    plain <- x
    class(plain) <- setdiff(class(x), "fc_data_check")
    if (all(c("n_obs", "step", "calendar", "issues") %in% names(x))) {
        cat(cli::cli_fmt(check_data_summary(x)), sep = "\n")
    }
    print(plain, ...)
    invisible(x)
}


# INPUTS ----

#' Report columns, which an id column must not shadow
#' @noRd
check_data_columns <- function() {
    c("n_obs", "start", "end", "step", "calendar", "irregular",
      "n_duplicated_dates", "n_missing_periods", "n_na_date", "n_na_value",
      "constant", "short", "n_future", "future_overlap", "future_gap",
      "xregs_missing", "issues")
}

#' Issue labels, in the order of the `issues` column
#' @noRd
check_data_issue_labels <- function() {
    c("NA dates", "duplicated dates", "missing periods", "irregular steps",
      "NA values", "constant", "short", "no future rows", "future overlap",
      "future gap", "missing regressors")
}

check_data_is_nested <- function(.data) {
    ".actual_data" %in% names(.data) && is.list(.data[[".actual_data"]])
}

#' The names of the columns that a tidyselect argument selects
#'
#' The names of `template`, so a renaming selection such as `c(d = date)`
#' gives the column it selects.
#' @noRd
check_data_select <- function(quo, template, call) {
    pos <- tidyselect::eval_select(quo, template, error_call = call)
    names(template)[pos]
}

#' The name of the one column that a tidyselect argument selects
#' @noRd
check_data_column <- function(quo, template, arg, call) {
    cols <- check_data_select(quo, template, call)
    if (length(cols) != 1) {
        cli::cli_abort("{.arg {arg}} must select one column, not {length(cols)}.", call = call)
    }
    cols
}

#' Columns of the date, id and value, checked against each other
#' @noRd
check_data_names <- function(date_name, id_name, value_name, call) {
    used <- c(date_name, id_name, value_name)
    if (anyDuplicated(used) > 0) {
        cli::cli_abort("{.arg .date_var}, {.arg .id_var} and {.arg .value} must name different columns.", call = call)
    }
    if (!is.null(id_name) && id_name %in% check_data_columns()) {
        cli::cli_abort(c(
            "The id column cannot be named {.val {id_name}}: the report has a column of that name.",
            i = "Rename the id column first."
        ), call = call)
    }
    invisible(used)
}

#' Regressors to look for in the future rows
#'
#' `.xregs` is evaluated on all columns, so positions count every column. A
#' selection without the date, id and value columns is kept as it is
#' (`promo`, `-c(date, id, value)`, `c(promo, -date)`, a position). One that
#' includes them only because it starts from every column (`-promo`,
#' `everything()`, `where(is.numeric)`) gives the same columns, without
#' them, when it is evaluated on the other columns, and those are kept, as
#' `dplyr::across()` leaves out grouping columns. Any other selection that
#' includes one of them (`c(promo, date)`, the position of the id column)
#' aborts with the message below.
#' @noRd
check_data_xregs <- function(xregs_quo, template, date_name, id_name, value_name, call) {
    used <- c(date_name, id_name, value_name)
    if (rlang::quo_is_null(xregs_quo)) {
        if (is.null(value_name)) {
            return(character())
        }
        return(setdiff(names(template), used))
    }
    all_cols <- check_data_select(xregs_quo, template, call)
    clash    <- intersect(all_cols, used)
    if (length(clash) == 0) {
        return(all_cols)
    }
    others <- template[setdiff(names(template), used)]
    xregs  <- tryCatch(check_data_select(xregs_quo, others, call), error = identity)
    if (inherits(xregs, "error") || !setequal(xregs, setdiff(all_cols, used))) {
        cli::cli_abort("{.arg .xregs} must not include the date, id or value column: {.val {clash}}.", call = call)
    }
    xregs
}

check_data_dates <- function(x, name, where = ".data", call) {
    if (inherits(x, "POSIXlt")) {
        x <- as.POSIXct(x)
    }
    if (!inherits(x, c("Date", "POSIXct"))) {
        cli::cli_abort(
            "The date column {.field {name}} of {.arg {where}} must be of class Date or POSIXct, not {.cls {class(x)[1]}}.",
            call = call
        )
    }
    x
}

check_data_ids <- function(x, name, call) {
    if (!is.atomic(x) || is.null(x)) {
        cli::cli_abort("The id column {.field {name}} must be an atomic vector, not {.cls {class(x)[1]}}.", call = call)
    }
    x
}

check_data_values <- function(x, name, call) {
    if (!is.numeric(x)) {
        cli::cli_abort("The value column {.field {name}} must be numeric, not {.cls {class(x)[1]}}.", call = call)
    }
    x
}

#' Future rows: dates, ids and regressors
#' @noRd
check_data_future <- function(f_idx, f_id, f_xregs, idx, where, call) {
    f_idx <- check_data_dates(f_idx, "date", where, call = call)
    if (inherits(idx, "Date") != inherits(f_idx, "Date")) {
        cli::cli_abort(
            "The dates of {.arg {where}} must have the class of the dates of {.arg .data} ({.cls {class(idx)[1]}}), not {.cls {class(f_idx)[1]}}.",
            call = call
        )
    }
    list(idx = f_idx, id = f_id, xregs = f_xregs)
}

check_data_flat_parts <- function(.data, date_quo, id_quo, value_quo, xregs_quo, new_data, call) {
    groups   <- dplyr::group_vars(.data)
    data     <- dplyr::ungroup(.data)
    template <- data[0, , drop = FALSE]

    date_name <- check_data_column(date_quo, template, ".date_var", call)
    id_name   <- if (rlang::quo_is_null(id_quo)) {
        if (length(groups) > 1) {
            cli::cli_abort(c(
                "{.arg .data} is grouped by {length(groups)} columns, and the id must be one grouping column.",
                i = "Pass the id column to {.arg .id_var}, or combine the keys into one column first."
            ), call = call)
        }
        if (length(groups) == 1) groups else NULL
    } else {
        check_data_column(id_quo, template, ".id_var", call)
    }
    value_name <- if (rlang::quo_is_null(value_quo)) NULL else check_data_column(value_quo, template, ".value", call)
    check_data_names(date_name, id_name, value_name, call)
    xregs <- check_data_xregs(xregs_quo, template, date_name, id_name, value_name, call)

    idx   <- check_data_dates(data[[date_name]], date_name, call = call)
    id    <- if (is.null(id_name)) NULL else check_data_ids(data[[id_name]], id_name, call)
    value <- if (is.null(value_name)) NULL else check_data_values(data[[value_name]], value_name, call)

    future <- NULL
    if (!is.null(new_data)) {
        if (!is.data.frame(new_data)) {
            cli::cli_abort("{.arg new_data} must be a data frame or NULL, not {.cls {class(new_data)[1]}}.", call = call)
        }
        new_data <- dplyr::ungroup(new_data)
        if (!date_name %in% names(new_data)) {
            cli::cli_abort("{.arg new_data} must have the date column {.field {date_name}}.", call = call)
        }
        if (!is.null(id_name) && !id_name %in% names(new_data)) {
            cli::cli_abort("{.arg new_data} must have the id column {.field {id_name}}.", call = call)
        }
        present <- intersect(xregs, names(new_data))
        future  <- check_data_future(
            f_idx   = new_data[[date_name]],
            f_id    = if (is.null(id_name)) NULL else new_data[[id_name]],
            f_xregs = as.list(new_data)[present],
            idx     = idx,
            where   = "new_data",
            call    = call
        )
    }

    list(
        idx = idx, id = id, value = value, all_ids = NULL,
        date_name = date_name, id_name = id_name, value_name = value_name,
        xregs = xregs, future = future
    )
}

check_data_nested_parts <- function(.data, date_quo, id_quo, value_quo, xregs_quo, new_data, call) {
    if (!is.null(new_data)) {
        cli::cli_abort(c(
            "{.arg new_data} must be NULL for nested data.",
            i = "The future rows of nested data come from its {.field .future_data} column."
        ), call = call)
    }
    # The id of the nesting, or the column that .id_var names when the data
    # lost the id attribute (a join onto metadata, tidyr::nest())
    id_attr <- attr(.data, "id", exact = TRUE)
    has_attr <- rlang::is_string(id_attr) && id_attr %in% names(.data)
    if (!has_attr && !rlang::quo_is_null(id_quo)) {
        id_name <- check_data_column(id_quo, .data[0, , drop = FALSE], ".id_var", call)
        if (anyDuplicated(.data[[id_name]]) > 0) {
            cli::cli_abort("The nested id {.field {id_name}} must have one row per series.", call = call)
        }
    } else {
        id_name <- rlang::try_fetch(nested_id_text(.data), error = function(e) {
            cli::cli_abort(c(
                "{.arg .data} has no nested id column.",
                i = "Name the id column with {.arg .id_var}."
            ), parent = e, call = call)
        })
    }
    if (!rlang::quo_is_null(id_quo) && has_attr) {
        sel <- tryCatch(check_data_select(id_quo, .data[0, , drop = FALSE], call), error = function(e) NULL)
        if (!identical(sel, id_name)) {
            cli::cli_abort("For nested data, {.arg .id_var} must be NULL or the nested id column {.field {id_name}}.", call = call)
        }
    }

    actual <- .data[[".actual_data"]]
    filled <- which(!vapply(actual, is.null, logical(1)))
    if (length(filled) == 0) {
        cli::cli_abort("{.arg .data} has no rows.", call = call)
    }
    template <- actual[[filled[1]]][0, , drop = FALSE]

    date_name  <- check_data_column(date_quo, template, ".date_var", call)
    value_name <- if (rlang::quo_is_null(value_quo)) NULL else check_data_column(value_quo, template, ".value", call)
    check_data_names(date_name, id_name, value_name, call)
    xregs <- check_data_xregs(xregs_quo, template, date_name, id_name, value_name, call)

    ids   <- check_data_ids(.data[[id_name]], id_name, call)
    a     <- check_data_unnest(actual, c(date_name, value_name))
    idx   <- check_data_dates(a$cols[[date_name]], date_name, call = call)
    value <- if (is.null(value_name)) NULL else check_data_values(a$cols[[value_name]], value_name, call)

    future <- NULL
    if (".future_data" %in% names(.data)) {
        f <- check_data_unnest(.data[[".future_data"]], c(date_name, xregs))
        f_idx <- f$cols[[date_name]]
        if (is.null(f_idx)) {
            if (sum(f$n) > 0) {
                cli::cli_abort("{.field .future_data} must have the date column {.field {date_name}}.", call = call)
            }
            f_idx <- idx[0]
        }
        future <- check_data_future(
            f_idx   = f_idx,
            f_id    = vctrs::vec_rep_each(ids, f$n),
            f_xregs = f$cols[intersect(xregs, names(Filter(Negate(is.null), f$cols)))],
            idx     = idx,
            where   = ".future_data",
            call    = call
        )
    }

    list(
        idx = idx, id = vctrs::vec_rep_each(ids, a$n), value = value, all_ids = ids,
        date_name = date_name, id_name = id_name, value_name = value_name,
        xregs = xregs, future = future
    )
}

#' Columns of a list of data frames, stacked
#'
#' @return A list with `n` (rows of each element) and `cols` (one stacked
#'   vector per name in `cols`, `NULL` when no element has the column;
#'   elements without it give missing values).
#' @noRd
check_data_unnest <- function(lst, cols) {
    # No R closure per series: .subset2() gives NULL for a NULL element and
    # for an element without the column
    n <- vctrs::list_sizes(unclass(lst))
    out <- lapply(cols, function(col) {
        parts <- lapply(lst, .subset2, col)
        has   <- !vapply(parts, is.null, logical(1))
        if (!any(has)) {
            return(NULL)
        }
        ptype <- vctrs::vec_ptype(parts[[which(has)[1]]])
        fill  <- !has & n > 0
        parts[fill] <- lapply(n[fill], function(k) vctrs::vec_init(ptype, k))
        vctrs::list_unchop(unname(parts), ptype = ptype)
    })
    names(out) <- cols
    list(n = unname(n), cols = out)
}


# SERIES ----

#' All checks, for all series at once
#'
#' @return A list with `keys` (the ids, sorted, or `NULL`), `cols` (the report
#'   columns) and `unknown_ids`.
#' @noRd
check_data_series <- function(p, min_n) {
    idx     <- p$idx
    n       <- length(idx)
    is_date <- inherits(idx, "Date")
    tz      <- if (is_date) "UTC" else check_data_tz(idx)

    if (is.null(p$id)) {
        keys <- NULL
        K    <- 1L
        g    <- rep(1L, n)
    } else {
        keys <- unique(if (is.null(p$all_ids)) p$id else vctrs::vec_c(p$all_ids, p$id))
        keys <- keys[order(keys, method = "radix", na.last = TRUE)]
        K    <- length(keys)
        g    <- match(p$id, keys)
    }

    u <- baseline_seconds(idx)
    w <- if (is_date) u else check_data_wall(u, tz)

    n_obs     <- tabulate(g, K)
    na_date   <- is.na(u)
    n_na_date <- tabulate(g[na_date], K)

    # Sorted distinct dates of each series
    ok  <- !na_date
    gg  <- g[ok]
    uu  <- u[ok]
    ww  <- w[ok]
    o   <- order(gg, uu, method = "radix")
    gg  <- gg[o]
    uu  <- uu[o]
    ww  <- ww[o]
    dup <- check_data_repeat(gg, uu)
    n_dup <- tabulate(gg[dup], K)
    gd <- gg[!dup]
    ud <- uu[!dup]
    wd <- ww[!dup]
    n_dates <- tabulate(gd, K)
    last    <- cumsum(n_dates)
    first   <- last - n_dates + 1L
    has     <- n_dates > 0

    start_u <- end_u <- rep(NA_real_, K)
    start_u[has] <- ud[first[has]]
    end_u[has]   <- ud[last[has]]

    # Values
    if (is.null(p$value)) {
        n_na_value <- rep(NA_integer_, K)
        constant   <- rep(NA, K)
        n_used     <- n_dates
    } else {
        v    <- as.numeric(p$value)
        na_v <- is.na(v)
        n_na_value <- tabulate(g[na_v], K)
        gv <- g[!na_v]
        vv <- v[!na_v]
        n_val <- tabulate(gv, K)
        first_v <- rep(NA_real_, K)
        first_v[rev(gv)] <- rev(vv)  # earlier rows overwrite later ones
        n_diff   <- tabulate(gv[vv != first_v[gv]], K)
        constant <- ifelse(n_val >= 2, n_diff == 0, NA)
        sel      <- ok & !na_v
        n_used   <- if (all(sel)) n_dates else check_data_n_distinct(g[sel], u[sel], K)
    }
    short <- n_used < min_n

    cal <- check_data_calendar(gd, ud, wd, n_dates, first, last, K, tz)

    # Future rows
    n_future <- rep(NA_integer_, K)
    future_overlap <- future_gap <- rep(NA, K)
    xregs_missing  <- rep(NA_character_, K)
    unknown_ids    <- NULL
    if (!is.null(p$future)) {
        f  <- p$future
        fg <- if (is.null(keys)) rep(1L, length(f$idx)) else match(f$id, keys)
        if (!is.null(keys)) {
            unknown_ids <- unique(f$id[is.na(fg)])
        }
        n_future <- tabulate(fg, K)

        fu  <- baseline_seconds(f$idx)
        # Future rows without a date count with the rows without a date
        n_na_date <- n_na_date + tabulate(fg[is.na(fu)], K)
        okf <- !is.na(fg) & !is.na(fu)
        fgo <- fg[okf]
        fuo <- fu[okf]
        future_overlap <- tabulate(fgo[fuo <= end_u[fgo]], K) > 0

        # First future date after the end of each series
        after <- which(fuo > end_u[fgo])
        f1    <- rep(NA_real_, K)
        if (length(after) > 0) {
            oa <- order(fgo[after], fuo[after], decreasing = TRUE, method = "radix")
            f1[fgo[after][oa]] <- fuo[after][oa]  # the earliest date is written last
        }
        future_gap <- check_data_future_gap(cal, f1, tz, is_date, K)

        if (length(p$xregs) > 0) {
            miss <- vapply(p$xregs, function(x) {
                col <- f$xregs[[x]]
                if (is.null(col)) {
                    return(rep(TRUE, K))
                }
                tabulate(fg[is.na(col) & !is.na(fg)], K) > 0
            }, logical(K))
            miss <- matrix(miss, nrow = K)
            xregs_missing <- check_data_paste(miss, p$xregs)
        }
    }

    issues <- check_data_paste(
        cbind(
            n_na_date > 0,
            n_dup > 0,
            cal$missing > 0,
            cal$irregular %in% TRUE,
            n_na_value > 0,
            constant %in% TRUE,
            short,
            n_future %in% 0L,
            future_overlap %in% TRUE,
            future_gap %in% TRUE,
            !is.na(xregs_missing) & nzchar(xregs_missing)
        ),
        check_data_issue_labels()
    )

    cols <- list(
        n_obs              = n_obs,
        start              = check_data_as_index(start_u, idx),
        end                = check_data_as_index(end_u, idx),
        step               = cal$step,
        calendar           = cal$calendar,
        irregular          = cal$irregular,
        n_duplicated_dates = n_dup,
        n_missing_periods  = cal$missing,
        n_na_date          = n_na_date,
        n_na_value         = n_na_value,
        constant           = constant,
        short              = short,
        n_future           = n_future,
        future_overlap     = future_overlap,
        future_gap         = future_gap,
        xregs_missing      = xregs_missing,
        issues             = issues
    )
    list(keys = keys, cols = cols, unknown_ids = unknown_ids)
}


# CALENDARS ----

#' The calendar of each series
#'
#' Takes the sorted distinct dates of all series (`gd` series, `ud` seconds,
#' `wd` wall-clock seconds; `first` and `last` index each series' dates) and
#' returns, per series, the report columns `step`, `calendar`, `irregular` and
#' `missing`, plus what the future gap check needs.
#' @noRd
check_data_calendar <- function(gd, ud, wd, n_dates, first, last, K, tz) {
    m    <- length(gd)
    two  <- n_dates >= 2

    # Spacings: date i and date i + 1 of the same series
    pi1 <- if (m < 2) integer() else which(gd[seq_len(m - 1L) + 1L] == gd[seq_len(m - 1L)])
    sg  <- gd[pi1]

    # Steps of about a day or more follow the wall clock, shorter ones the
    # elapsed time, unless the wall clock puts fewer spacings off the step
    # (bars at fixed local times every 2 or 6 hours move by an hour of
    # elapsed time at a clock change). Ties keep the elapsed time.
    du       <- ud[pi1 + 1] - ud[pi1]
    size_u   <- check_data_group_median(du, sg, K)
    use_wall <- two & size_u >= 0.95 * 86400
    sub      <- two & !use_wall
    if (any(sub) && !identical(ud, wd)) {
        dw     <- wd[pi1 + 1] - wd[pi1]
        size_w <- check_data_group_median(dw, sg, K)
        n_off_by <- function(d, s) {
            r <- d / s[sg]
            tabulate(sg[abs(r - round(r)) > 0.05 | r < 0.5], K)
        }
        use_wall <- use_wall | (sub & n_off_by(dw, size_w) < n_off_by(du, size_u))
    }
    sb       <- ifelse(use_wall[gd], wd, ud)
    ds       <- sb[pi1 + 1] - sb[pi1]
    size     <- time_snap_day(check_data_group_median(ds, sg, K))

    cal <- list(
        kind      = rep(NA_character_, K),
        step      = rep(NA_character_, K),
        calendar  = rep(NA_character_, K),
        irregular = rep(NA, K),
        missing   = rep(NA_integer_, K),
        size      = size,
        use_wall  = use_wall,
        last_u    = rep(NA_real_, K),
        last_w    = rep(NA_real_, K),
        tz        = tz
    )
    has <- n_dates > 0
    cal$last_u[has] <- ud[last[has]]
    cal$last_w[has] <- wd[last[has]]
    if (!any(two)) {
        return(cal)
    }

    # 1. Calendar months (as baseline_time_step())
    cand <- two & size >= 27 * 86400
    months <- rep(FALSE, K)
    if (any(cand)) {
        rows   <- cand[gd]
        mk     <- rep(NA_real_, m)
        mk[rows] <- check_data_month_key(floor(wd[rows] / 86400))
        sp     <- cand[sg]
        dm     <- (mk[pi1 + 1] - mk[pi1])[sp]
        k      <- check_data_group_median(dm, sg[sp], K)
        bad    <- dm < 1 | dm %% k[sg[sp]] != 0
        months <- cand & !is.na(k) & k >= 1 & tabulate(sg[sp][bad], K) == 0
        mo <- which(months)
        cal$kind[mo]      <- "months"
        cal$step[mo]      <- check_data_step_label("months", k[mo])
        cal$calendar[mo]  <- "regular"
        cal$irregular[mo] <- FALSE
        cal$missing[mo]   <- as.integer(round((mk[last[mo]] - mk[first[mo]]) / k[mo] - (n_dates[mo] - 1)))
        cal$months_k      <- k
        cal$months_last   <- rep(NA_real_, K)
        cal$months_last[mo] <- mk[last[mo]]
    }

    # 2. A grid of steps: spacings within 5% of whole steps. On a grid no two
    # dates are less than half a step apart.
    rest  <- two & !months
    ratio <- ds / size[sg]
    off   <- abs(ratio - round(ratio)) > 0.05 | ratio < 0.5
    n_off <- tabulate(sg[off], K)
    grid  <- rest & n_off <= 0.1 * (n_dates - 1)
    # Whole days at uneven spacings of less than a week that leave a weekday
    # unused (Mon/Wed/Fri, Tue/Thu) step by one day, as time_future_index()
    # continues them, so that the unused weekdays are weekly closures.
    # Weekly data with dates moved to another weekday keep the week.
    by_day <- rest & !grid & use_wall & size < 7 * 86400
    if (any(by_day)) {
        by_day <- check_data_weekdays(by_day, ds, sg, gd, wd, K)
        size[by_day]     <- 86400
        cal$size[by_day] <- 86400
        n_off[by_day]    <- 0L
        grid <- grid | by_day
    }
    if (any(grid)) {
        cal <- check_data_grid(cal, grid, gd, sb, wd, ud, pi1, sg, first, last, n_off, K)
    }

    # 3. Fixed days of the month
    dom <- rest & !grid
    if (any(dom)) {
        cal <- check_data_dom(cal, dom, gd, wd, n_dates, K)
    }
    cal
}

#' Series whose dates are whole days apart at uneven spacings
#'
#' Of the series in `cand` (dates on the wall clock), those whose spacings
#' are all whole days (within 0.01 day, for time stamps with some jitter),
#' whose spacings of at most a week have a greatest
#' common divisor of one day, and whose dates leave a weekday unused and use
#' each other weekday at least twice and in at least half of the weeks that
#' they span, as in Mon/Wed/Fri or Tue/Thu data. A weekday used less often
#' holds dates moved off their weekday (holidays in Mon/Thu data), which
#' are irregular steps, not an open weekday. Spacings `ds` belong to the
#' series `sg`, wall-clock dates `wd` to the series `gd`.
#' @noRd
check_data_weekdays <- function(cand, ds, sg, gd, wd, K) {
    days  <- ds / 86400
    sp    <- cand[sg]
    # Time stamps with some jitter (spacings within 0.01 day, about 14
    # minutes, of whole days, and at least a day) count as whole days
    # apart, as in time_future_index()
    whole <- round(days) >= 1 & abs(days - round(days)) < 0.01
    cand  <- cand & tabulate(sg[sp & !whole], K) == 0
    # No prime up to 7 divides all the spacings of at most a week
    small <- sp & whole & days <= 7
    cand  <- cand & tabulate(sg[small], K) > 0
    for (p in c(2, 3, 5, 7)) {
        cand <- cand & tabulate(sg[small & round(days) %% p != 0], K) > 0
    }
    if (!any(cand)) {
        return(cand)
    }
    # Weekdays used by each series: fewer than seven, each at least twice
    # and in at least half of the weeks spanned (dates of a series are in
    # date order)
    rows <- which(cand[gd])
    gr   <- gd[rows]
    # Whole days from the first date of the series, so that a time stamp a
    # little before midnight keeps its day
    w1   <- wd[rows][match(gr, gr)]
    day  <- floor(w1 / 86400) + round((wd[rows] - w1) / 86400) + 4  # 1970-01-01 was a Thursday
    wday <- day %% 7
    week <- (day - wday) / 7
    n_week <- rep(NA_real_, K)
    from <- !duplicated(gr)
    n_week[gr[from]] <- week[!duplicated(gr, fromLast = TRUE)] - week[from] + 1
    key  <- gr * 7 + wday
    used <- unique(key)
    n_at <- tabulate(match(key, used), length(used))
    rare <- used[n_at < 2 | n_at < n_week[(used - used %% 7) / 7] / 2]
    cand & tabulate((used - used %% 7) / 7, K) < 7 & tabulate((rare - rare %% 7) / 7, K) == 0
}

#' Missing periods and weekly closures on a grid of steps
#' @noRd
check_data_grid <- function(cal, grid, gd, sb, wd, ud, pi1, sg, first, last, n_off, K) {
    week <- 604800
    # A median step a little off a divisor of the week, from time stamps
    # with some jitter, is that divisor: 1 day, not 1 day and 106 seconds
    pw   <- week / cal$size
    snap <- grid & cal$size < week & abs(pw - round(pw)) < 0.05
    cal$size[snap] <- week / round(pw[snap])
    size <- cal$size
    gr   <- which(grid)

    # Position of each date on the grid of its series. The grid goes through
    # a date in the middle of the series, so that a stray first row off the
    # grid does not move the others by half a step. Half a step rounds up
    # (round() rounds half to even), so that dates half a step off the
    # anchor all move the same way.
    rows   <- grid[gd]
    anchor <- rep(NA_real_, K)
    anchor[gr] <- sb[(first[gr] + last[gr]) %/% 2]
    pos <- rep(NA_real_, length(gd))
    pos[rows] <- check_data_grid_pos(sb[rows], anchor[gd[rows]], size[gd[rows]])
    # Offset of the wall clock from the steps: zero for steps on the wall
    # clock, the time zone's offset for steps of elapsed time
    off <- wd - ud
    off[cal$use_wall[gd] %in% TRUE] <- 0

    sp   <- which(grid[sg])
    gsp  <- sg[sp]
    jump <- pos[pi1[sp] + 1] - pos[pi1[sp]] - 1
    jump[jump < 0] <- 0

    per_week  <- week / size
    can_close <- grid & size < week & abs(per_week - round(per_week)) < 1e-8
    per_week  <- round(per_week)
    cal$size       <- size
    cal$per_week   <- per_week
    cal$grid_anchor <- anchor

    closed   <- NULL
    n_closed <- rep(0, K)
    skipped  <- jump
    gap   <- which(jump > 0 & can_close[gsp])
    # A position is closed only when two gaps of at most a week skip it, so
    # only series with two such gaps can have closures
    learn <- jump[gap] + 1 <= per_week[gsp[gap]]
    n_learn <- tabulate(gsp[gap][learn], K)
    keep  <- n_learn[gsp[gap]] >= 2
    gap   <- gap[keep]
    if (length(gap) > 0) {
        i0   <- pi1[sp][gap]
        gaps <- list(
            g        = gsp[gap],
            n0       = pos[i0],
            J        = jump[gap],
            off_from = off[i0],
            off_to   = off[i0 + 1],
            learn    = learn[keep]
        )
        obs    <- which(rows & n_learn[gd] >= 2)
        closed <- check_data_closures(cal, gaps, per_week, gd[obs], pos[obs], off[obs], K)
        if (!is.null(closed)) {
            n_closed <- closed$n
            skipped[gap] <- gaps$J - check_data_closed_count(closed, gaps, cal, closed$listed)
            closed$listed <- NULL
        }
    }

    missing <- rep(0, K)
    if (length(sp) > 0) {
        s <- rowsum(skipped, gsp, reorder = TRUE)
        missing[as.integer(rownames(s))] <- s[, 1]
    }

    cal$kind[gr]      <- "grid"
    cal$step[gr]      <- check_data_step_label("secs", size[gr])
    cal$calendar[gr]  <- ifelse(n_closed[gr] > 0, "weekly closures", "regular")
    cal$irregular[gr] <- n_off[gr] > 0
    cal$missing[gr]   <- as.integer(round(missing[gr]))
    cal$grid_last     <- rep(NA_real_, K)
    cal$grid_last[gr] <- pos[last[gr]]
    cal$closed        <- closed
    cal$n_closed      <- n_closed
    cal
}

#' Grid position of times `x` on a grid of steps `size` through `anchor`:
#' the nearest step, and the later one at half a step
#' @noRd
check_data_grid_pos <- function(x, anchor, size) {
    floor((x - anchor) / size + 0.5)
}

#' Runs of skipped steps that share the offset of the wall clock
#'
#' A gap of `J` skipped steps after grid position `n0` covers `J %/% per_week`
#' whole weeks, which hold every position of the week once, and then the
#' steps `k1` to `J`. Those steps keep the offset of the date before the gap,
#' unless the offset changes in the gap (elapsed-time steps across a clock
#' change): then each run of steps takes its own offset, found by bisection
#' (a week of steps holds at most one change).
#'
#' @return A list with `gap` (index of the gap), `k_lo`, `k_hi` (first and
#'   last step of the run) and `off` (its offset).
#' @noRd
check_data_gap_runs <- function(cal, gaps) {
    g    <- gaps$g
    pw   <- cal$per_week[g]
    full <- gaps$J %/% pw
    k1   <- full * pw + 1
    k2   <- gaps$J
    has  <- which(k2 >= k1)
    gi   <- has
    lo   <- k1[has]
    hi   <- k2[has]
    off  <- gaps$off_from[has]
    shift <- which(gaps$off_from[has] != gaps$off_to[has])
    if (length(shift) == 0) {
        return(list(gap = gi, k_lo = lo, k_hi = hi, off = off))
    }
    # Offsets of the wall clock at step k of gap i
    at <- function(i, k) {
        t <- cal$grid_anchor[g[i]] + cal$size[g[i]] * (gaps$n0[i] + k)
        check_data_wall(t, cal$tz) - t
    }
    si   <- has[shift]
    o_lo <- at(si, lo[shift])
    o_hi <- at(si, hi[shift])
    two  <- which(o_lo != o_hi)
    off[shift] <- o_lo
    if (length(two) > 0) {
        b    <- si[two]
        a_lo <- lo[shift][two]
        a_hi <- hi[shift][two]
        o_a  <- o_lo[two]
        # Bisection: the offset at a_lo is o_a, the one at a_hi is not
        while (any(a_hi - a_lo > 1)) {
            act <- which(a_hi - a_lo > 1)
            mid <- (a_lo[act] + a_hi[act]) %/% 2
            left <- at(b[act], mid) == o_a[act]
            a_lo[act[left]]  <- mid[left]
            a_hi[act[!left]] <- mid[!left]
        }
        # The first run ends at a_lo; a second run starts at a_hi
        hi[shift][two] <- a_lo
        gi  <- c(gi, b)
        lo  <- c(lo, a_hi)
        hi  <- c(hi, k2[b])
        off <- c(off, o_hi[two])
    }
    list(gap = gi, k_lo = lo, k_hi = hi, off = off)
}

#' Position classes of offsets: the phase of the wall clock within a step
#' (zero unless a clock change moves the wall clock by part of a step) and
#' the whole steps of the offset
#' @noRd
check_data_phase <- function(off, size) {
    if (!any(off != 0)) {
        zero <- numeric(length(off))
        return(list(a = zero, phi = zero))
    }
    a   <- floor(off / size + 1e-9)
    phi <- off - a * size
    phi[abs(phi) < 1e-6 * size] <- 0
    list(a = a, phi = round(phi * 1000))
}

#' Intervals on the cycles of the series, in one coordinate
#'
#' Positions of series `g` with phase code `cl` (1 to `C`) on a cycle of
#' `period` positions take the coordinates `base[(g - 1) * C + cl] + 0` to
#' `+ period - 1`. A run of `len` positions from `q` (taken modulo the period)
#' becomes one interval, or two when it wraps.
#'
#' @return A list with `s`, `e` (interval `[s, e)`) and `row` (the run).
#' @noRd
check_data_cycle_runs <- function(key, q, len, period, base) {
    q    <- q %% period
    wrap <- q + len > period
    first_len <- ifelse(wrap, period - q, len)
    w    <- which(wrap)
    list(
        s   = c(base[key] + q, base[key[w]]),
        e   = c(base[key] + q + first_len, base[key[w]] + (q + len - period)[w]),
        row = c(seq_along(key), w)
    )
}

#' The union of the intervals of each group
#'
#' A gap across a clock change has two runs of steps, which can skip a
#' position of the wall clock twice (the hour repeated in the fall). Each gap
#' counts once for a position.
#' @noRd
check_data_union <- function(grp, s, e) {
    multi <- grp %in% grp[duplicated(grp)]
    if (!any(multi)) {
        return(list(s = s, e = e))
    }
    g  <- grp[multi]
    ms <- s[multi]
    me <- e[multi]
    o  <- order(g, ms, method = "radix")
    g  <- g[o]
    ms <- ms[o]
    me <- me[o]
    n     <- length(g)
    first <- c(TRUE, g[-1L] != g[-n])
    rank  <- cumsum(first)
    lo    <- ms[first][rank]
    # Running end within each group: the shift keeps the groups apart
    span  <- max(me - lo) + 1
    run_e <- cummax(rank * span + (me - lo)) - rank * span + lo
    prev  <- c(-Inf, run_e[-n])
    prev[first] <- -Inf
    block <- cumsum(ms > prev)
    last  <- c(block[-1L] != block[-n], TRUE)
    list(s = c(s[!multi], ms[ms > prev]), e = c(e[!multi], run_e[last]))
}

#' Intervals `[s, e)` where at least `need` intervals of `ps`, `pe` overlap
#' and no interval of `bs`, `be` does (all in one coordinate)
#' @noRd
check_data_cover <- function(ps, pe, bs, be, need = 2) {
    x <- c(ps, pe, bs, be)
    if (length(ps) == 0) {
        return(list(s = numeric(), e = numeric()))
    }
    np <- length(ps)
    nb <- length(bs)
    o  <- order(x, method = "radix")
    x  <- x[o]
    cp <- cumsum(rep(c(1, -1, 0, 0), c(np, np, nb, nb))[o])
    cb <- cumsum(rep(c(0, 0, 1, -1), c(np, np, nb, nb))[o])
    m    <- length(x)
    last <- c(x[-1L] != x[-m], TRUE)
    ux <- x[last]
    on <- which(cp[last] >= need & cb[last] == 0)
    # Every interval ends, so the last coordinate is never the start of one
    list(s = ux[on], e = ux[on + 1L])
}

#' Closed positions in the week of each series
#'
#' A position in the week (weekday and time of day) is closed when the series
#' never uses it and gaps of at most a week skip it at least twice, as in
#' `time_future_index()`. For steps that divide a day, a time of day that the
#' series never uses and that two such gaps skip is closed on every day, so
#' the nights of intraday sessions are closures after two nights. Each gap
#' counts once for a time of day, from its first day of steps.
#'
#' Positions are counted as intervals on the cycle of each series and phase
#' (`check_data_cover()`), so the work grows with the gaps and the dates,
#' not with the skipped steps.
#'
#' @param og,on,ooff Series, grid position and offset of the dates of the
#'   series that have gaps.
#' @return `NULL` when nothing is closed, else a list with the closed
#'   intervals (`s`, `e`, `len`, `cum` in the coordinate of `base`), `n`
#'   (closed positions in a week, per series), the phase codes (`phis`, `C`),
#'   `base` and `listed` (closed steps among the steps after the whole weeks
#'   of each gap).
#' @noRd
check_data_closures <- function(cal, gaps, per_week, og, on, ooff, K) {
    if (!any(gaps$learn)) {
        return(NULL)
    }
    runs <- check_data_gap_runs(cal, gaps)
    rg   <- gaps$g[runs$gap]
    size <- cal$size

    # Phase codes of the runs and of the dates
    ph_r <- check_data_phase(runs$off, size[rg])
    ph_o <- check_data_phase(ooff, size[og])
    phis <- unique(c(ph_r$phi, ph_o$phi))
    C    <- length(phis)
    key_r <- (rg - 1L) * C + match(ph_r$phi, phis)
    key_o <- (og - 1L) * C + match(ph_o$phi, phis)

    # One coordinate for all cycles: a week of positions per series and phase
    pw    <- rep(ifelse(is.na(per_week), 1, per_week + 1), each = C)
    wbase <- c(0, cumsum(pw))[seq_along(pw)]
    q_r   <- gaps$n0[runs$gap] + runs$k_lo + ph_r$a
    q_o   <- on + ph_o$a
    P_r   <- per_week[rg]
    P_o   <- per_week[og]
    len_r <- runs$k_hi - runs$k_lo + 1

    # Times of day closed on every day, for steps shorter than a day that
    # divide it: two gaps, each from its first day of steps
    D     <- ifelse(per_week > 7 & per_week %% 7 == 0, per_week / 7, NA)
    dc    <- list(s = numeric(), e = numeric())
    l_day <- which(gaps$learn[runs$gap] & !is.na(D[rg]) & runs$k_lo <= D[rg])
    if (length(l_day) > 0) {
        pd    <- rep(ifelse(is.na(D), 1, D + 1), each = C)
        dbase <- c(0, cumsum(pd))[seq_along(pd)]
        lr    <- l_day
        dlen  <- pmin(runs$k_hi[lr], D[rg[lr]]) - runs$k_lo[lr] + 1
        pos_d <- check_data_cycle_runs(key_r[lr], q_r[lr], dlen, D[rg[lr]], dbase)
        pos_d <- check_data_union(runs$gap[lr][pos_d$row], pos_d$s, pos_d$e)
        od    <- which(!is.na(D[og]))
        seen_d <- unique(dbase[key_o[od]] + q_o[od] %% D[og[od]])
        dc    <- check_data_cover(pos_d$s, pos_d$e, seen_d, seen_d + 1)
        if (length(dc$s) > 0) {
            # The same times on each day of the week
            kd  <- findInterval(dc$s, dbase)
            d_k <- D[(kd - 1L) %/% C + 1L]
            rel <- dc$s - dbase[kd]
            j   <- rep(0:6, each = length(kd))
            dc  <- list(
                s = rep(wbase[kd] + rel, 7) + j * rep(d_k, 7),
                e = rep(wbase[kd] + rel + dc$e - dc$s, 7) + j * rep(d_k, 7)
            )
        }
    }

    # Positions closed in the week, among those not closed every day
    lw     <- which(gaps$learn[runs$gap])
    pos_w  <- check_data_cycle_runs(key_r[lw], q_r[lw], len_r[lw], P_r[lw], wbase)
    pos_w  <- check_data_union(runs$gap[lw][pos_w$row], pos_w$s, pos_w$e)
    seen_w <- unique(wbase[key_o] + q_o %% P_o)
    wc     <- check_data_cover(pos_w$s, pos_w$e, c(seen_w, dc$s), c(seen_w + 1, dc$e))

    s <- c(wc$s, dc$s)
    if (length(s) == 0) {
        return(NULL)
    }
    e   <- c(wc$e, dc$e)
    o   <- order(s, method = "radix")
    s   <- s[o]
    e   <- e[o]
    len <- e - s
    kg  <- (findInterval(s, wbase) - 1L) %/% C + 1L
    closed <- list(
        s = s, e = e, len = len, cum = cumsum(len),
        n = check_data_sum_by(kg, len, K),
        phis = phis, C = C, base = wbase
    )

    # Closed steps of each gap after its whole weeks
    in_run <- check_data_closed_in(closed, key_r, q_r, len_r, P_r)
    closed$listed <- check_data_sum_by(runs$gap, in_run, length(gaps$g))
    closed
}

#' Sums of `w` in the groups 1 to `K`
#' @noRd
check_data_sum_by <- function(g, w, K) {
    out <- numeric(K)
    if (length(g) == 0) {
        return(out)
    }
    # Groups are mostly distinct here (one interval per gap or per series)
    once <- !duplicated(g)
    out[g[once]] <- w[once]
    if (!all(once)) {
        out <- out + check_data_sum_by(g[!once], w[!once], K)
    }
    out
}

#' Closed positions in runs of `len` positions from `q`, on the week cycle of
#' series and phase `key`
#' @noRd
check_data_closed_in <- function(closed, key, q, len, period) {
    if (length(key) == 0) {
        return(numeric())
    }
    r <- check_data_cycle_runs(key, q, len, period, closed$base)
    cum_at <- function(z) {
        i   <- findInterval(z, closed$s)
        out <- numeric(length(z))
        ok  <- i > 0
        j   <- i[ok]
        out[ok] <- closed$cum[j] - closed$len[j] + pmin(z[ok] - closed$s[j], closed$len[j])
        out
    }
    hit <- cum_at(r$e) - cum_at(r$s)
    check_data_sum_by(r$row, hit, length(key))
}

#' Closed steps in each gap
#'
#' @param listed Closed steps after the whole weeks of each gap, when
#'   already counted.
#' @noRd
check_data_closed_count <- function(closed, gaps, cal, listed = NULL) {
    if (is.null(listed)) {
        runs <- check_data_gap_runs(cal, gaps)
        rg   <- gaps$g[runs$gap]
        ph   <- check_data_phase(runs$off, cal$size[rg])
        cl   <- match(ph$phi, closed$phis)
        ok   <- !is.na(cl)
        hit  <- numeric(length(runs$gap))
        hit[ok] <- check_data_closed_in(
            closed,
            key    = (rg[ok] - 1L) * closed$C + cl[ok],
            q      = gaps$n0[runs$gap][ok] + runs$k_lo[ok] + ph$a[ok],
            len    = (runs$k_hi - runs$k_lo + 1)[ok],
            period = cal$per_week[rg[ok]]
        )
        listed <- check_data_sum_by(runs$gap, hit, length(gaps$g))
    }
    full <- gaps$J %/% cal$per_week[gaps$g]
    full * closed$n[gaps$g] + listed
}

#' Calendars on fixed days of the month
#' @noRd
check_data_dom <- function(cal, dom, gd, wd, n_dates, K) {
    rows <- dom[gd]
    g    <- gd[rows]
    day  <- floor(wd[rows] / 86400)
    tod  <- wd[rows] - day * 86400
    # Month, day of the month and month length of each distinct day
    du   <- unique(day)
    at   <- match(day, du)
    mk_u <- check_data_month_key(du)
    ms_u <- check_data_month_start(mk_u)
    mk   <- mk_u[at]
    mday <- (du - ms_u + 1)[at]
    mlen <- (check_data_month_start(mk_u + 1) - ms_u)[at]
    eom  <- mday == mlen

    # First and last month, first time of day (series are sorted, and so are
    # the dates in a series)
    fi <- which(c(TRUE, g[-1L] != g[-length(g)]))
    mk_first <- mk_last <- tod_first <- day_first <- day_last <- rep(NA_real_, K)
    mk_first[g[fi]]  <- mk[fi]
    tod_first[g[fi]] <- tod[fi]
    day_first[g[fi]] <- day[fi]
    mk_last[g]  <- mk
    day_last[g] <- day
    span   <- mk_last - mk_first + 1
    thr    <- pmax(2, span / 2)
    tod_ok <- tabulate(g[tod != tod_first[g]], K) == 0

    # Days of the month, and the month end, used in enough months. A month
    # end after the 28th counts only as the month end, so that the 30th of
    # April does not make the 30th a day of the calendar.
    late     <- eom & mday > 28
    by_day   <- vctrs::vec_unique(data.frame(g = g[!late], mk = mk[!late], mday = mday[!late]))
    counts   <- vctrs::vec_count(by_day[c("g", "mday")], sort = "none")
    slots    <- counts$key[counts$count >= thr[counts$key$g], , drop = FALSE]
    eom_n    <- tabulate(vctrs::vec_unique(data.frame(g = g[eom], mk = mk[eom]))$g, K)
    eom_slot <- eom_n >= thr
    n_slots  <- tabulate(slots$g[slots$mday <= 28], K) +
        (eom_slot | tabulate(slots$g[slots$mday > 28], K) > 0)

    # A day after the 28th falls on the month end of shorter months: the
    # 30th of a 15th and 30th calendar is the last day of February
    late_day <- rep(0, K)
    after_28 <- which(slots$mday > 28)
    after_28 <- after_28[order(slots$mday[after_28])]  # the largest day is written last
    late_day[slots$g[after_28]] <- slots$mday[after_28]
    on_slot <- vctrs::vec_in(data.frame(g = g, mday = mday), slots) | (eom & eom_slot[g]) |
        (eom & mday < late_day[g])
    n_on    <- tabulate(g[on_slot], K)
    accept  <- dom & span >= 3 & n_slots >= 2 & n_on >= 0.9 * n_dates & tod_ok

    no <- which(dom & !accept)
    cal$kind[no]      <- "irregular"
    cal$step[no]      <- check_data_step_label("secs", cal$size[no])
    cal$irregular[no] <- TRUE

    ac <- which(accept)
    if (length(ac) > 0) {
        slot_g   <- c(slots$g[accept[slots$g]], ac[eom_slot[ac]])
        slot_day <- c(slots$mday[accept[slots$g]], rep(32, sum(eom_slot[ac])))
        expected <- check_data_dom_count(ac, day_first[ac], day_last[ac], slot_g, slot_day, K)
        cal$kind[ac]      <- "dom"
        cal$step[ac]      <- paste(n_slots[ac], "per month")
        cal$calendar[ac]  <- "days of month"
        cal$irregular[ac] <- n_on[ac] < n_dates[ac]
        cal$missing[ac]   <- as.integer(expected - n_on[ac])
        cal$dom_g   <- slot_g
        cal$dom_day <- slot_day
    }
    cal
}

#' Dates of a days-of-month calendar between two days
#'
#' @param pg Series of each pair.
#' @param lo,hi First and last day of each pair (days since 1970-01-01).
#' @param slot_g,slot_day Days of the month of each series (32 is the month
#'   end).
#' @return The number of calendar dates from `lo` to `hi` for each pair.
#' @noRd
check_data_dom_count <- function(pg, lo, hi, slot_g, slot_day, K) {
    np <- length(pg)
    if (np == 0) {
        return(integer())
    }
    o        <- order(slot_g, slot_day)
    slot_g   <- slot_g[o]
    slot_day <- slot_day[o]
    ns       <- tabulate(slot_g, K)
    s_first  <- cumsum(ns) - ns + 1

    mk_lo <- check_data_month_key(lo)
    mk_hi <- check_data_month_key(hi)
    nm    <- pmax(mk_hi - mk_lo + 1, 0)
    nm[is.na(nm)] <- 0
    cnt   <- nm * ns[pg]
    pi    <- rep.int(seq_len(np), cnt)
    j     <- sequence(cnt) - 1
    gs    <- pg[pi]
    month <- mk_lo[pi] + j %/% ns[gs]
    sd    <- slot_day[s_first[gs] + j %% ns[gs]]
    um    <- unique(month)
    at    <- match(month, um)
    st_u  <- check_data_month_start(um)
    start <- st_u[at]
    mlen  <- (check_data_month_start(um + 1) - st_u)[at]
    # The month end (32), and a day after the 28th in a shorter month, fall
    # on the last day of the month
    day   <- pmin(sd, mlen)
    date  <- start + day - 1
    keep  <- date >= lo[pi] & date <= hi[pi]
    # Dates of a pair are listed in order, so days of the month that fall on
    # the same date are next to each other
    p <- pi[keep]
    tabulate(p[!check_data_repeat(p, date[keep])], np)
}

#' Whether future rows skip steps after the end of each series
#' @noRd
check_data_future_gap <- function(cal, f1, tz, is_date, K) {
    out <- rep(NA, K)
    known <- cal$kind %in% c("months", "grid", "dom")
    out[known] <- FALSE
    todo <- which(known & !is.na(f1))
    if (length(todo) == 0) {
        return(out)
    }
    f1_w <- rep(NA_real_, K)
    f1_w[todo] <- if (is_date) f1[todo] else check_data_wall(f1[todo], tz)

    mo <- todo[cal$kind[todo] == "months"]
    if (length(mo) > 0) {
        dm <- check_data_month_key(floor(f1_w[mo] / 86400)) - cal$months_last[mo]
        out[mo] <- dm > cal$months_k[mo]
    }

    gr <- todo[cal$kind[todo] == "grid"]
    if (length(gr) > 0) {
        base <- ifelse(cal$use_wall[gr], f1_w[gr], f1[gr])
        J    <- check_data_grid_pos(base, cal$grid_anchor[gr], cal$size[gr]) - cal$grid_last[gr] - 1
        J    <- pmax(J, 0)
        out[gr] <- J > 0
        close <- which(J > 0 & cal$n_closed[gr] > 0)
        if (length(close) > 0) {
            g    <- gr[close]
            wall <- cal$use_wall[g]
            gaps <- list(
                g        = g,
                n0       = cal$grid_last[g],
                J        = J[close],
                off_from = ifelse(wall, 0, cal$last_w[g] - cal$last_u[g]),
                off_to   = ifelse(wall, 0, f1_w[g] - f1[g])
            )
            n_closed <- check_data_closed_count(cal$closed, gaps, cal)
            out[g] <- gaps$J - n_closed > 0
        }
    }

    dm <- todo[cal$kind[todo] == "dom"]
    if (length(dm) > 0) {
        lo <- floor(cal$last_w[dm] / 86400) + 1
        hi <- floor(f1_w[dm] / 86400) - 1
        out[dm] <- check_data_dom_count(dm, lo, hi, cal$dom_g, cal$dom_day, K) > 0
    }
    out
}


# HELPERS ----

#' TRUE for each element equal to the one before it in the same group
#' @noRd
check_data_repeat <- function(g, x) {
    m <- length(g)
    if (m < 2) {
        return(rep(FALSE, m))
    }
    i <- seq_len(m - 1L)
    j <- i + 1L
    c(FALSE, g[j] == g[i] & x[j] == x[i])
}

check_data_n_distinct <- function(g, x, K) {
    o <- order(g, x, method = "radix")
    g <- g[o]
    tabulate(g[!check_data_repeat(g, x[o])], K)
}

#' Median of `x` in each of the groups 1 to `K` (`NA` for an empty group)
#' @noRd
check_data_group_median <- function(x, g, K) {
    out <- rep(NA_real_, K)
    if (length(x) == 0) {
        return(out)
    }
    o   <- order(g, x, method = "radix")
    x   <- x[o]
    n   <- tabulate(g, K)
    end <- cumsum(n)
    beg <- end - n + 1
    has <- n > 0
    lo  <- beg + (n - 1) %/% 2
    hi  <- beg + n %/% 2
    out[has] <- (x[lo[has]] + x[hi[has]]) / 2
    out
}

#' Labels of each row of a logical matrix, separated by commas
#' @noRd
check_data_paste <- function(flags, labels) {
    out <- rep("", nrow(flags))
    for (j in seq_along(labels)) {
        hit <- which(flags[, j] %in% TRUE)
        out[hit] <- ifelse(nzchar(out[hit]), paste0(out[hit], ", ", labels[j]), labels[j])
    }
    out
}

check_data_tz <- function(idx) {
    tz <- attr(idx, "tzone")
    if (is.null(tz)) "" else tz[[1]]
}

#' Wall-clock seconds of instants in a time zone
#'
#' @param u Seconds since 1970-01-01 UTC.
#' @return Seconds since 1970-01-01 on the wall clock of `tz` (local date and
#'   time read as if they were UTC).
#' @noRd
check_data_wall <- function(u, tz) {
    if (tz %in% c("UTC", "GMT", "Etc/UTC", "Etc/GMT", "UCT", "Etc/UCT", "Zulu", "Etc/Zulu")) {
        return(u)
    }
    check_data_once(u, function(u) {
        lt <- as.POSIXlt(.POSIXct(u, tz = tz))
        y  <- lt$year + 1900
        days <- 365 * (y - 1970) + (y - 1969) %/% 4 - (y - 1901) %/% 100 + (y - 1601) %/% 400 + lt$yday
        days * 86400 + lt$hour * 3600 + lt$min * 60 + lt$sec
    })
}

#' Apply an elementwise function once per distinct value
#'
#' The series of a panel usually share their dates, so long vectors repeat a
#' few values.
#' @noRd
check_data_once <- function(x, f) {
    if (length(x) > 1000) {
        ux <- unique(x)
        if (length(ux) <= length(x) / 2) {
            return(f(ux)[match(x, ux)])
        }
    }
    f(x)
}

#' Months since year 0 of days since 1970-01-01
#' @noRd
check_data_month_key <- function(days) {
    check_data_once(days, function(days) {
        lt <- as.POSIXlt(structure(as.numeric(days), class = "Date"))
        (lt$year + 1900) * 12 + lt$mon
    })
}

#' First day (days since 1970-01-01) of a month key
#' @noRd
check_data_month_start <- function(mk) {
    check_data_once(mk, check_data_month_start_of)
}

check_data_month_start_of <- function(mk) {
    y    <- mk %/% 12
    mon  <- mk %% 12
    leap <- (y %% 4 == 0 & y %% 100 != 0) | y %% 400 == 0
    cum  <- c(0, 31, 59, 90, 120, 151, 181, 212, 243, 273, 304, 334)[mon + 1] + (leap & mon >= 2)
    365 * (y - 1970) + (y - 1969) %/% 4 - (y - 1901) %/% 100 + (y - 1601) %/% 400 + cum
}

#' Seconds back to the class of the date column
#' @noRd
check_data_as_index <- function(u, idx) {
    if (inherits(idx, "Date")) {
        structure(u / 86400, class = "Date")
    } else {
        .POSIXct(u, tz = attr(idx, "tzone"))
    }
}

#' Readable time steps
#'
#' @param unit "months" or "secs" (as in `baseline_time_step()`).
#' @param size Months or seconds per step.
#' @return Labels such as "1 month", "3 months", "1 year", "1 day",
#'   "30 minutes" or "14.5 days".
#' @noRd
check_data_step_label <- function(unit, size) {
    unit <- rep_len(unit, length(size))
    # Label each distinct step once
    key  <- paste(unit, size)
    uniq <- !duplicated(key)
    if (!all(uniq)) {
        labels <- check_data_step_label(unit[uniq], size[uniq])
        return(labels[match(key, key[uniq])])
    }
    out  <- rep(NA_character_, length(size))
    num  <- function(x) {
        vapply(x, function(v) format(signif(v, 3), scientific = FALSE, drop0trailing = TRUE, trim = TRUE), character(1))
    }
    word <- function(n, w) {
        txt <- num(n)
        paste(txt, ifelse(txt == "1", w, paste0(w, "s")))
    }

    mo <- which(unit == "months" & !is.na(size))
    yr <- mo[size[mo] %% 12 == 0]
    mm <- setdiff(mo, yr)
    out[yr] <- word(size[yr] / 12, "year")
    out[mm] <- word(size[mm], "month")

    se <- which(unit == "secs" & !is.na(size))
    s  <- size[se]
    w  <- ifelse(
        s %% 604800 == 0, "week",
        ifelse(s %% 86400 == 0 | s >= 86400, "day",
        ifelse(s %% 3600 == 0 | s >= 3600, "hour",
        ifelse(s %% 60 == 0 | s >= 60, "minute", "second")))
    )
    div <- c(week = 604800, day = 86400, hour = 3600, minute = 60, second = 1)[w]
    out[se] <- word(s / div, w)
    out
}


# PRINT ----

#' Summary lines of the print method (cli calls, captured by cli_fmt())
#' @noRd
check_data_summary <- function(x) {
    id_var <- attr(x, "id_var")
    ids    <- if (!is.null(id_var) && id_var %in% names(x)) x[[id_var]] else NULL
    n      <- nrow(x)

    cli::cli_rule(left = "Data check")
    vars <- c(date = attr(x, "date_var"), id = id_var, value = attr(x, "value_var"))
    vars_txt <- paste(paste0(names(vars), ": ", vars), collapse = ", ")
    n_rows <- sum(x$n_obs)
    cli::cli_text("{n} series, {n_rows} row{?s} ({vars_txt})")

    if (n > 0) {
        cal <- x$calendar
        cal[is.na(cal)] <- "undetermined"
        lev <- c("regular", "weekly closures", "days of month", "undetermined")
        tab <- table(factor(cal, levels = lev))
        tab <- tab[tab > 0]
        cal_txt <- paste(paste(as.integer(tab), names(tab)), collapse = ", ")

        steps <- sort(table(x$step), decreasing = TRUE)
        step_txt <- if (length(steps) == 0) {
            ""
        } else if (length(steps) == 1) {
            paste0(" Step: ", names(steps), ".")
        } else {
            paste0(" Steps: ", paste0(names(steps), " (", as.integer(steps), ")", collapse = ", "), ".")
        }
        cli::cli_text("Calendars: {cal_txt}.{step_txt}")
    }
    if (isTRUE(attr(x, "future")) && "n_future" %in% names(x)) {
        n_future <- sum(x$n_future, na.rm = TRUE)
        cli::cli_text("Future rows: {n_future}")
    }

    has <- nzchar(x$issues)
    if (any(!has)) {
        n_ok <- sum(!has)
        cli::cli_alert_success("{n_ok} series without issues")
    }
    if (any(has)) {
        n_bad <- sum(has)
        cli::cli_alert_danger("{n_bad} series with issues")
        # Whole labels only: "short" must not match inside another label
        padded <- paste0(", ", x$issues, ",")
        for (lab in check_data_issue_labels()) {
            hit <- grepl(paste0(", ", lab, ","), padded, fixed = TRUE)
            if (any(hit)) {
                n_hit   <- sum(hit)
                ids_txt <- if (is.null(ids)) "" else paste0(" (", check_data_id_text(ids[hit]), ")")
                cli::cli_li("{lab}: {n_hit} series{ids_txt}")
            }
        }
    }

    unknown <- attr(x, "unknown_ids")
    if (length(unknown) > 0) {
        n_unknown   <- length(unknown)
        unknown_txt <- check_data_id_text(unknown)
        cli::cli_alert_warning("{n_unknown} id{?s} in the future data {?has/have} no history: {unknown_txt}")
    }
    if (any(has) && !is.null(ids)) {
        hint <- 'dplyr::filter(x, issues != "")'
        cli::cli_alert_info("Rows with issues: {.code {hint}}")
    }
    invisible()
}

#' The first five ids, then how many more
#' @noRd
check_data_id_text <- function(ids) {
    v <- as.character(ids)
    v[is.na(v)] <- "NA"
    if (length(v) > 5) {
        v <- c(v[1:5], paste("and", length(v) - 5, "more"))
    }
    paste(v, collapse = ", ")
}
