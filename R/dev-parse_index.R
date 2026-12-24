#' Developer Tools for parsing date and date-time information
#'
#' These functions are designed to assist developers in extending the `fcflow`
#' package.
#'
#' @param data A data frame
#' @param period A period to calculate from the time index. Numeric values are returned as-is.
#'  "auto" guesses a numeric value from the index. A time-based phrase (e.g. "7 days") calculates
#'  the number of timestamps that typically occur within the time-based phrase.
#'
#' @return
#' - parse_index_from_data(): Returns a tibble containing the date or date-time column.
#' - parse_period_from_index(): Returns the numeric period from a tibble containing the index.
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

    idx <- NULL
    tryCatch({
        # Try to get a period from a user-provided index
        idx_col <- timetk::tk_get_timeseries_variables(data)[1]
        idx     <- data %>% timetk::tk_index() # Will generate an error if no time series index
    }, error = function(e) {
        rlang::abort("No date or date-time variable provided. Please supply a date or date-time variable as a predictor.")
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

    period <- switch_period(period)

    # If character, parse period / If numeric, pass over
    tryCatch({
        if (is.character(period)) {
            period <- tolower(period)
            if (period != "none") {
                idx     <- data %>% timetk::tk_index()
                period  <- unique(idx) %>% sort() %>% index_frequency(period)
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
# one counts.
index_frequency <- function(idx, period) {

    if (!inherits(idx, c("Date", "POSIXct")) || length(idx) <= 1) {
        return(timetk::tk_get_frequency(idx, period, message = TRUE))
    }

    count_rows <- function(unit) {
        bucket <- lubridate::floor_date(idx, unit)
        n      <- tabulate(match(bucket, unique(bucket)))
        if (length(n) >= 3) stats::median(n[-c(1, length(n))]) else max(n)
    }
    inform <- function(freq, unit) {
        message("frequency = ", freq, " observations per ", unit)
        freq
    }

    if (period != "auto") return(inform(count_rows(period), period))

    # "auto" follows timetk's time scale template: the usual period of the time
    # scale, or the next shorter one with fewer than three cycles of data
    template <- timetk::get_tk_time_scale_template()
    row      <- match(timetk::tk_get_timeseries_summary(idx)$scale, template$time_scale)
    for (unit in template$frequency[row + 0:1]) {
        if (is.na(unit)) next
        freq <- count_rows(unit)
        if (length(idx) >= 3 * freq) return(inform(freq, unit))
    }
    message("frequency = 1 (Number of observations insufficient for higher frequencies.")
    1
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

    n_missing <- sum(round(spans[gaps]) - 1)
    rlang::warn(c(
        paste0("The training data skips ", n_missing, " period(s), the first after ", format(idx[gaps[1]]), "."),
        "x" = "The model treats the rows as consecutive periods, so the season and trend after a gap are shifted.",
        "i" = "`fit()` with a formula drops the rows with a missing outcome. Use a workflow with a recipe or `fit_xy()` to keep them, or fill the gaps, for example with `timetk::pad_by_time()` and `timetk::ts_impute_vec()`."
    ), class = "fc_skipped_periods")
    invisible(NULL)
}

switch_period <- function(period) {
    # timetk and lubridate do not count in several weeks
    if (is.character(period) && grepl("^\\s*[0-9]+\\s+weeks?\\s*$", period, ignore.case = TRUE)) {
        n_weeks <- as.integer(gsub("[^0-9]", "", period))
        if (n_weeks > 1) return(paste(7 * n_weeks, "days"))
    }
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
