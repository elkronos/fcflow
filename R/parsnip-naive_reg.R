

#' General interface for NAIVE forecast models
#'
#' `naive_reg()` creates a _specification_ of a NAIVE or seasonal NAIVE (SNAIVE) model.
#'
#' @param mode The model mode. The only value is "regression".
#' @param id The name of the column that identifies each series in panel data, as
#'  a string (for example "id"). You cannot tune it.
#' @param seasonal_period SNAIVE only. The seasonal period: `"auto"` (the default), a number of
#'  rows such as `12`, or a time-based phrase such as `"1 year"`.
#'  See Fit Details below.
#'
#' @return A parsnip model specification of class `naive_reg`.
#'
#' @details
#' Choose an engine with `set_engine()`. Without it, the engine is "naive":
#'
#'  - "naive": NAIVE forecast
#'  - "snaive": Seasonal NAIVE forecast
#'
#' @section Engine Details:
#'
#' __naive__
#'
#' The engine uses [naive_fit_impl()]. It repeats the last observation of each series.
#'
#' - For a series that ends with missing values, it uses the last non-missing value.
#'   `fit_xy()` and a workflow with a recipe also warn. The formula interface of
#'   `fit()` drops those rows first, so you get no warning.
#' - It ignores `seasonal_period`.
#'
#' __snaive__
#'
#' The engine uses [snaive_fit_impl()]. It repeats the last season of each series,
#' with `seasonal_period` observations per season.
#'
#' - Seasonal positions come from the dates, so rows missing from the data do not
#'   shift the season.
#' - Each position uses its most recent non-missing value, with a warning if that
#'   value comes from before the last season. The formula interface of `fit()` drops rows
#'   with a missing outcome, so there the last season ends at the last non-missing value.
#'   A position with no value, for example in a
#'   series shorter than one season, forecasts `NA` with a warning.
#' - Each in-sample fitted value is the value one season earlier, or `NA` if that row is
#'   missing. Calibration uses these values for dates inside the training data.
#'
#' Some series are regular in rows but not in calendar time. Their seasonal positions
#' follow the order of the dates instead. The engine checks each series of
#' a panel on its own, and uses row order if:
#'
#' - more than 10% of the spacings are not whole multiples of the median spacing,
#'   as in semi-monthly or dekadal data, or
#' - gaps recur in every season, as weekends do in business-day data, nights in intraday
#'   data and Sundays in a 6-day week. `seasonal_period` rows then span more than 1.25
#'   times `seasonal_period` median spacings. Smaller recurring gaps need at least three
#'   seasons of data to be detected.
#'
#' The earliest `new_data` date of such a series takes the position after its last
#' training date. A row missing from its last season shifts the season, so keep that row
#' (a holiday, for example) with a missing value. The formula interface of `fit()` drops
#' such rows; `fit_xy()` and a workflow with a recipe keep them.
#'
#' @section Fit Details:
#'
#' __Dates__
#'
#' Include a date or date-time column as a predictor, for example
#' `fit(y ~ date)`.
#'
#
#' __Panel data__
#'
#' Set `id` to the column that identifies each series, and include that column as
#' a predictor:
#'
#'  - `naive_reg(id = "series_id")` names the column.
#'  - `fit(y ~ date + series_id)` supplies it.
#'
#' __Seasonal period (snaive)__
#'
#' Set `seasonal_period` to one of:
#'
#' - `"auto"`: the usual season of the time scale, such as 12 for monthly
#'   and 7 for daily data. A series with fewer than three such cycles gets the
#'   next shorter period (3 for monthly data), or 1 when that is too long as well.
#'   Yearly data gets 1, and half-yearly data 2.
#' - A number of rows, such as `12` for a yearly season in monthly data.
#' - A time-based phrase, such as `"1 year"` or `"12 months"`, which gives 12 for
#'   monthly data. `"daily"`, `"weekly"` and `"yearly"` also work.
#' - `1` or `"none"`: no seasonality.
#'
#' A season is a whole number of observations, so fcflow rounds the period.
#'
#' In panel data, `"auto"` or a phrase counts the dates of all series together, as series with
#' gaps complete each other. Monthly series are counted by month, also when some have the first
#' and others the last day. Series on different days, such as Mondays and Tuesdays, are counted
#' separately. One period applies to all series, so the model warns when these counts differ.
#'
#' __Regressors__
#'
#' These models are univariate. They ignore predictors other than the date and
#' `id` columns.
#'
#' @seealso [parsnip::fit.model_spec()], [parsnip::set_engine()]
#'
#' @examples
#' library(dplyr)
#' library(parsnip)
#' library(rsample)
#' library(timetk)
#'
#' # Data
#' m750 <- m4_monthly %>% filter(id == "M750")
#' m750
#'
#' # Split data 80/20
#' splits <- initial_time_split(m750, prop = 0.8)
#'
#' # NAIVE
#'
#' # Model spec
#' model_spec <- naive_reg() %>%
#'     set_engine("naive")
#'
#' # Fit
#' model_fit <- model_spec %>%
#'     fit(log(value) ~ date, data = training(splits))
#' model_fit
#'
#' # Seasonal naive
#'
#' # Model spec
#' model_spec <- naive_reg(
#'         id = "id",
#'         seasonal_period = 12
#'     ) %>%
#'     set_engine("snaive")
#'
#' # Fit
#' model_fit <- model_spec %>%
#'     fit(log(value) ~ date + id, data = training(splits))
#' model_fit
#'
#' @export
naive_reg <- function(mode = "regression",
                      id = NULL,
                      seasonal_period = NULL
                      ) {

    args <- list(
        id               = rlang::enquo(id),
        seasonal_period  = rlang::enquo(seasonal_period)
    )

    parsnip::new_model_spec(
        "naive_reg",
        args     = args,
        eng_args = NULL,
        mode     = mode,
        method   = NULL,
        engine   = "naive"
    )

}

#' @export
print.naive_reg <- function(x, ...) {
    cat("Naive Forecast Model Specification (", x$mode, ")\n\n", sep = "")
    parsnip::model_printer(x, ...)

    if(!is.null(x$method$fit$args)) {
        cat("Model fit template:\n")
        print(parsnip::show_call(x))
    }

    invisible(x)
}

#' @export
#' @importFrom stats update
update.naive_reg <- function(object, parameters = NULL,
                             id = NULL, seasonal_period = NULL,
                             fresh = FALSE, ...) {

    eng_args <- parsnip::update_engine_parameters(object$eng_args, fresh, ...)

    if (!is.null(parameters)) {
        parameters <- parsnip::check_final_param(parameters)
    }

    args <- list(
        id               = rlang::enquo(id),
        seasonal_period  = rlang::enquo(seasonal_period)
    )

    args <- parsnip::update_main_parameters(args, parameters)

    if (fresh) {
        object$args <- args
        object$eng_args <- eng_args
    } else {
        null_args <- purrr::map_lgl(args, parsnip::null_value)
        if (any(null_args))
            args <- args[!null_args]
        if (length(args) > 0)
            object$args[names(args)] <- args
        if (length(eng_args) > 0)
            object$eng_args[names(eng_args)] <- eng_args
    }

    parsnip::new_model_spec(
        "naive_reg",
        args     = object$args,
        eng_args = object$eng_args,
        mode     = object$mode,
        method   = NULL,
        engine   = object$engine
    )
}


#' @export
#' @importFrom parsnip translate
translate.naive_reg <- function(x, engine = x$engine, ...) {
    if (is.null(engine)) {
        message("Used `engine = 'naive'` for translation.")
        engine <- "naive"
    }
    x <- parsnip::translate.default(pin_spec_args(x), engine, ...)

    x
}


# NAIVE ----

naive_dots_info <- c(i = "{.fn naive_reg} has no engine arguments. Its options are {.arg id} and {.arg seasonal_period}.")

#' Low-level NAIVE fit function
#'
#' @param x A data frame of predictors, including a date or date-time column.
#' @param y A numeric vector of values to fit.
#' @param id The name of the column that identifies each series, as a string, or `NULL`.
#' @param seasonal_period Not used. Present for consistency with SNAIVE.
#' @param ... Not used. Arguments here give a warning.
#'
#' @keywords internal
#' @export
naive_fit_impl <- function(x, y, id = NULL, seasonal_period = "auto", ...) {

    use_dots(rlang::enquos(...), fn = "naive_fit_impl", info = naive_dots_info)

    # X & Y
    # Expect outcomes  = vector
    # Expect predictor = data.frame
    outcome    <- y
    predictor  <- x

    # INDEX & PERIOD
    # Determine Period, Index Col, and Index
    index_tbl <- parse_index_from_data(predictor)
    # period    <- parse_period_from_index(index_tbl, seasonal_period)
    idx_col   <- names(index_tbl)
    idx       <- timetk::tk_index(index_tbl)
    check_reserved_columns(id, c("value", ".last"))
    check_reserved_columns(idx_col, "value")

    # VALUE COLUMN
    value_tbl <- tibble::tibble(value = y)

    # PREPARE GROUPS
    is_grouped <- FALSE
    id_tbl     <- NULL
    if (!is.null(id)) {
        is_grouped <- TRUE
        id_tbl <- x %>% dplyr::select(dplyr::all_of(id))
    }

    constructed_tbl <- dplyr::bind_cols(id_tbl, index_tbl, value_tbl)

    # Last non-missing value of each series (the last row when all are
    # missing). A trailing NA would otherwise make every forecast NA.
    if (is_grouped) {
        constructed_tbl <- constructed_tbl %>%
            dplyr::group_by(!! rlang::sym(id))
    }
    naive_model <- constructed_tbl %>%
        dplyr::arrange(dplyr::pick(dplyr::all_of(idx_col)), .by_group = TRUE) %>%
        dplyr::mutate(.last = dplyr::row_number() == dplyr::n()) %>%
        dplyr::filter(!is.na(value) | all(is.na(value))) %>%
        dplyr::slice_tail(n = 1) %>%
        dplyr::ungroup()

    n_skipped <- sum(!naive_model$.last)
    naive_model$.last <- NULL
    if (n_skipped > 0) {
        cli::cli_warn(c(
            "NAIVE: {n_skipped} series end{?s/} with missing values.",
            i = "Forecasts use the last non-missing value of each series."
        ))
    }

    # RETURN A NEW FCFLOW BRIDGE

    # Class - Add a class for the model
    class <- "naive_fit_impl"

    # Models - Insert model_1 and model_2 into a list
    models <- list(
        model_1 = naive_model
    )

    # Data - Start with index tbl and add .actual, .fitted, and .residuals columns
    # In-sample fitted value: the previous value of the same series
    fitted_values <- baseline_lag_fitted(y, idx, id = id_tbl[[id]], lag = 1)

    data <- index_tbl %>%
        dplyr::mutate(
            .actual    =  .env$y,
            .fitted    =  .env$fitted_values,
            .residuals = .actual - .fitted
        )

    # Extras - Pass on transformation recipe
    extras <- list(
        id                = id,
        idx_column        = idx_col,
        value_column      = "value",
        id_values         = if (is_grouped) id_tbl[[id]] else NULL,  # matches stored rows to ids in calibration
        is_grouped        = is_grouped
    )

    # Model Description - Gets printed to describe the high-level model structure
    desc <- "NAIVE"

    # Create new model
    fcflow::new_fc_bridge(
        class  = class,
        models = models,
        data   = data,
        extras = extras,
        desc   = desc
    )

}

#' @export
print.naive_fit_impl <- function(x, ...) {
    cat(x$desc)
    cat("\n")
    cat("--------")
    cat("\nModel: \n")
    print(x$models$model_1)
    invisible(x)
}

#' Bridge prediction function for NAIVE models
#'
#' @inheritParams parsnip::predict.model_fit
#'
#' @keywords internal
#' @export
naive_predict_impl <- function(object, new_data) {

    # PREPARE INPUTS
    model           <- object$models$model_1
    id              <- object$extras$id
    idx_col         <- object$extras$idx_col
    is_grouped      <- object$extras$is_grouped

    if (!is_grouped) {
        h     <- nrow(new_data)
        preds <- rep(model$value, h)
    } else {
        lookup_tbl <- model %>%
            dplyr::select(- (!! idx_col))

        preds <- new_data %>%
            dplyr::select(!! rlang::sym(id), !! rlang::sym(idx_col)) %>%
            dplyr::left_join(lookup_tbl, by = id) %>%
            dplyr::pull(value)
    }

    return(preds)

}


#' @export
predict.naive_fit_impl <- function(object, new_data, ...) {
    naive_predict_impl(object, new_data, ...)
}

# SNAIVE ----

#' Low-level SNAIVE fit function
#'
#' @param x A data frame of predictors, including a date or date-time column.
#' @param y A numeric vector of values to fit.
#' @param id The name of the column that identifies each series, as a string, or `NULL`.
#' @param seasonal_period The seasonal period: `"auto"`, a number of rows, or a
#'  time-based phrase such as `"2 weeks"`.
#' @param ... Not used. Arguments here give a warning.
#'
#' @keywords internal
#' @export
snaive_fit_impl <- function(x, y, id = NULL, seasonal_period = "auto", ...) {

    use_dots(rlang::enquos(...), fn = "snaive_fit_impl", info = naive_dots_info)

    # X & Y
    # Expect outcomes  = vector
    # Expect predictor = data.frame
    outcome    <- y
    predictor  <- x

    # INDEX & PERIOD
    # Determine Period, Index Col, and Index
    index_tbl <- parse_index_from_data(predictor)
    period    <- parse_snaive_period(index_tbl, seasonal_period, group = series_ids(predictor, id))
    idx_col   <- names(index_tbl)
    idx       <- timetk::tk_index(index_tbl)
    check_reserved_columns(id, c("value", ".last", ".slot"))
    check_reserved_columns(idx_col, c("value", ".last", ".grp"))

    # VALUE COLUMN
    value_tbl <- tibble::tibble(value = y)

    # PREPARE GROUPS
    is_grouped <- FALSE
    id_tbl     <- NULL
    if (!is.null(id)) {
        is_grouped <- TRUE
        id_tbl <- x %>% dplyr::select(dplyr::all_of(id))
    }

    constructed_tbl <- dplyr::bind_cols(id_tbl, index_tbl, value_tbl)

    # Seasonal positions come from dates, not row counts, so missing rows
    # (for example dropped by na.omit) do not shift the season. Series placed
    # by row order (see baseline_time_step()) are the exception: a row missing
    # from their last season, including one that na.omit dropped, shifts it.
    # Each position takes the most recent non-missing value at that position.
    step   <- baseline_time_step(idx, group = if (is_grouped) id_tbl[[id]] else NULL, period = period)
    season <- snaive_season(constructed_tbl, id = id, idx_col = idx_col, period = period, step = step)
    snaive_model <- season$model

    # RETURN A NEW FCFLOW BRIDGE

    # Class - Add a class for the model
    class <- "snaive_fit_impl"

    # Models - Insert model_1 and model_2 into a list
    models <- list(
        model_1 = snaive_model
    )

    # Data - Start with index tbl and add .actual, .fitted, and .residuals columns
    # In-sample fitted value: the value one season earlier in the same series,
    # placed by the same seasonal offsets as the forecast
    fitted_values <- snaive_lag_fitted(
        y, idx, group = if (is_grouped) id_tbl[[id]] else NULL, period = period, step = step
    )

    data <- index_tbl %>%
        dplyr::mutate(
            .actual    =  .env$y,
            .fitted    =  .env$fitted_values,
            .residuals = .actual - .fitted
        )

    # Extras - Pass on transformation recipe
    extras <- list(
        id                = id,
        idx_column        = idx_col,
        value_column      = "value",
        id_values         = if (is_grouped) id_tbl[[id]] else NULL,  # matches stored rows to ids in calibration
        is_grouped        = is_grouped,
        period            = period,
        step              = step,         # time step used to place dates in the season
        last_index        = season$last   # last training date of each series
    )

    # Model Description - Gets printed to describe the high-level model structure
    desc <- glue::glue("SNAIVE [{period}]")

    # Create new model
    fcflow::new_fc_bridge(
        class  = class,
        models = models,
        data   = data,
        extras = extras,
        desc   = desc
    )

}

# The season is a whole number of rows. A period such as 52.18 is rounded, as
# adam_reg() does.
parse_snaive_period <- function(index_tbl, seasonal_period, group = NULL) {

    valid <- length(seasonal_period) == 1 && !is.na(seasonal_period)
    if (valid) {
        period <- round(parse_period(index_tbl, seasonal_period, group))
        valid  <- is.finite(period) && period >= 1
    }
    if (!valid) {
        period_text <- paste(deparse(seasonal_period), collapse = " ")
        cli::cli_abort(c(
            "{.arg seasonal_period} must be a single number of at least 1, {.val auto}, {.val none} or a time-based phrase such as {.val 1 year}.",
            "x" = "Got {.code {period_text}}."
        ))
    }
    period
}

#' @export
print.snaive_fit_impl <- function(x, ...) {
    cat(x$desc)
    cat("\n")
    cat("--------")
    cat("\nModel: \n")
    print(x$models$model_1)
    invisible(x)
}

#' Bridge prediction function for SNAIVE models
#'
#' @inheritParams parsnip::predict.model_fit
#'
#' @keywords internal
#' @export
snaive_predict_impl <- function(object, new_data) {

    # PREPARE INPUTS
    model           <- object$models$model_1
    id              <- object$extras$id
    idx_col         <- object$extras$idx_column
    is_grouped      <- object$extras$is_grouped

    # Fits from before seasonal positions were stored: repeat the stored
    # season in date order within each id, so the forecast does not depend
    # on the row order of new_data
    if (is.null(object$extras$step)) {
        if (!is_grouped) {
            preds <- recycle_in_date_order(model$value, new_data, idx_col)
        } else {
            preds <- make_grouped_predictions(model, new_data, id_col = id, idx_col = idx_col)
        }
        return(preds)
    }

    snaive_season_predict(
        model      = model,
        new_data   = new_data,
        id         = if (is_grouped) id else NULL,
        idx_col    = idx_col,
        period     = object$extras$period,
        step       = object$extras$step,
        last_index = object$extras$last_index
    )

}

#' @export
predict.snaive_fit_impl <- function(object, new_data, ...) {
    snaive_predict_impl(object, new_data, ...)
}


# SERIES OF A PANEL ----

# The series of each row, or NULL without a valid `id` column
series_ids <- function(x, id) {
    if (is.character(id) && length(id) == 1 && id %in% names(x)) x[[id]] else NULL
}

# RESERVED NAMES ----

# The stored model has columns of its own next to the id and date columns
check_reserved_columns <- function(columns, reserved, call = rlang::caller_env()) {
    clash <- intersect(columns, reserved)
    if (length(clash) > 0) {
        cli::cli_abort(c(
            "The id or date column cannot be named {.val {clash}}, which the model uses itself.",
            i = "Rename the column before fitting."
        ), call = call)
    }
    invisible(NULL)
}

# SNAIVE SEASON HELPERS ----

# Time step of a date index, from the spacing of dates within each series
# of `group` (never across series, whose dates can use different anchors such
# as month starts and month ends). Monthly, quarterly and yearly data step by
# calendar months (their length in days varies); other data by the median
# spacing in seconds. Series whose dates are regular in rows but not in
# calendar time (see snaive_gap_calendar()) place seasonal positions by the
# order of their dates: the step is "rows" when every series does, and
# otherwise `rows_ids` lists the ids of the series that do. The step is also
# "rows" when no series has two dates to measure it from.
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

# TRUE when the sorted dates `d` of one series are regular in rows but not
# in calendar time, so seasonal positions must follow row order:
# - more than 10% of the spacings are not whole multiples of the step
#   `size` (semi-monthly or dekadal data, whose spacings vary from 8 to 17
#   days), or
# - `period` consecutive rows span a median of more than 1.25 * `period`
#   steps, because gaps recur in every season (weekends in business-day
#   data, nights in intraday bars), or
# - the series has at least 3 * `period` rows and rows `period` apart
#   span the same number of steps more often than the date `period` steps
#   before a date is present, because a smaller gap recurs in every season
#   (Sundays in a 6-day week, 21 hourly bars a day).
# A series with no more than `period` rows uses row order when more than 10%
# of its spacings exceed 1.5 steps. Occasional missing rows (for example
# dropped by na.omit) keep date positions.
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

# TRUE when the series `grp` places seasonal positions by row order
snaive_uses_rows <- function(step, grp) {
    identical(step$unit, "rows") || (!is.null(step$rows_ids) && isTRUE(grp %in% step$rows_ids))
}

baseline_seconds <- function(x) {
    if (inherits(x, "Date")) as.numeric(x) * 86400 else as.numeric(x)
}

# Whole time steps from `ref` to `idx`
baseline_step_offset <- function(idx, ref, step) {
    # New data can have date-times for a model of dates, or the other way round
    if (!same_date_type(idx, ref)) {
        dates <- comparable_dates(idx, ref)
        # For steps of whole days, the time of day does not count
        if (identical(step$unit, "months") || step$size >= 86400) {
            dates <- lapply(dates, function(x) x - as.numeric(x) %% 1)
        }
        idx <- dates[[1]]
        ref <- dates[[2]]
    }
    if (identical(step$unit, "months")) {
        a <- as.POSIXlt(idx)
        b <- as.POSIXlt(ref)
        delta <- (a$year * 12 + a$mon) - (b$year * 12 + b$mon)
    } else {
        delta <- baseline_seconds(idx) - baseline_seconds(ref)
    }
    as.integer(round(delta / step$size))
}

# Seasonal offset of the dates of one series: whole steps after `ref`, its
# last training date. For a series placed by row order (`rows = TRUE`) the
# offset follows the order of the dates instead: in the training data
# (`fit = TRUE`) the last date has offset 0 and earlier dates count back from
# it, and in new data the first date has offset 1.
snaive_offset <- function(idx, ref, step, fit = FALSE, rows = identical(step$unit, "rows")) {
    if (rows) {
        rank <- dplyr::dense_rank(idx)
        if (fit) {
            rank <- rank - dplyr::n_distinct(idx, na.rm = TRUE)
        }
        return(rank)
    }
    baseline_step_offset(idx, ref, step)
}

# In-sample SNAIVE fitted values: the value of each row's series `period`
# seasonal offsets earlier (see snaive_offset()). A missing row does not shift
# the season: a row whose date one season earlier has no row gets NA. For a
# series placed by row order this is the value `period` rows earlier.
snaive_lag_fitted <- function(value, idx, group = NULL, period, step) {
    n      <- length(value)
    period <- as.integer(period)
    if (is.null(group)) group <- rep(1L, n)
    grp    <- match(group, unique(group))  # NA ids form one series
    offset <- rep(NA_integer_, n)
    for (rows in split(seq_len(n), grp)) {
        d <- idx[rows]
        if (all(is.na(d))) next
        offset[rows] <- snaive_offset(
            d, max(d, na.rm = TRUE), step, fit = TRUE,
            rows = snaive_uses_rows(step, group[rows[1]])
        )
    }
    key  <- ifelse(is.na(offset), NA_character_, paste(grp, offset))
    prev <- match(paste(grp, offset - period), key)
    prev[is.na(offset)] <- NA_integer_
    as.numeric(value)[prev]
}

# Seasonal slot (1 to period) of a date that is `offset` steps after the last
# training date: slot 1 is the first step after it. A missing offset gives
# a missing slot, which indexes one NA per row.
snaive_slot <- function(offset, period) {
    period <- as.integer(period)
    pos    <- as.integer(offset) %% period
    pos[!is.na(pos) & pos == 0L] <- period
    pos
}

# Builds the stored season: `period` rows per series in slot order, each with
# the most recent non-missing value at that seasonal position
snaive_season <- function(data, id, idx_col, period, step) {

    period  <- as.integer(period)
    grp_col <- if (is.null(id)) NULL else id

    data$.grp <- if (is.null(grp_col)) 1L else data[[grp_col]]

    last_tbl <- data %>%
        dplyr::summarise(
            .last = max(.data[[idx_col]], na.rm = TRUE),
            .by   = dplyr::all_of(".grp")
        )

    values_tbl <- data %>%
        dplyr::left_join(last_tbl, by = ".grp") %>%
        dplyr::mutate(
            .offset = snaive_offset(.data[[idx_col]], .data$.last, .env$step, fit = TRUE,
                                    rows = snaive_uses_rows(.env$step, .data$.grp[1])),
            .by     = dplyr::all_of(".grp")
        ) %>%
        dplyr::filter(!is.na(.data$value), !is.na(.data$.offset)) %>%
        dplyr::mutate(.slot = snaive_slot(.data$.offset, .env$period)) %>%
        # Latest row per series and slot. A grouped slice_max() evaluates once
        # per series and slot, which is slow for many series or long seasons.
        # arrange() sorts stably, so of tied rows the first one stays.
        dplyr::arrange(.data$.grp, .data$.slot, dplyr::desc(.data$.offset)) %>%
        dplyr::distinct(dplyr::across(dplyr::all_of(c(".grp", ".slot"))), .keep_all = TRUE) %>%
        dplyr::select(dplyr::all_of(c(".grp", ".slot", ".offset", idx_col, "value")))

    # Every slot of every series, missing ones with NA
    model <- tidyr::expand_grid(.grp = last_tbl$.grp, .slot = seq_len(period)) %>%
        dplyr::left_join(values_tbl, by = c(".grp", ".slot")) %>%
        dplyr::arrange(.data$.grp, .data$.slot)

    # The last season covers offsets -(period - 1) to 0; slot s sits at
    # offset s - period
    n_empty  <- sum(is.na(model$value))
    n_filled <- sum(!is.na(model$value) & model$.offset < model$.slot - period)
    if (n_filled > 0) {
        cli::cli_warn(c(
            "SNAIVE: {n_filled} value{?s} in the last season {?is/are} missing.",
            i = "Forecasts use the most recent earlier value at the same seasonal position."
        ))
    }
    if (n_empty > 0) {
        cli::cli_warn(c(
            "SNAIVE: {n_empty} seasonal position{?s} {?has/have} no value in the training data, for example in a series shorter than one season.",
            i = "Forecasts at positions without a value are NA."
        ))
    }

    if (is.null(grp_col)) {
        model <- model %>% dplyr::select(dplyr::all_of(c(idx_col, "value")))
        last  <- last_tbl$.last
    } else {
        model[[grp_col]] <- model$.grp
        model <- model %>% dplyr::select(dplyr::all_of(c(grp_col, idx_col, "value")))
        last  <- last_tbl
        last[[grp_col]] <- last$.grp
        last  <- last %>% dplyr::select(dplyr::all_of(c(grp_col, ".last")))
    }

    list(model = model, last = last)
}

# Forecasts from the stored season, placing each new_data row by its date
snaive_season_predict <- function(model, new_data, id, idx_col, period, step, last_index) {

    period <- as.integer(period)

    if (is.null(id)) {
        offset <- snaive_offset(new_data[[idx_col]], last_index, step)
        return(model$value[snaive_slot(offset, period)])
    }

    lookup_tbl <- model %>%
        dplyr::mutate(.slot = dplyr::row_number(), .by = dplyr::all_of(id)) %>%
        dplyr::select(dplyr::all_of(c(id, ".slot", "value")))

    new_data %>%
        dplyr::select(dplyr::all_of(c(id, idx_col))) %>%
        dplyr::left_join(last_index, by = id) %>%
        dplyr::mutate(
            .slot = snaive_slot(snaive_offset(.data[[idx_col]], .data$.last, .env$step,
                                              rows = snaive_uses_rows(.env$step, .data[[id]][1])), .env$period),
            .by   = dplyr::all_of(id)
        ) %>%
        dplyr::left_join(lookup_tbl, by = c(id, ".slot")) %>%
        dplyr::pull(.data$value)
}
