

#' General Interface for NAIVE Forecast Models
#'
#' `naive_reg()` is a way to generate a _specification_ of a NAIVE, SNAIVE or
#'  drift model before fitting and allows the model to be created using
#'  different packages.
#'
#' @param mode A single character string for the type of model.
#'  The only possible value for this model is "regression".
#' @param id An optional quoted column name (e.g. "id") for
#'  identifying multiple time series (i.e. panel data). It names a column,
#'  so it cannot be tuned.
#' @param seasonal_period SNAIVE only. A seasonal frequency. Uses "auto" by default.
#'  A character phrase of "auto" or time-based phrase of "2 weeks"
#'  can be used if a date or date-time variable is provided.
#'  See Fit Details below.
#'
#'
#' @details
#'
#' The data given to the function are not saved and are only used
#'  to determine the _mode_ of the model. For `naive_reg()`, the
#'  mode will always be "regression".
#'
#' The model can be created using the `fit()` function using the
#'  following _engines_:
#'
#'  - "naive" (default) - Performs a NAIVE forecast
#'  - "snaive" - Performs a Seasonal NAIVE forecast
#'  - "drift" - Performs a random walk with drift forecast
#'
#'
#' @section Engine Details:
#'
#' __naive (default engine)__
#'
#' - The engine uses [naive_fit_impl()]
#' - The NAIVE implementation uses the last observation and forecasts this value forward.
#'   When a series ends with missing values, it uses the last non-missing
#'   value and warns.
#' - The `id` can be used to distinguish multiple time series contained in
#'   the data
#' - The `seasonal_period` is not used but provided for consistency with the SNAIVE
#'   implementation
#'
#' __snaive__
#'
#' - The engine uses [snaive_fit_impl()]
#' - The SNAIVE implementation uses the last seasonal series in the data
#'   and forecasts this sequence of observations forward
#' - The `id` can be used to distinguish multiple time series contained in
#'   the data
#' - The `seasonal_period` is used to determine how far back to define the repeated
#'   series. This can be a numeric value (e.g. 28) or a period (e.g. "1 month")
#' - Seasonal positions come from the dates, so rows missing from the data do
#'   not shift the season, and each forecast is placed by its own date. Each
#'   position uses the most recent non-missing value at that position, with a
#'   warning when it comes from before the last season. Positions with no value
#'   at all (for example in a series shorter than one season) forecast `NA`,
#'   with a warning. The in-sample fitted values, which calibration uses for
#'   dates inside the training data, are placed the same way: each is the
#'   value one season earlier, or `NA` when that row is missing.
#' - Seasonal positions follow the order of the dates instead for a series
#'   that is regular in rows but not in calendar time: more than 10% of its
#'   spacings are not whole multiples of its step (semi-monthly or dekadal
#'   data), or gaps recur in every season, as weekends do in
#'   business-day data, nights in intraday data and Sundays in a 6-day week.
#'   Gaps count as recurring when `seasonal_period` consecutive dates span
#'   more than 1.25 times `seasonal_period` steps, or, in a series with at
#'   least three seasons, when dates `seasonal_period` rows apart are the
#'   same number of steps apart more often than the date `seasonal_period`
#'   steps before a date is present. Such gaps must also
#'   come from closures in the week: weekdays or times of day that the
#'   series never uses, and that gaps of at most a week skip at least twice,
#'   must account for at least half of the periods those gaps skip, so rows
#'   missing at random keep date positions, and so does a series whose step
#'   does not divide a week, such as weekly data. This holds for series of
#'   at least four weeks that lack up to about 60% of their periods; in
#'   shorter series, or with more missing, a weekday or hour can be missed
#'   in every week by chance and look closed, and the series then follows
#'   row order. The step is the median spacing, or the spacing of one
#'   period when rows missing at random raise the median: every spacing is
#'   a whole number of such periods, and at least one in ten is one
#'   period. In a panel, the series whose own step is that spacing must
#'   hold at least half of the spacings, so a panel that mixes frequencies
#'   (weekly series with a daily one) keeps the median spacing, while a
#'   new series with two or three dates does not change the step of daily
#'   series that lack rows at random. A series with no two dates one step apart
#'   that is regular on its own (a monthly series, or one every two days,
#'   in a daily panel) follows row order, so give its future dates at its
#'   own step; one at uneven spacings, such as every 2 to 4 days, keeps
#'   date positions. Time
#'   stamps with some jitter, such as bars a second off the hour, are put
#'   on the grid of their step first. Each series of a panel is checked on
#'   its own. The earliest
#'   `new_data` date of such a series takes the position after its last
#'   training date. A row missing from its last season shifts the season, so
#'   keep such rows (a holiday, for example) with a missing value: the
#'   formula interface of `fit()` drops them, while `fit_xy()` and a workflow
#'   with a recipe keep them.
#'
#' __drift__
#'
#' - The engine uses [drift_fit_impl()]
#' - The drift method (a random walk with drift) forecasts each series from
#'   its last value along the average change per time step: the drift is the
#'   difference between the last and the first value divided by the number
#'   of time steps between them, and the forecast `h` steps after the last
#'   date is the last value plus `h` times the drift. On a complete series it
#'   matches `forecast::rwf(drift = TRUE)`. The in-sample fitted value of a
#'   row is the value of its series one step earlier plus the drift over that
#'   step, where the step of a series is the smallest spacing of its dates (a
#'   quarter in quarterly data), or `NA` when that row is missing.
#' - The `id` can be used to distinguish multiple time series contained in
#'   the data. Each series gets its own drift and its own time step, so in a
#'   panel it gets the drift and forecasts that it gets alone, also next to
#'   series of another frequency.
#' - Time steps come from the dates of each series. Monthly, quarterly and
#'   yearly data count calendar months, so their drift is per month and any
#'   number of missing months leaves it unchanged. A series counts as such
#'   when its dates fall in different calendar months, consecutive dates are
#'   less than 34.5 days apart per calendar month between them, and its
#'   first and last dates are at least 28.5 days apart per calendar month
#'   between them (28 for two dates in consecutive months), so 28-day
#'   periods (13 a year) and 5-week cycles do not. Other series, these
#'   included, step by the median spacing of their dates (or the spacing of
#'   one period when rows missing at random raise the median, as in the
#'   snaive engine), or follow the
#'   order of their dates in calendars that are regular in rows but not in
#'   calendar time (business days, 6-day weeks, intraday sessions,
#'   semi-monthly and dekadal data), as in the snaive engine; there,
#'   occasional missing rows do not change the drift. Rows missing at random
#'   from other data keep date steps, with the limits given for the snaive
#'   engine. Each
#'   forecast is placed by its own date, so `new_data` with gaps or rows out
#'   of date order gets the right values. In a calendar placed by row order,
#'   the earliest `new_data` date of a series is one step after its last
#'   training date. The engine argument `period` (default "auto", the
#'   frequency that [timetk::tk_get_frequency()] finds on the dates of each
#'   series) only helps tell such calendars from occasional missing rows.
#' - Missing values are left out: the drift uses the first and the last
#'   non-missing value. A series that ends with missing values is forecast
#'   from its last non-missing value, counting the steps from its date, with
#'   a warning. A series with fewer than two dates with a value has no drift:
#'   its forecasts are `NA`, with a warning.
#' - The drift has no season, so `seasonal_period` is not used: values other
#'   than `NULL`, "auto", "none" and 1 abort.
#'
#' @section Fit Details:
#'
#' __Date and Date-Time Variable__
#'
#' It's a requirement to have a date or date-time variable as a predictor.
#' The `fit()` interface accepts date and date-time features and handles them internally.
#'
#' - `fit(y ~ date)`
#'
#
#' __ID features (Multiple Time Series, Panel Data)__
#'
#'  The `id` parameter is populated using the `fit()` or `fit_xy()` function:
#'
#'  _ID Example:_ Suppose you have 3 features:
#'
#'  1. `y` (target)
#'  2. `date` (time stamp),
#'  3. `series_id` (a unique identifier that identifies each time series in your data).
#'
#'  The `series_id` can be passed to the `naive_reg()` using
#'  `fit()`:
#'
#'  - `naive_reg(id = "series_id")` specifies that the `series_id` column should be used
#'    to identify each time series.
#'  - `fit(y ~ date + series_id)` will pass `series_id` on to the underlying
#'    naive, snaive or drift functions.
#'
#' __Seasonal Period Specification (snaive)__
#'
#' The period can be non-seasonal (`seasonal_period = 1 or "none"`) or
#' yearly seasonal (e.g. For monthly time stamps, `seasonal_period = 12`, `seasonal_period = "12 months"`, or `seasonal_period = "yearly"`).
#' There are 3 ways to specify:
#'
#' 1. `seasonal_period = "auto"`: A seasonal period is selected based on the periodicity of the data (e.g. 12 if monthly)
#' 2. `seasonal_period = 12`: A numeric frequency. For example, 12 is common for monthly data
#' 3. `seasonal_period = "1 year"`: A time-based phrase. For example, "1 year" would convert to 12 for monthly data.
#'
#' The "auto" period and phrases count every period of the step from the
#' first date to the last, so rows missing at random do not lower them: a
#' daily series with one in ten days missing keeps a period of 7. Series that
#' follow the order of their dates count their dates instead (5 for business
#' days).
#'
#' __External Regressors (Xregs)__
#'
#' These models are univariate. No xregs are used in the modeling process.
#'
#'
#' @seealso `fit.model_spec()`, `set_engine()`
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
#' # Split Data 80/20
#' splits <- initial_time_split(m750, prop = 0.8)
#'
#' # ---- NAIVE ----
#'
#' # Model Spec
#' model_spec <- naive_reg() %>%
#'     set_engine("naive")
#'
#' # Fit Spec
#' model_fit <- model_spec %>%
#'     fit(log(value) ~ date, data = training(splits))
#' model_fit
#'
#'
#' # ---- SEASONAL NAIVE ----
#'
#' # Model Spec
#' model_spec <- naive_reg(
#'         id = "id",
#'         seasonal_period = 12
#'     ) %>%
#'     set_engine("snaive")
#'
#' # Fit Spec
#' model_fit <- model_spec %>%
#'     fit(log(value) ~ date + id, data = training(splits))
#' model_fit
#'
#'
#' # ---- DRIFT ----
#'
#' # Model Spec
#' model_spec <- naive_reg(id = "id") %>%
#'     set_engine("drift")
#'
#' # Fit Spec
#' model_fit <- model_spec %>%
#'     fit(log(value) ~ date + id, data = training(splits))
#' model_fit
#'
#' @references Hyndman, R. J. and Athanasopoulos, G. (2021). Forecasting:
#'  Principles and Practice, 3rd edition, section 5.2. OTexts.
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
        engine   = NULL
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
    x <- parsnip::translate.default(x, engine, ...)

    x
}


# Called by parsnip before each fit (fit(), fit_xy(), workflows, tuning and
# refits). parsnip drops the arguments that an engine does not register
# without a message, so the drift engine checks seasonal_period here.
#' @exportS3Method parsnip::check_args
check_args.naive_reg <- function(object, call = rlang::caller_env()) {
    if (identical(object$engine, "drift")) {
        drift_check_spec(object, call = call)
    }
    NextMethod()
}

# The drift has no season: a seasonal_period other than unset, "auto",
# "none" or 1 contradicts it. A tuning placeholder is left to parsnip.
drift_check_spec <- function(object, call = rlang::caller_env()) {
    v <- rlang::eval_tidy(object$args$seasonal_period)
    no_season <- is.null(v) || is.language(v) ||
        (is.character(v) && length(v) == 1 && tolower(v) %in% c("auto", "none")) ||
        (is.numeric(v) && length(v) == 1 && isTRUE(v == 1))
    if (!no_season) {
        rlang::abort(
            c(
                "The \"drift\" engine forecasts a trend without a season, so it does not use `seasonal_period`.",
                x = paste0("`seasonal_period = ", deparse1(v), "` contradicts this model."),
                i = "Leave it unset (or \"none\"), or use the \"snaive\" engine for a seasonal naive forecast."
            ),
            class = "fc_drift_args",
            call  = call
        )
    }
    invisible(object)
}


# NAIVE ----

#' Low-Level NAIVE Forecast
#'
#' @param x A dataframe of xreg (exogenous regressors)
#' @param y A numeric vector of values to fit
#' @param id An optional ID feature to identify different time series. Should be a quoted name.
#' @param seasonal_period Not used for NAIVE forecast but here for consistency with SNAIVE
#' @param ... Not currently used
#'
#' @keywords internal
#' @export
naive_fit_impl <- function(x, y, id = NULL, seasonal_period = "auto", ...) {


    # X & Y
    # Expect outcomes  = vector
    # Expect predictor = data.frame
    predictor  <- x

    # INDEX
    # Determine Index Col and Index
    index_tbl <- parse_index_from_data(predictor)
    idx_col   <- names(index_tbl)
    idx       <- timetk::tk_index(index_tbl)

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

#' Bridge prediction function for NAIVE Models
#'
#' @inheritParams parsnip::predict.model_fit
#' @param ... Not used.
#'
#' @keywords internal
#' @export
naive_predict_impl <- function(object, new_data, ...) {

    # PREPARE INPUTS
    model           <- object$models$model_1
    id              <- object$extras$id
    idx_col         <- object$extras$idx_column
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

#' Low-Level SNAIVE Forecast
#'
#' @param x A dataframe of xreg (exogenous regressors)
#' @param y A numeric vector of values to fit
#' @param id An optional ID feature to identify different time series. Should be a quoted name.
#' @param seasonal_period The seasonal period to forecast into the future
#' @param ... Not currently used
#'
#' @keywords internal
#' @export
snaive_fit_impl <- function(x, y, id = NULL, seasonal_period = "auto", ...) {


    # X & Y
    # Expect outcomes  = vector
    # Expect predictor = data.frame
    predictor  <- x

    # INDEX & PERIOD
    # Determine Period, Index Col, Index and the time step of the season
    index_tbl <- parse_index_from_data(predictor)
    idx_col   <- names(index_tbl)
    idx       <- timetk::tk_index(index_tbl)
    period_step <- snaive_period_step(
        index_tbl, seasonal_period, group = if (!is.null(id)) x[[id]] else NULL
    )
    period    <- period_step$period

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
    step   <- period_step$step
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

# Seasonal period of SNAIVE and the time step that places dates in the
# season (see baseline_time_step()). A character period ("auto", or a phrase
# such as "1 week") comes from timetk::tk_get_frequency() on the complete
# calendar of the step from the first date to the last, not on the observed
# dates: rows missing at random lower the number of dates per week, so a
# daily series with one in ten days missing would get a period of 6 days.
# Series placed by row order keep the period of their dates (5 for business
# days), and so do numeric periods, "none", and calendars more than 20
# times as long as the dates (mostly missing). The step found with the
# period of the dates stays: it places the dates by date, and a step found
# again with the longer period could take rows missing at random from a
# six-day week for closures and count a week of six rows as seven.
snaive_period_step <- function(index_tbl, seasonal_period, group = NULL) {
    idx  <- timetk::tk_index(index_tbl)
    auto <- is.character(seasonal_period) && length(seasonal_period) == 1 &&
        !identical(tolower(seasonal_period), "none")
    if (!auto) {
        period <- parse_period_from_index(index_tbl, seasonal_period)
        return(list(period = period, step = baseline_time_step(idx, group = group, period = period)))
    }
    # The message of timetk::tk_get_frequency() is shown for the period kept
    said   <- list()
    period <- withCallingHandlers(
        parse_period_from_index(index_tbl, seasonal_period),
        message = function(m) {
            said[[length(said) + 1]] <<- m
            invokeRestart("muffleMessage")
        }
    )
    step <- baseline_time_step(idx, group = group, period = period)
    full <- snaive_full_calendar(idx, step)
    if (!is.null(full)) {
        full_period <- parse_period_from_index(tibble::tibble(date = full), seasonal_period)
        if (!isTRUE(all.equal(full_period, period))) {
            # The step stays: it places the dates by date, so the period
            # counts every step of the calendar
            period <- full_period
        }
        return(list(period = period, step = step))
    }
    for (m in said) message(m)
    list(period = period, step = step)
}

# Every date of the step `step` from the first date of `idx` to the last:
# whole months from the first month for a step in months, the step in
# seconds otherwise. NULL for row order, for dates under a whole number of
# days apart (Date data), and when the calendar is more than 20 times as
# long as the distinct dates.
snaive_full_calendar <- function(idx, step) {
    idx <- idx[!is.na(idx)]
    if (identical(step$unit, "rows") || length(idx) < 2) {
        return(NULL)
    }
    lo <- min(idx)
    hi <- max(idx)
    if (identical(step$unit, "months")) {
        n  <- baseline_step_offset(hi, lo, step) + 1
        lt <- as.POSIXlt(lo)
        lo <- as.Date(sprintf("%04d-%02d-01", lt$year + 1900, lt$mon + 1))
        by <- paste(step$size, "months")
    } else {
        n  <- floor((baseline_seconds(hi) - baseline_seconds(lo)) / step$size + 1e-8) + 1
        by <- step$size
        if (inherits(idx, "Date")) {
            if (step$size %% 86400 != 0) {
                return(NULL)
            }
            by <- step$size / 86400
        }
    }
    if (n > 20 * length(unique(idx))) {
        return(NULL)
    }
    seq(lo, by = by, length.out = n)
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

#' Bridge prediction function for SNAIVE Models
#'
#' @inheritParams parsnip::predict.model_fit
#' @param ... Not used.
#'
#' @keywords internal
#' @export
snaive_predict_impl <- function(object, new_data, ...) {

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

# DRIFT ----

#' Low-Level Drift Forecast
#'
#' Fits the drift method (a random walk with drift) for the "drift" engine of
#' [naive_reg()]. Each series is forecast from its last value along the
#' average change per time step between its first and last values.
#'
#' The time step of each series comes from its own dates: one calendar month
#' for monthly, quarterly and yearly data (dates in different calendar
#' months, consecutive dates less than 34.5 days apart per month between
#' them, first and last dates at least 28.5 days apart per month between
#' them, or 28 for two dates), else the step that the "snaive" engine uses:
#' the median spacing of the dates, or their order for calendars that are
#' regular in rows but not in calendar time (business days, 6-day weeks,
#' intraday sessions, semi-monthly and dekadal data).
#' With the first value `y[1]` at step `t[1]` and the last value `y[n]` at
#' step `t[n]` (missing values left out), the drift is
#' `b = (y[n] - y[1]) / (t[n] - t[1])`. The forecast for a date `h` steps
#' after `t[n]` is `y[n] + h * b`. With `s` the smallest number of steps
#' between two dates of the series (3 in quarterly data), the in-sample
#' fitted value of a row is the value `s` steps earlier plus `s * b` (`NA`
#' when that row or its value is missing). On a complete series this is
#' `forecast::rwf(drift = TRUE)`.
#'
#' @param x A data frame of predictors: a date or date-time column, and the
#'  `id` column for a panel. Other columns (external regressors) are ignored.
#' @param y A numeric vector of values to fit.
#' @param id An optional ID feature to identify different time series. Should be a quoted name.
#' @param period Seasonal period used only to tell calendars whose gaps recur
#'  in every season (business days, intraday sessions) from occasional
#'  missing rows. "auto" (default) uses the frequency that
#'  [timetk::tk_get_frequency()] finds on the dates of each series; a number
#'  or a time-based phrase such as "1 week" can be given with
#'  `set_engine("drift", period = ...)`.
#' @param ... Not used. Any argument here, such as a misspelled engine
#'  argument, gives a warning.
#'
#' @return A `drift_fit_impl` bridge (see [new_fc_bridge()]). Its model has
#'  one row per series: the last training date, the last non-missing value
#'  (`value`), the steps from the last training date back to that value's date
#'  (`offset`, 0 when the series ends with a value, negative otherwise) and the
#'  drift per step (`slope`, per month for a series stepped in months, `NA`
#'  for a series with fewer than two dates with a value). A state column
#'  whose name the id or date column already has gets a leading dot
#'  (`.value` for an id column named `value`). Its data hold the one-step
#'  fitted values.
#'
#' @references Hyndman, R. J. and Athanasopoulos, G. (2021). Forecasting:
#'  Principles and Practice, 3rd edition, section 5.2. OTexts.
#'
#' @keywords internal
#' @export
drift_fit_impl <- function(x, y, id = NULL, period = "auto", ...) {

    engine_dots(
        rlang::enquos(...), fn = "drift_fit_impl", engine = "drift", model = "naive_reg",
        takes = "which takes {.arg period}."
    )

    # INDEX
    index_tbl <- parse_index_from_data(x)
    idx_col   <- names(index_tbl)
    idx       <- timetk::tk_index(index_tbl)
    y         <- as.numeric(y)

    # GROUPS
    is_grouped <- !is.null(id)
    group      <- if (is_grouped) dplyr::pull(x, dplyr::all_of(id)) else NULL

    # TIME STEP of each series, and the position of each row on it: 0 for the
    # last date of its series, negative before it (see time_horizon_index())
    steps  <- drift_time_steps(idx, group = group, period = period)
    offset <- steps$offset

    fit <- drift_series(y, idx, group, offset)

    # The state follows the id and date columns. A state column whose name
    # the id or date column already has gets a leading dot.
    state <- tibble::tibble(value = fit$value, offset = fit$offset, slope = fit$slope)
    clash <- names(state) %in% c(id, idx_col)
    names(state)[clash] <- paste0(".", names(state)[clash])
    model <- dplyr::bind_cols(tibble::tibble(!! idx_col := fit$last_date), state)
    if (is_grouped) {
        model <- tibble::add_column(model, !! id := fit$keys, .before = 1)
    }

    data <- index_tbl %>%
        dplyr::mutate(
            .actual    = .env$y,
            .fitted    = .env$fit$fitted,
            .residuals = .actual - .fitted
        )

    extras <- list(
        id           = id,
        idx_column   = idx_col,
        value_column = "value",
        id_values    = if (is_grouped) group else NULL,  # matches stored rows to ids in calibration
        is_grouped   = is_grouped,
        steps        = steps$steps,                       # time steps used to place dates
        step_of      = steps$step_of                      # the step of each series (model row)
    )

    new_fc_bridge(
        class  = "drift_fit_impl",
        models = list(model_1 = model),
        data   = data,
        extras = extras,
        desc   = "DRIFT"
    )
}

#' @export
print.drift_fit_impl <- function(x, ...) {
    cat(x$desc)
    cat("\n")
    cat("--------")
    cat("\nModel: \n")
    print(x$models$model_1)
    invisible(x)
}

#' Bridge prediction function for drift models
#'
#' Places each row of `new_data` by its date: `h` time steps after the last
#' training date of its series, the forecast is the last value plus the
#' drift times the steps from that value's date. Rows of a series placed by
#' the order of its dates count steps in date order, the earliest date of
#' `new_data` being one step after the last training date.
#'
#' @param object A `drift_fit_impl` bridge, the `fit` element of a fitted
#'  model.
#' @param new_data A data frame with the date column (and the id column of a
#'  panel).
#' @param ... Not used.
#'
#' @keywords internal
#' @export
drift_predict_impl <- function(object, new_data, ...) {

    model   <- object$models$model_1
    extras  <- object$extras
    idx_col <- extras$idx_column
    idx     <- new_data[[idx_col]]
    value   <- model[[bridge_state_col("value", extras)]]
    offset  <- model[[bridge_state_col("offset", extras)]]
    slope   <- model[[bridge_state_col("slope", extras)]]

    # Model row of the series of each row: NA for an id without training data
    k <- if (isTRUE(extras$is_grouped)) {
        match(dplyr::pull(new_data, dplyr::all_of(extras$id)), model[[extras$id]])
    } else {
        rep(1L, length(idx))
    }

    # Steps from the last training date of each row's series, on its step
    h <- rep(NA_integer_, length(idx))
    j <- extras$step_of[k]
    for (step_j in unique(j[!is.na(j)])) {
        rows    <- which(j == step_j)
        h[rows] <- time_horizon_index(
            idx[rows], extras$steps[[step_j]], ref = model[[idx_col]][k[rows]], group = k[rows]
        )
    }
    value[k] + slope[k] * (h - offset[k])
}

#' @export
predict.drift_fit_impl <- function(object, new_data, ...) {
    drift_predict_impl(object, new_data, ...)
}

# Seasonal period that baseline_time_step() uses to recognise calendars with
# gaps in every season, or NULL when it cannot be found: the frequency that
# timetk::tk_get_frequency() finds on the distinct dates of one series
drift_period <- function(idx, period = "auto") {
    if (is.numeric(period)) {
        return(period)
    }
    dates <- sort(unique(idx[!is.na(idx)]))
    if (length(dates) < 2) {
        return(NULL)
    }
    tryCatch(
        timetk::tk_get_frequency(dates, period = period, message = FALSE),
        error = function(e) NULL
    )
}

# Seasonal period of each series (1 to k) that drift_period() finds on the
# dates of that series alone, for all series at once (NA where it gives
# NULL). `d` holds the distinct dates of the series in date order, `s` their
# series (the dates of a series together) and `spacing` the median spacing
# of each series in seconds. For period "auto" this follows
# timetk::tk_get_frequency(): the median spacing gives the time scale (as
# xts::periodicity() labels it), the period is the median number of dates
# per unit of the frequency that timetk's time scale template gives that
# scale (a week for daily data), per unit of the scale below when the series
# has fewer than three such periods, and 1 when it still has fewer. Other
# periods, and units that lubridate::floor_date() cannot use, call
# drift_period() one series at a time.
drift_periods <- function(d, s, k, spacing, period = "auto") {
    out <- rep(NA_real_, k)
    n   <- tabulate(s, nbins = k)
    has <- which(n >= 2)
    if (is.numeric(period)) {
        out[unique(s)] <- period
        return(out)
    }
    one_by_one <- function(series) {
        vapply(series, function(i) {
            p <- drift_period(d[s == i], period)
            if (is.null(p)) NA_real_ else as.numeric(p)
        }, numeric(1))
    }
    auto <- is.character(period) && length(period) == 1 && identical(tolower(period), "auto")
    if (!auto) {
        out[has] <- one_by_one(has)
        return(out)
    }

    # Median number of dates per unit of time, for the series with a unit
    # (one per series, NA to skip). Series whose unit fails go to `failed`.
    failed <- integer()
    per_unit <- function(unit) {
        res <- rep(NA_real_, k)
        for (u in unique(stats::na.omit(unit[has]))) {
            series <- has[unit[has] %in% u]
            rows   <- which(s %in% series)
            med <- tryCatch({
                b   <- baseline_seconds(lubridate::floor_date(d[rows], unit = u))
                ss  <- s[rows]
                mm  <- length(rows)
                new <- c(TRUE, ss[-1] != ss[-mm] | b[-1] != b[-mm])
                drift_group_median(diff(c(which(new), mm + 1L)), ss[new], k)
            }, error = function(e) NULL)
            if (is.null(med)) {
                failed <<- c(failed, series)
            } else {
                res[series] <- med[series]
            }
        }
        res
    }

    template <- timetk::get_tk_time_scale_template()
    at    <- rep(NA_integer_, k)
    at[has] <- match(drift_time_scale(spacing[has]), template$time_scale)
    freq  <- per_unit(template$frequency[at])
    low   <- which(!is.na(freq) & n < 3 * freq)
    below <- rep(NA_character_, k)
    below[low] <- template$frequency[ifelse(at[low] > 1, at[low] - 1L, NA_integer_)]
    freq[low] <- per_unit(below)[low]  # NA without a scale below
    freq[!is.na(freq) & n < 3 * freq] <- 1
    out[has] <- freq[has]
    failed <- unique(failed)
    out[failed] <- one_by_one(failed)
    out
}

# Time scale of a median spacing in seconds, as xts::periodicity() labels
# it (timetk::tk_get_timeseries_summary() reports that label as its scale)
drift_time_scale <- function(p) {
    scale <- rep("year", length(p))
    scale[p <= 7948800] <- "quarter"
    scale[p <= 2678400] <- "month"
    scale[p <= 604800]  <- "week"
    scale[p == 86400]   <- "day"
    scale[p < 86400]    <- "hour"
    scale[p < 3600]     <- "minute"
    scale[p < 60]       <- "second"
    scale
}

# Time step of each series for the drift, taken from the dates of that
# series alone, so that each series of a panel gets the step it gets alone.
# Monthly, quarterly and yearly data step by one calendar month: the drift
# is per month, any number of missing months leaves it unchanged, and every
# date is a whole number of steps from the last one. Other series step by
# the median spacing of their dates (the spacing of one period when rows
# missing at random raise the median, see time_base_spacing()), or by row
# order in calendars that are regular in rows but not in calendar time, as
# baseline_time_step() finds for the series alone with its own seasonal
# period. Series with fewer than
# two dates step by rows. Returns the position of each row on its series'
# step (0 at its last date, see time_horizon_index()), the list of steps,
# and the step of each series in order of first appearance in `group`.
drift_time_steps <- function(idx, group = NULL, period = "auto") {

    n <- length(idx)
    if (is.null(group)) {
        group <- rep(1L, n)
    }
    keys <- unique(group)
    k    <- length(keys)
    g    <- match(group, keys)  # NA ids form one series

    # Distinct dates of each series in date order, and their spacings
    dated <- which(!is.na(idx))
    dated <- dated[order(g[dated], idx[dated])]
    gd    <- g[dated]
    sec   <- baseline_seconds(idx[dated])
    m     <- length(dated)
    if (m > 1) {
        new   <- c(TRUE, gd[-1] != gd[-m] | sec[-1] != sec[-m])
        dated <- dated[new]
        gd    <- gd[new]
        sec   <- sec[new]
        m     <- length(dated)
    }
    n_dates <- tabulate(gd, nbins = k)
    pair    <- if (m > 1) which(gd[-1] == gd[-m]) else integer()  # date i and i + 1 of a series
    pg      <- gd[pair]
    gap     <- sec[pair + 1] - sec[pair]
    # Rows missing at random raise the median spacing above the step
    spacing <- time_base_spacings(gap, pg, k, drift_group_median(gap, pg, k))
    n_pairs <- function(x) tabulate(pg[x], nbins = k)  # pairs of each series where x holds

    # Monthly, quarterly and yearly data: every date in a month of its own,
    # less than 34.5 days per calendar month from one date to the next (not
    # 5-week or 6-week cycles), and at least 28.5 days per calendar month
    # from the first date to the last, or 28 for two dates a month apart
    # (not 28-day periods, which give 28)
    lt        <- as.POSIXlt(idx[dated])
    month     <- lt$year * 12 + lt$mon
    dm        <- month[pair + 1] - month[pair]
    first_at  <- match(seq_len(k), gd)
    last_at   <- m + 1L - match(seq_len(k), rev(gd))
    n_months  <- month[last_at] - month[first_at]
    per_month <- (sec[last_at] - sec[first_at]) / (86400 * n_months)
    months    <- n_dates >= 2 & n_pairs(dm < 1) == 0 &
        n_pairs(gap >= 34.5 * 86400 * dm) == 0 &
        per_month >= ifelse(n_months == 1, 28, 28.5)

    # Other series step by their median spacing, or by row order on a
    # calendar that is regular in rows but not in calendar time, as
    # baseline_time_step() finds for the series alone: not a series whose
    # dates fall in different months at whole multiples of its median
    # number of months apart (it counts those in months, which the drift
    # replaces by the median spacing), nor one whose spacings are all equal.
    # The check needs the seasonal period of the series, from its own dates.
    dm_med  <- drift_group_median(dm, pg, k)
    on_grid <- n_pairs(dm < 1 | dm %% dm_med[pg] != 0) == 0
    uneven  <- n_pairs(abs(gap - spacing[pg]) > 1e-9 * spacing[pg]) > 0
    check   <- which(n_dates >= 3 & !months & !on_grid & uneven)
    by_rows <- n_dates < 2
    if (length(check) > 0) {
        sel   <- gd %in% check
        per   <- drift_periods(idx[dated[sel]], gd[sel], k, spacing, period)
        dates <- split(idx[dated[sel]], gd[sel])
        for (i in check) {
            per_i <- if (is.na(per[i])) NULL else per[i]
            by_rows[i] <- snaive_gap_calendar(dates[[as.character(i)]], size = spacing[i], period = per_i)
        }
    }

    kind    <- ifelse(months, "months", ifelse(by_rows, "rows", sprintf("%.17g", spacing)))
    kinds   <- unique(kind)
    step_of <- match(kind, kinds)
    steps   <- vector("list", length(kinds))
    offset  <- rep(NA_integer_, n)
    for (j in seq_along(kinds)) {
        steps[[j]] <- switch(kinds[j],
            months = list(unit = "months", size = 1),
            rows   = list(unit = "rows", size = 1),
            list(unit = "secs", size = spacing[step_of == j][1])
        )
        rows <- which(step_of[g] == j)
        offset[rows] <- time_horizon_index(idx[rows], steps[[j]], group = g[rows])
    }

    list(offset = offset, steps = steps, step_of = step_of)
}

# Median of `x` within each group `g` (groups 1 to k), for all groups at
# once: NA for a group without values
drift_group_median <- function(x, g, k) {
    out <- rep(NA_real_, k)
    if (length(x) == 0) {
        return(out)
    }
    o  <- order(g, x)
    x  <- x[o]
    nk <- tabulate(g, nbins = k)
    at <- cumsum(nk) - nk  # values before each group
    has <- nk > 0
    lo  <- at + (nk + 1) %/% 2
    hi  <- at + nk %/% 2 + 1
    out[has] <- (x[lo[has]] + x[hi[has]]) / 2
    out
}

# The drift of each series, computed for all series at once. `offset` is the
# position of each row on its series' time step (0 at its last date). Rows
# with a missing value or date are left out of the drift. Of rows with the
# same date, the first one in row order starts a series and the last one ends
# it. Returns the series keys, their last date, last value and its offset,
# the drift per step, and the one-step fitted value of each row.
drift_series <- function(y, idx, group, offset) {

    n <- length(y)
    if (is.null(group)) {
        group <- rep(1L, n)
    }
    keys <- unique(group)
    k    <- length(keys)
    g    <- match(group, keys)  # NA ids form one series

    # Last date of each series
    dated     <- which(!is.na(idx))
    dated     <- dated[order(g[dated], idx[dated])]
    last_row  <- dated[!duplicated(g[dated], fromLast = TRUE)]
    last_date <- idx[last_row[match(seq_len(k), g[last_row])]]

    # First and last value of each series, in date order (order() keeps the
    # row order of ties)
    valued <- which(!is.na(y) & !is.na(offset))
    valued <- valued[order(g[valued], offset[valued])]
    first  <- valued[!duplicated(g[valued])]
    last   <- valued[!duplicated(g[valued], fromLast = TRUE)]
    first  <- first[match(seq_len(k), g[first])]
    last   <- last[match(seq_len(k), g[last])]

    span  <- offset[last] - offset[first]
    slope <- (y[last] - y[first]) / span
    slope[is.na(span) | span <= 0] <- NA_real_

    # One-step fitted value: the value of the same series one of its own
    # steps earlier, plus the drift over that step. Its own step is the
    # smallest spacing between its dates (3 months in quarterly data).
    dated <- which(!is.na(offset))
    dated <- dated[order(g[dated], offset[dated])]
    m     <- length(dated)
    own   <- rep(1L, k)
    if (m > 1) {
        gap   <- offset[dated][-1] - offset[dated][-m]
        pg    <- g[dated][-1]
        apart <- pg == g[dated][-m] & gap > 0
        if (any(apart)) {
            o <- order(pg[apart], gap[apart])
            first_gap <- !duplicated(pg[apart][o])
            own[pg[apart][o][first_gap]] <- as.integer(gap[apart][o][first_gap])
        }
    }
    prev <- vctrs::vec_match(
        data.frame(g = g, offset = offset - own[g]),
        data.frame(g = g, offset = offset)
    )
    prev[is.na(offset)] <- NA_integer_
    fitted <- y[prev] + own[g] * slope[g]

    # Series without a drift, with or without a value
    n_short  <- sum(is.na(slope))
    n_ended  <- sum(!is.na(offset[last]) & offset[last] < 0)
    if (n_ended > 0) {
        cli::cli_warn(c(
            "DRIFT: {n_ended} series end{?s/} with missing values.",
            i = "Forecasts start from the last non-missing value of each series, counting the steps from its date."
        ))
    }
    if (n_short > 0) {
        cli::cli_warn(c(
            "DRIFT: {n_short} series {?has/have} fewer than two dates with a value, so {?its/their} drift cannot be estimated.",
            i = "Forecasts for {cli::qty(n_short)}{?this series/these series} are NA."
        ))
    }

    list(
        keys      = keys,
        last_date = last_date,
        value     = y[last],
        offset    = offset[last],
        slope     = slope,
        fitted    = fitted
    )
}


# SNAIVE SEASON HELPERS ----

# In-sample SNAIVE fitted values: the value of each row's series `period`
# seasonal offsets earlier (see time_horizon_index()). A missing row does not
# shift the season: a row whose date one season earlier has no row gets NA.
# For a series placed by row order this is the value `period` rows earlier.
snaive_lag_fitted <- function(value, idx, group = NULL, period, step) {
    n      <- length(value)
    period <- as.integer(period)
    if (is.null(group)) group <- rep(1L, n)
    grp    <- match(group, unique(group))  # NA ids form one series
    offset <- time_horizon_index(idx, step, group = group)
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
            .offset = time_horizon_index(.data[[idx_col]], .env$step, ref = .data$.last,
                                         group = .data$.grp, fit = TRUE)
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
        offset <- time_horizon_index(new_data[[idx_col]], step, ref = last_index)
        return(model$value[snaive_slot(offset, period)])
    }

    lookup_tbl <- model %>%
        dplyr::mutate(.slot = dplyr::row_number(), .by = dplyr::all_of(id)) %>%
        dplyr::select(dplyr::all_of(c(id, ".slot", "value")))

    new_data %>%
        dplyr::select(dplyr::all_of(c(id, idx_col))) %>%
        dplyr::left_join(last_index, by = id) %>%
        dplyr::mutate(
            .slot = snaive_slot(time_horizon_index(.data[[idx_col]], .env$step, ref = .data$.last,
                                                   group = .data[[id]]), .env$period)
        ) %>%
        dplyr::left_join(lookup_tbl, by = c(id, ".slot")) %>%
        dplyr::pull(.data$value)
}
