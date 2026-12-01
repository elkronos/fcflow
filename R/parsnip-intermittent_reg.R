# INTERMITTENT DEMAND MODELS ----

#' General Interface for Intermittent Demand Models
#'
#' `intermittent_reg()` is a way to generate a _specification_ of a model for
#'  intermittent demand (series with many zeros, such as sales of slow-moving
#'  items) before fitting. The engines are Croston's method, the
#'  Syntetos-Boylan approximation (SBA), the Teunter-Syntetos-Babai method
#'  (TSB) and the aggregate-disaggregate intermittent demand approach (ADIDA).
#'
#' @param mode A single character string for the type of model.
#'  The only possible value for this model is "regression".
#' @param smooth_level The weight (alpha) that smooths the demand sizes in
#'  every engine, the intervals between demands in "croston" and "sba", and
#'  the aggregated series in "adida". A number greater than 0 and at most 1.
#'  Unset, it is 0.1, the default of [forecast::croston()]. Tune it with
#'  `tune()` and [smooth_level()].
#' @param smooth_probability TSB only. The weight (beta) that smooths the
#'  probability of a demand. A number greater than 0 and at most 1. Unset, it
#'  is 0.1. Tune it with `tune()` and [smooth_probability()].
#' @param aggregation_period ADIDA only. The number of periods in each bucket
#'  of temporal aggregation, a whole number of at least 1. Unset, each series
#'  uses its average inter-demand interval, rounded. Tune it with `tune()`
#'  and [aggregation_period()].
#' @param id An optional quoted column name (e.g. "id") for
#'  identifying multiple time series (i.e. panel data). It names a column,
#'  so it cannot be tuned.
#'
#' @details
#'
#' The data given to the function are not saved and are only used
#'  to determine the _mode_ of the model. For `intermittent_reg()`, the
#'  mode will always be "regression".
#'
#' The model can be created using the `fit()` function using the
#'  following _engines_:
#'
#'  - "croston" (default) - Croston's method
#'  - "sba" - The Syntetos-Boylan approximation of Croston's method
#'  - "tsb" - The Teunter-Syntetos-Babai method
#'  - "adida" - The aggregate-disaggregate intermittent demand approach
#'
#' All four engines are implemented in this package (see
#'  [intermittent_fit_impl()]) and fit each series of a panel when `id` is
#'  given.
#'
#' @section Engine Details:
#'
#' __All engines__
#'
#' - A demand is any value other than zero. Values must not be negative or
#'   missing: such values abort the fit.
#' - Each series needs one row per period, with zeros for the periods
#'   without demand. Dates that skip periods abort the fit (pad them with
#'   zeros first, for example with `timetk::pad_by_time(.pad_value = 0)`).
#'   Each series steps by the smallest spacing of its dates (in calendar
#'   months for monthly, quarterly and yearly data, or one month when the
#'   spacings in months are not all whole multiples of the smallest one),
#'   and a spacing of 1.5 steps or more is a gap. In weekly data, a date
#'   that a holiday moved by up to three days (a Monday date on the Friday
#'   before, or on Wednesday) counts for the usual weekday of its week, when
#'   the series uses its weekday in fewer than half of its weeks and such
#'   dates are at most one in ten. The formula interface of
#'   `fit()` drops rows with a missing value, which leaves gaps; `fit_xy()`
#'   and a workflow with a recipe keep them and abort on the missing values
#'   instead.
#' - Rows only for the periods with a demand abort the fit only when their
#'   spacings show the gaps. Rows that are evenly spaced, or whose spacings
#'   in days or seconds are all less than 1.5 times the smallest one, are
#'   taken as one row per period at the smallest spacing: rows every 7 days
#'   count as weekly data, also next to daily series, and rows 5 to 7 days
#'   apart count as one period each. Pad transaction data with zeros before
#'   fitting.
#' - Calendars with periods closed in every week or month (business days,
#'   6-day weeks, Mon/Wed/Fri, intraday sessions, semi-monthly and dekadal
#'   data) follow the order of their rows: their closed periods are not
#'   gaps. A series shows such a calendar when each closed period falls at
#'   least twice between its first and last date (two weekends for business
#'   days) and the calendar continued from its first date holds all its
#'   dates, or when other series of the panel show it and the series fills
#'   it. Weekdays and hours closed in every week must account for at least
#'   half of the periods that gaps of at most a week skip. A series that
#'   shows a calendar may lack a few of its open periods (holidays): at most
#'   one in 20 of them up to its last date. Such a missing row cannot be
#'   told from a holiday, so it is not found. More gaps abort the fit, so
#'   rows missing at random are found, also when a weekday or hour is missed
#'   in every week by chance. When the dates follow a calendar with closed
#'   periods but lack more than one in 20 of its open periods (holidays in
#'   a short series, for example), the message names the first missing
#'   open period: add rows with zero demand for the missing open periods
#'   only, not for the closed ones. A date off its period, by jitter (bars
#'   a second off the hour) or because a holiday moved it (a Monday moved
#'   to Tuesday in Mon/Thu data), counts for the nearest open period of the
#'   calendar when it is less than half the smallest spacing of open
#'   periods away and that period has no other date.
#' - The rows of a series may come in any order: each series is put in date
#'   order. Repeated dates within a series abort the fit (set `id` for panel
#'   data).
#' - The weights are fixed, not estimated: unset weights are 0.1, as in
#'   [forecast::croston()]. Tune them with `tune()`.
#' - Forecasts are flat: every future row of a series gets the same value.
#' - The in-sample fitted value of a row is the forecast that the method
#'   makes from the rows before it: `NA` for the first row of a series (the
#'   first `aggregation_period` rows in "adida"), and 0 while the series has
#'   had no demand ("croston", "sba" and "tsb").
#' - Prediction intervals come from the calibration residuals, as for the
#'   other models. Their lower bounds are not limited to zero, so they can
#'   be negative.
#' - External regressors are not used.
#'
#' __croston__
#'
#' - Croston (1972) smooths the sizes of the demands and the intervals
#'   between them with the weight `smooth_level`, updating both only in
#'   periods with a demand. The forecast is the smoothed size divided by the
#'   smoothed interval.
#' - The first demand sets the start: its size, and its interval counted from
#'   the start of the series (a demand in the third period has an interval
#'   of 3). This is the start of [forecast::croston()]. The engine matches
#'   its fitted values after the first demand, and in forecast 8.x also its
#'   forecasts and earlier fitted values (except the first fitted value of a
#'   series without demand: 0 there, `NA` here). Later versions of forecast
#'   differ: 9.0.2 stops on a series with fewer than two demands and leaves
#'   a demand in the last period out of its forecast, and newer versions
#'   also stop on such series and give `NA` fitted values up to the first
#'   demand. Before the first demand the forecast is 0, and a series without
#'   demand forecasts 0.
#'
#' __sba__
#'
#' - Syntetos and Boylan (2005) showed that Croston's forecast is biased
#'   upwards and multiplied it by `1 - smooth_level / 2`. The engine is the
#'   "croston" engine with that factor.
#'
#' __tsb__
#'
#' - Teunter, Syntetos and Babai (2011) smooth the probability of a demand
#'   in every period with the weight `smooth_probability` (towards 1 in a
#'   period with a demand, towards 0 in a period without), and the size of
#'   the demands in periods with a demand with the weight `smooth_level`. The
#'   forecast is the probability times the size. Unlike Croston's forecast,
#'   it decreases during a run of zeros, so it suits items whose demand may
#'   stop.
#' - The first demand sets the start from the same state as Croston's
#'   method: its size, and a probability of one demand in the periods up to
#'   it (1/3 for a demand in the third period). Before the first demand the
#'   forecast is 0.
#'
#' __adida__
#'
#' - Nikolopoulos et al. (2011) sum each series in buckets of
#'   `aggregation_period` periods that do not overlap, forecast the bucket
#'   sums with simple exponential smoothing (weight `smooth_level`, started
#'   at the first bucket sum), and spread the forecast evenly: the forecast
#'   for each period is the smoothed bucket sum divided by
#'   `aggregation_period`.
#' - The buckets end at the last row of the series, so the oldest rows that
#'   do not fill a bucket are left out.
#' - Unset, `aggregation_period` is each series' average inter-demand
#'   interval (the position of the last demand divided by the number of
#'   demands), rounded to the nearest whole number (halves up), and 1 for a
#'   series without demand. A series with fewer rows than
#'   `aggregation_period` has no full bucket: its forecasts are `NA`, with a
#'   warning.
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
#' __ID features (Multiple Time Series, Panel Data)__
#'
#'  The `id` parameter is populated using the `fit()` or `fit_xy()` function:
#'
#'  - `intermittent_reg(id = "series_id")` specifies that the `series_id`
#'    column should be used to identify each time series.
#'  - `fit(y ~ date + series_id)` will pass `series_id` on to the engine.
#'
#'  Each series is fit on its own, with the same weights. [fc_forecast()]
#'  and [fc_calibrate()] give a series that was not in the training data
#'  `NA` forecasts, with a warning. With a character id column,
#'  `predict()` on a model fitted with a formula stops on such an id,
#'  because the formula keeps the ids of the training data as factor
#'  levels, and `predict()` on a model fitted with `fit_xy()` or in a
#'  workflow with a recipe gives `NA`. With a factor id column, hardhat
#'  turns the new level into `NA` with a warning and the forecast is `NA`:
#'  in a workflow, and with parsnip 1.7.0 or later also for models fitted
#'  with a formula or `fit_xy()`. Before parsnip 1.7.0, `predict()` on a
#'  model fitted with a formula stops on a new factor level, and one fitted
#'  with `fit_xy()` gives `NA` without that warning.
#'
#' __External Regressors (Xregs)__
#'
#' These models are univariate. No xregs are used in the modeling process.
#'
#' @seealso [intermittent_params], [naive_reg()], [window_reg()],
#'  `fit.model_spec()`, `set_engine()`
#'
#' @references
#' Croston, J. D. (1972). Forecasting and stock control for intermittent
#' demands. Operational Research Quarterly, 23(3), 289-303.
#'
#' Syntetos, A. A. and Boylan, J. E. (2005). The accuracy of intermittent
#' demand estimates. International Journal of Forecasting, 21(2), 303-314.
#'
#' Teunter, R. H., Syntetos, A. A. and Babai, M. Z. (2011). Intermittent
#' demand: linking forecasting to inventory obsolescence. European Journal of
#' Operational Research, 214(3), 606-615.
#'
#' Nikolopoulos, K., Syntetos, A. A., Boylan, J. E., Petropoulos, F. and
#' Assimakopoulos, V. (2011). An aggregate-disaggregate intermittent demand
#' approach (ADIDA) to forecasting: an empirical proposition and analysis.
#' Journal of the Operational Research Society, 62(3), 544-554.
#'
#' @examples
#' library(dplyr)
#' library(parsnip)
#'
#' # Monthly demand of two items: zero in most months
#' set.seed(123)
#' demand <- tibble(
#'     item  = rep(c("A", "B"), each = 48),
#'     date  = rep(seq(as.Date("2018-01-01"), by = "month", length.out = 48), 2),
#'     value = ifelse(runif(96) < 0.3, rpois(96, 4) + 1, 0)
#' )
#' item_a <- demand %>% filter(item == "A")
#'
#' # ---- CROSTON ----
#'
#' model_fit <- intermittent_reg() %>%
#'     set_engine("croston") %>%
#'     fit(value ~ date, data = item_a)
#' model_fit
#'
#' # ---- SBA, BY ITEM ----
#'
#' model_fit <- intermittent_reg(id = "item", smooth_level = 0.2) %>%
#'     set_engine("sba") %>%
#'     fit(value ~ date + item, data = demand)
#' model_fit
#'
#' # ---- TSB ----
#'
#' model_fit <- intermittent_reg(smooth_level = 0.1, smooth_probability = 0.05) %>%
#'     set_engine("tsb") %>%
#'     fit(value ~ date, data = item_a)
#' model_fit
#'
#' # ---- ADIDA ----
#'
#' model_fit <- intermittent_reg(aggregation_period = 3) %>%
#'     set_engine("adida") %>%
#'     fit(value ~ date, data = item_a)
#' model_fit
#'
#' @export
intermittent_reg <- function(mode = "regression",
                             smooth_level = NULL,
                             smooth_probability = NULL,
                             aggregation_period = NULL,
                             id = NULL) {

    args <- list(
        smooth_level       = rlang::enquo(smooth_level),
        smooth_probability = rlang::enquo(smooth_probability),
        aggregation_period = rlang::enquo(aggregation_period),
        id                 = rlang::enquo(id)
    )

    parsnip::new_model_spec(
        "intermittent_reg",
        args     = args,
        eng_args = NULL,
        mode     = mode,
        method   = NULL,
        engine   = NULL
    )

}

#' @export
print.intermittent_reg <- function(x, ...) {
    cat("Intermittent Demand Model Specification (", x$mode, ")\n\n", sep = "")
    parsnip::model_printer(x, ...)

    if (!is.null(x$method$fit$args)) {
        cat("Model fit template:\n")
        print(parsnip::show_call(x))
    }

    invisible(x)
}

#' @export
#' @importFrom stats update
update.intermittent_reg <- function(object, parameters = NULL,
                                    smooth_level = NULL, smooth_probability = NULL,
                                    aggregation_period = NULL, id = NULL,
                                    fresh = FALSE, ...) {

    eng_args <- parsnip::update_engine_parameters(object$eng_args, fresh, ...)

    if (!is.null(parameters)) {
        parameters <- parsnip::check_final_param(parameters)
    }

    args <- list(
        smooth_level       = rlang::enquo(smooth_level),
        smooth_probability = rlang::enquo(smooth_probability),
        aggregation_period = rlang::enquo(aggregation_period),
        id                 = rlang::enquo(id)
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
        "intermittent_reg",
        args     = object$args,
        eng_args = object$eng_args,
        mode     = object$mode,
        method   = NULL,
        engine   = object$engine
    )
}

#' @export
#' @importFrom parsnip translate
translate.intermittent_reg <- function(x, engine = x$engine, ...) {
    if (is.null(engine)) {
        message("Used `engine = 'croston'` for translation.")
        engine <- "croston"
    }
    parsnip::translate.default(x, engine, ...)
}

# Called by parsnip before each fit (fit(), fit_xy(), workflows, tuning and
# refits). parsnip drops the arguments that an engine does not register
# without a message, so the arguments that only one engine uses are checked
# here.
#' @exportS3Method parsnip::check_args
check_args.intermittent_reg <- function(object, call = rlang::caller_env()) {
    intermittent_check_spec(object, call = call)
    NextMethod()
}

# smooth_probability is for the "tsb" engine and aggregation_period for the
# "adida" engine. Unset values and tuning placeholders (which parsnip reports
# itself) pass.
intermittent_check_spec <- function(object, call = rlang::caller_env()) {
    engine <- object$engine %||% "croston"
    owner  <- c(smooth_probability = "tsb", aggregation_period = "adida")

    bad <- character()
    for (arg in names(owner)) {
        v <- rlang::eval_tidy(object$args[[arg]])
        if (is.null(v) || is.language(v) || identical(engine, owner[[arg]])) next
        bad <- c(bad, arg)
    }

    if (length(bad) > 0) {
        rlang::abort(
            c(
                paste0("The \"", engine, "\" engine of `intermittent_reg()` does not use ",
                       paste0("`", bad, "`", collapse = " or "), "."),
                rlang::set_names(
                    paste0("`", bad, "` is used only by the \"", owner[bad], "\" engine."),
                    rep("x", length(bad))
                ),
                i = "Leave it unset, or change the engine."
            ),
            class = "fc_intermittent_args",
            call  = call
        )
    }
    invisible(object)
}


# FIT ----

#' Low-Level Intermittent Demand Forecast
#'
#' Fits the engines of [intermittent_reg()]: Croston's method ("croston"),
#' the Syntetos-Boylan approximation ("sba"), the Teunter-Syntetos-Babai
#' method ("tsb") and the aggregate-disaggregate intermittent demand approach
#' ("adida"), for one series or for each series of a panel. See the Engine
#' Details of [intermittent_reg()] for the methods, their start and the
#' fitted values.
#'
#' @param x A data frame of predictors: a date or date-time column, and the
#'  `id` column for a panel. Other columns (external regressors) are ignored.
#' @param y A numeric vector of values to fit: no missing or negative values.
#' @param id An optional ID feature to identify different time series. Should
#'  be a quoted name.
#' @param method The engine: "croston", "sba", "tsb" or "adida".
#' @param alpha The weight that smooths the demand sizes (and the intervals in
#'  "croston" and "sba", the bucket sums in "adida"): a number greater than 0
#'  and at most 1.
#' @param beta "tsb" only. The weight that smooths the probability of a
#'  demand: a number greater than 0 and at most 1.
#' @param aggregation_period "adida" only. The number of periods in each
#'  bucket, a whole number of at least 1, or `NULL` for each series' average
#'  inter-demand interval, rounded.
#' @param ... Not used. Any argument here, such as a misspelled engine
#'  argument, gives a warning.
#'
#' @return An `intermittent_fit_impl` bridge (see [new_fc_bridge()]). Its
#'  model has one row per series with the last training date, the number of
#'  rows (`n_obs`) and demands (`n_demand`), the final state and the forecast
#'  (`forecast`):
#'  - "croston" and "sba": the smoothed demand size (`size`) and interval
#'    (`interval`), and the periods since the last demand (`since`);
#'  - "tsb": the smoothed demand size (`size`) and probability
#'    (`probability`);
#'  - "adida": the aggregation period (`aggregation_period`) and the smoothed
#'    bucket sum (`level`).
#'
#'  A state column whose name the id or date column already has gets a
#'  leading dot (`.size` for an id column named `size`).
#'
#'  Its data hold the one-step fitted values, in the row order of `x`.
#'
#' @references
#' Croston, J. D. (1972). Forecasting and stock control for intermittent
#' demands. Operational Research Quarterly, 23(3), 289-303.
#'
#' Syntetos, A. A. and Boylan, J. E. (2005). The accuracy of intermittent
#' demand estimates. International Journal of Forecasting, 21(2), 303-314.
#'
#' Teunter, R. H., Syntetos, A. A. and Babai, M. Z. (2011). Intermittent
#' demand: linking forecasting to inventory obsolescence. European Journal of
#' Operational Research, 214(3), 606-615.
#'
#' Nikolopoulos, K., Syntetos, A. A., Boylan, J. E., Petropoulos, F. and
#' Assimakopoulos, V. (2011). An aggregate-disaggregate intermittent demand
#' approach (ADIDA) to forecasting: an empirical proposition and analysis.
#' Journal of the Operational Research Society, 62(3), 544-554.
#'
#' @keywords internal
#' @export
intermittent_fit_impl <- function(x, y, id = NULL, method = c("croston", "sba", "tsb", "adida"),
                                  alpha = 0.1, beta = 0.1, aggregation_period = NULL, ...) {

    call <- rlang::current_env()

    # ARGUMENTS
    method <- intermittent_check_method(method, call = call)
    if (!missing(beta) && method != "tsb") {
        intermittent_abort_unused("beta", "smooth_probability", "tsb", method, call = call)
    }
    if (!missing(aggregation_period) && !is.null(aggregation_period) && method != "adida") {
        intermittent_abort_unused("aggregation_period", "aggregation_period", "adida", method, call = call)
    }
    alpha <- intermittent_check_weight(alpha, "smooth_level", method, call = call)
    beta  <- if (method == "tsb") intermittent_check_weight(beta, "smooth_probability", method, call = call) else NULL
    m     <- if (method == "adida") intermittent_check_aggregation(aggregation_period, call = call) else NULL
    engine_dots(
        rlang::enquos(...), fn = "intermittent_fit_impl", engine = method, model = "intermittent_reg",
        takes = paste(
            "which takes none of its own: the weights and the aggregation period are",
            "arguments of {.fn intermittent_reg}."
        ),
        call = call
    )

    # INDEX
    index_tbl <- parse_index_from_data(x)
    idx_col   <- names(index_tbl)
    idx       <- timetk::tk_index(index_tbl)

    # GROUPS
    is_grouped <- !is.null(id)
    group      <- if (is_grouped) dplyr::pull(x, dplyr::all_of(id)) else NULL

    # OUTCOME AND DATES
    y <- as.numeric(y)
    intermittent_check_outcome(y, group, method, call = call)
    intermittent_check_dates(idx, group, method, call = call)

    # FIT (external regressors are not used)
    fit <- intermittent_series(y, idx, group, method = method, alpha = alpha, beta = beta, m = m)

    # The state follows the id and date columns. A state column whose name
    # the id or date column already has gets a leading dot.
    state <- fit$state
    clash <- names(state) %in% c(id, idx_col)
    names(state)[clash] <- paste0(".", names(state)[clash])
    model <- tibble::tibble(!! idx_col := fit$last_date)
    model <- dplyr::bind_cols(model, state)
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
        id                 = id,
        idx_column         = idx_col,
        value_column       = "value",
        id_values          = if (is_grouped) group else NULL,  # matches stored rows to ids in calibration
        is_grouped         = is_grouped,
        method             = method,
        alpha              = alpha,
        beta               = beta,
        aggregation_period = m                                 # NULL: each series' rounded ADI
    )

    new_fc_bridge(
        class  = "intermittent_fit_impl",
        models = list(model_1 = model),
        data   = data,
        extras = extras,
        desc   = intermittent_desc(method, alpha, beta, fit$state$aggregation_period)
    )
}

#' @export
print.intermittent_fit_impl <- function(x, ...) {
    cat(x$desc, "\n", sep = "")
    cat("---\n")
    print(x$models$model_1)
    invisible(x)
}

#' Bridge prediction function for intermittent demand models
#'
#' Gives each row of `new_data` the forecast of its series: the forecasts of
#' the engines of [intermittent_reg()] are flat, so neither the dates nor the
#' row order of `new_data` change them. Rows of a series that was not in the
#' training data get `NA`.
#'
#' @param object An `intermittent_fit_impl` bridge, the `fit` element of a
#'  fitted model.
#' @param new_data A data frame with the date column (and the id column of a
#'  panel).
#' @param ... Not used.
#'
#' @keywords internal
#' @export
intermittent_predict_impl <- function(object, new_data, ...) {
    model    <- object$models$model_1
    extras   <- object$extras
    forecast <- model[[bridge_state_col("forecast", extras)]]

    if (!isTRUE(extras$is_grouped)) {
        return(rep(forecast, nrow(new_data)))
    }

    ids <- dplyr::pull(new_data, dplyr::all_of(extras$id))
    forecast[match(ids, model[[extras$id]])]  # NA for an id without training data
}

#' @export
predict.intermittent_fit_impl <- function(object, new_data, ...) {
    intermittent_predict_impl(object, new_data, ...)
}

# Model description: the engine and its weights, as SNAIVE and BROWN show
# their period and weight. ADIDA shows its aggregation period first, or "auto"
# when the series of a panel use different periods.
intermittent_desc <- function(method, alpha, beta, periods) {
    a <- brown_format_alpha(alpha)
    switch(method,
        croston = sprintf("CROSTON [%s]", a),
        sba     = sprintf("SBA [%s]", a),
        tsb     = sprintf("TSB [%s, %s]", a, brown_format_alpha(beta)),
        adida   = sprintf(
            "ADIDA [%s, %s]",
            if (length(unique(periods)) == 1) as.character(periods[1]) else "auto",
            a
        )
    )
}


# ENGINES ----

# Fits one engine to each series, for all series at once. Rows are put in
# series and date order; the recursions run over the positions within the
# series, updating the state of every series that has a row at a position.
# Returns the series keys, their last date, the final state with the forecast
# (one row per series) and the one-step fitted values in the row order of y.
intermittent_series <- function(y, idx, group, method, alpha, beta = NULL, m = NULL) {

    n <- length(y)
    if (is.null(group)) {
        group <- rep(1L, n)
    }
    keys <- unique(group)
    k    <- length(keys)
    g    <- match(group, keys)  # NA ids form one series

    ord   <- order(g, idx)
    v     <- y[ord]
    gs    <- g[ord]
    n_obs <- tabulate(gs, nbins = k)
    pos   <- sequence(n_obs)
    last  <- cumsum(n_obs)  # last row of each series, in sorted order

    # Rows at each position, one per series that is that long
    rows_at <- split(seq_len(n), pos)

    res <- switch(method,
        croston = intermittent_croston(v, gs, rows_at, k, alpha, factor = 1),
        sba     = intermittent_croston(v, gs, rows_at, k, alpha, factor = 1 - alpha / 2),
        tsb     = intermittent_tsb(v, gs, rows_at, k, alpha, beta),
        adida   = intermittent_adida(v, gs, rows_at, k, alpha,
                                     m = intermittent_periods(m, v, gs, k), last = last)
    )

    fitted      <- numeric(n)
    fitted[ord] <- res$fitted

    state <- tibble::tibble(
        n_obs    = n_obs,
        n_demand = tabulate(gs[v != 0], nbins = k)
    )
    state <- dplyr::bind_cols(state, tibble::as_tibble(res$state))

    list(
        keys      = keys,
        last_date = idx[ord][last],
        state     = state,
        fitted    = fitted
    )
}

# Croston's method, and SBA with factor = 1 - alpha / 2. In a period with a
# demand the size z and the interval p (periods since the previous demand,
# or since the start of the series for the first demand) are smoothed; the
# first demand sets them. The forecast is factor * z / p, and 0 before the
# first demand.
intermittent_croston <- function(v, gs, rows_at, k, alpha, factor) {

    z      <- rep(NA_real_, k)  # smoothed size
    p      <- rep(NA_real_, k)  # smoothed interval
    q      <- integer(k)        # periods since the last demand
    seen   <- logical(k)        # a demand so far
    fitted <- rep(NA_real_, length(v))

    for (t in seq_along(rows_at)) {
        r <- rows_at[[t]]
        s <- gs[r]
        if (t > 1) {
            fitted[r] <- ifelse(seen[s], factor * z[s] / p[s], 0)
        }
        q[s] <- q[s] + 1L

        d     <- v[r] != 0
        first <- s[d & !seen[s]]
        upd   <- s[d & seen[s]]
        z[first] <- v[r][d & !seen[s]]
        p[first] <- q[first]
        z[upd]   <- z[upd] + alpha * (v[r][d & seen[s]] - z[upd])
        p[upd]   <- p[upd] + alpha * (q[upd] - p[upd])

        seen[s[d]] <- TRUE
        q[s[d]]    <- 0L
    }

    list(
        fitted = fitted,
        state  = list(
            size     = z,
            interval = p,
            since    = q,
            forecast = ifelse(seen, factor * z / p, 0)
        )
    )
}

# The TSB method. The probability pr of a demand is smoothed in every period
# (towards 1 with a demand, towards 0 without) and the size z in periods with
# a demand. The first demand sets the state Croston's method starts from: its
# size, and one demand in the periods up to it. The forecast is pr * z, and 0
# before the first demand.
intermittent_tsb <- function(v, gs, rows_at, k, alpha, beta) {

    z      <- rep(NA_real_, k)  # smoothed size
    pr     <- rep(NA_real_, k)  # smoothed probability of a demand
    q      <- integer(k)        # periods up to the first demand
    seen   <- logical(k)
    fitted <- rep(NA_real_, length(v))

    for (t in seq_along(rows_at)) {
        r <- rows_at[[t]]
        s <- gs[r]
        if (t > 1) {
            fitted[r] <- ifelse(seen[s], pr[s] * z[s], 0)
        }
        q[s] <- q[s] + 1L

        d   <- v[r] != 0
        old <- seen[s]

        # Series past their first demand
        so     <- s[old]
        pr[so] <- pr[so] + beta * (d[old] - pr[so])
        upd    <- s[old & d]
        z[upd] <- z[upd] + alpha * (v[r][old & d] - z[upd])

        # First demands
        first     <- s[!old & d]
        z[first]  <- v[r][!old & d]
        pr[first] <- 1 / q[first]

        seen[s[d]] <- TRUE
    }

    list(
        fitted = fitted,
        state  = list(
            size        = z,
            probability = pr,
            forecast    = ifelse(seen, pr * z, 0)
        )
    )
}

# ADIDA. At each row t of a series with m periods per bucket (t >= m), the
# bucket of the m rows that end at t has the sum b[t], and simple exponential
# smoothing of the buckets that end at t, t - m, t - 2m, ... gives the level
#   L[t] = b[t]                              for m <= t < 2m (the first bucket)
#   L[t] = alpha * b[t] + (1 - alpha) * L[t - m]   for t >= 2m.
# The forecast from row t is L[t] / m per period: the fitted value of row
# t + 1, and the forecast of the series at its last row. Buckets always end at
# the forecast origin, so the oldest rows that do not fill a bucket are left
# out.
intermittent_adida <- function(v, gs, rows_at, k, alpha, m, last) {

    n      <- length(v)
    csum   <- numeric(n)          # running sum within the series
    level  <- rep(NA_real_, n)    # L[t] of each row
    fitted <- rep(NA_real_, n)
    mr     <- m[gs]               # periods per bucket of each row's series

    for (t in seq_along(rows_at)) {
        r <- rows_at[[t]]
        csum[r] <- if (t == 1) v[r] else csum[r - 1L] + v[r]
        if (t > 1) {
            fitted[r] <- level[r - 1L] / mr[r]
        }

        full <- r[t >= mr[r]]
        if (length(full) == 0) next
        mf     <- mr[full]
        before <- numeric(length(full))
        back   <- t > mf
        before[back] <- csum[full[back] - mf[back]]
        b <- csum[full] - before

        smooth <- t >= 2L * mf
        b[smooth] <- alpha * b[smooth] + (1 - alpha) * level[full[smooth] - mf[smooth]]
        level[full] <- b
    }

    n_short <- sum(is.na(level[last]))
    if (n_short > 0) {
        cli::cli_warn(c(
            "ADIDA: {n_short} series {?has/have} fewer rows than {?its/their} {.arg aggregation_period}, so {?it has/they have} no full bucket.",
            i = "Forecasts for {cli::qty(n_short)}{?this series/these series} are NA."
        ))
    }

    list(
        fitted = fitted,
        state  = list(
            aggregation_period = m,
            level              = level[last],
            forecast           = level[last] / m
        )
    )
}

# Periods per bucket of each series: the given aggregation_period, or each
# series' average inter-demand interval rounded to the nearest whole number
# (halves up), at least 1, and 1 for a series without demand
intermittent_periods <- function(m, v, gs, k) {
    if (!is.null(m)) {
        return(rep(as.integer(m), k))
    }
    adi <- intermittency_stats(v, group = gs)$adi
    out <- as.integer(floor(adi + 0.5))
    out[is.na(out) | out < 1L] <- 1L
    out
}


# CHECKS ----

intermittent_check_method <- function(method, call = rlang::caller_env()) {
    choices <- c("croston", "sba", "tsb", "adida")
    if (identical(method, choices)) {
        return("croston")
    }
    if (!(is.character(method) && length(method) == 1 && method %in% choices)) {
        cli::cli_abort(
            c(
                "{.arg method} must be one of {.val {choices}}.",
                x = "It is {.code {deparse1(method)}}."
            ),
            class = "fc_intermittent_args",
            call  = call
        )
    }
    method
}

intermittent_abort_unused <- function(arg, main_arg, owner, method, call = rlang::caller_env()) {
    cli::cli_abort(
        c(
            "The {.val {method}} engine of {.fn intermittent_reg} does not use {.arg {arg}}.",
            x = "{.arg {main_arg}} is used only by the {.val {owner}} engine."
        ),
        class = "fc_intermittent_args",
        call  = call
    )
}

intermittent_check_weight <- function(value, arg, method, call = rlang::caller_env()) {
    valid <- is.numeric(value) && length(value) == 1 && !is.na(value) && value > 0 && value <= 1
    if (!valid) {
        cli::cli_abort(
            c(
                "{.arg {arg}} of the {.val {method}} engine must be a single number greater than 0 and at most 1.",
                x = "It is {.code {deparse1(value)}}."
            ),
            class = "fc_intermittent_args",
            call  = call
        )
    }
    as.numeric(value)
}

intermittent_check_aggregation <- function(value, call = rlang::caller_env()) {
    if (is.null(value)) {
        return(NULL)
    }
    max   <- .Machine$integer.max
    valid <- is.numeric(value) && length(value) == 1 && is.finite(value) &&
        value == round(value) && value >= 1 && value <= max
    if (!valid) {
        cli::cli_abort(
            c(
                "{.arg aggregation_period} of the {.val adida} engine must be a whole number from 1 to {max}, or {.code NULL} for each series' average inter-demand interval.",
                x = "It is {.code {deparse1(value)}}."
            ),
            class = "fc_intermittent_args",
            call  = call
        )
    }
    as.integer(value)
}

intermittent_check_outcome <- function(y, group, method, call = rlang::caller_env()) {
    n <- length(y)
    if (n == 0) {
        cli::cli_abort(
            "The {.val {method}} engine needs at least one observation.",
            class = "fc_intermittent_data",
            call  = call
        )
    }
    n_na <- sum(is.na(y))
    if (n_na > 0) {
        cli::cli_abort(
            c(
                "The {.val {method}} engine needs an outcome without missing values, but {n_na} of {n} value{?s} {cli::qty(n_na)}{?is/are} missing.",
                i = "Replace them, for example with 0 for periods without a recorded demand."
            ),
            class = c("fc_intermittent_missing_values", "fc_intermittent_data"),
            call  = call
        )
    }
    n_inf <- sum(is.infinite(y))
    if (n_inf > 0) {
        cli::cli_abort(
            "The {.val {method}} engine needs finite outcome values, but {n_inf} of {n} value{?s} {cli::qty(n_inf)}{?is/are} infinite.",
            class = "fc_intermittent_data",
            call  = call
        )
    }
    n_neg <- sum(y < 0)
    if (n_neg > 0) {
        first <- which(y < 0)[1]
        where <- if (is.null(group)) "" else paste0(" (series ", format(group[first]), ")")
        cli::cli_abort(
            c(
                "The {.val {method}} engine models demand, which cannot be negative, but {n_neg} of {n} value{?s} {cli::qty(n_neg)}{?is/are} negative.",
                x = "The first is {.val {y[first]}}{where}.",
                i = "Returns or corrections recorded as negative demand need another model, or a separate series."
            ),
            class = c("fc_intermittent_negative_values", "fc_intermittent_data"),
            call  = call
        )
    }
    invisible(NULL)
}

# Every row needs a date, a date may appear once per series, and the dates of
# a series must not skip periods: the methods count one row per period, so a
# gap would shorten the intervals between demands. Calendars with periods
# closed in every week or month (business days, 6-day weeks, intraday
# sessions, semi-monthly and dekadal data) follow row order, so their closed
# periods are not gaps (see intermittent_gaps()).
intermittent_check_dates <- function(idx, group, method, call = rlang::caller_env()) {
    n    <- length(idx)
    n_na <- sum(is.na(idx))
    if (n_na > 0) {
        cli::cli_abort(
            c(
                "The {.val {method}} engine needs a date for every row, but {n_na} of {n} date{?s} {cli::qty(n_na)}{?is/are} missing.",
                i = "Remove the rows that have no date, or fill in their dates."
            ),
            class = c("fc_intermittent_dates", "fc_intermittent_data"),
            call  = call
        )
    }

    g    <- if (is.null(group)) rep(1L, n) else match(group, unique(group))
    ord  <- order(g, idx)
    same <- g[ord][-1] == g[ord][-n]
    rep_at <- which(same & idx[ord][-1] == idx[ord][-n])[1]
    if (!is.na(rep_at)) {
        row   <- ord[rep_at + 1]
        where <- if (is.null(group)) "" else paste0(" in series ", format(group[row]))
        cli::cli_abort(
            c(
                "The {.val {method}} engine needs one row per period of each series, but dates repeat.",
                x = "{.val {format(idx[row])}} appears more than once{where}.",
                i = if (is.null(group)) "For panel data, name the column that identifies each series with {.arg id}."
            ),
            class = c("fc_intermittent_dates", "fc_intermittent_data"),
            call  = call
        )
    }

    if (!inherits(idx, c("Date", "POSIXct")) || n < 3) {
        return(invisible(NULL))
    }

    # A series whose dates are equally spaced (in time, or in calendar months)
    # has no gap. The other series are checked each on its own: the models
    # fit each series of a panel on its own.
    regular <- intermittent_equal_spacing(idx[ord], g[ord])
    if (all(regular)) {
        return(invisible(NULL))
    }
    gaps <- intermittent_gaps(idx[ord], g[ord], !regular)
    if (!is.null(gaps)) {
        row   <- ord[gaps$after]
        where <- if (is.null(group)) "" else paste0(" in series ", format(group[row]))
        if (!is.null(gaps$first_open)) {
            # A calendar with closed periods that lacks too many open ones:
            # padding every period would add the closed ones as zeros
            cli::cli_abort(
                c(
                    "The {.val {method}} engine needs one row per period, with zeros for periods without demand.",
                    x = "The dates follow a calendar with closed periods (such as weekends or nights) and lack {gaps$n_lack} of its {gaps$n_open} open periods, more than one in 20.",
                    x = "The first missing open period is {.val {format(gaps$first_open)}}{where}.",
                    i = "The formula interface of {.fn fit} drops rows with missing values, which also leaves gaps.",
                    i = "Add rows with zero demand for the missing open periods only; {.fn fc_check_data} counts them.",
                    i = "Padding every period, for example with {.code timetk::pad_by_time()}, adds the closed periods as periods without demand."
                ),
                class = c("fc_intermittent_missing_periods", "fc_intermittent_data"),
                call  = call
            )
        }
        cli::cli_abort(
            c(
                "The {.val {method}} engine needs one row per period, with zeros for periods without demand, but the dates skip {gaps$n_missing} period{?s}.",
                x = "The first gap is after {.val {format(idx[row])}}{where}.",
                i = "The formula interface of {.fn fit} drops rows with missing values, which also leaves gaps.",
                i = "Fill the gaps first, for example with {.code timetk::pad_by_time(.pad_value = 0)}."
            ),
            class = c("fc_intermittent_missing_periods", "fc_intermittent_data"),
            call  = call
        )
    }
    invisible(NULL)
}

# Periods that the dates of the series marked in `check` skip. `idx` is in
# order of series `g` (1 to k, k = length(check)) and date, without missing
# or repeated dates. Each series steps by the smallest spacing of its dates:
# in calendar months when its dates all fall in different months (one month
# when the spacings are not all multiples of the smallest), else in
# seconds. A spacing of two or more steps (rounded) skips periods, unless
# the series follows a calendar with closed periods (see
# intermittent_row_calendar()). Returns NULL when no period is skipped, else
# the number of skipped periods and the position in `idx` of the date before
# the first gap. When the series of the first gap follows a calendar with
# closed periods that holds all its dates but lacks more than one in 20 of
# its open periods, the result also has `n_lack`, `n_open` and `first_open`
# (the first missing open period) of that calendar.
intermittent_gaps <- function(idx, g, check) {
    n    <- length(idx)
    k    <- length(check)
    pair <- which(g[-1] == g[-n])  # date i and date i + 1 of a series
    pair <- pair[check[g[pair]]]
    if (length(pair) == 0) {
        return(NULL)
    }
    pg <- g[pair]

    lt      <- as.POSIXlt(idx)
    month   <- lt$year * 12 + lt$mon
    sec     <- baseline_seconds(idx)
    dm      <- month[pair + 1] - month[pair]
    in_mon  <- tabulate(pg[dm < 1], nbins = k) == 0
    # A weekly date that a holiday moved to another weekday stands for its
    # week, so that the smallest spacing stays a week
    sec     <- intermittent_weekly_moves(idx, sec, g, which(check & !in_mon))
    spacing <- ifelse(in_mon[pg], dm, sec[pair + 1] - sec[pair])

    # The smallest spacing of each series is its step. Month counts are
    # exact: a series counted in months whose spacings are not all whole
    # multiples of the smallest one (3 and 4 months) steps by one month.
    o     <- order(pg, spacing)
    first <- o[!duplicated(pg[o])]
    step  <- rep(NA_real_, k)
    step[pg[first]] <- spacing[first]
    off_grid <- in_mon[pg] & spacing %% step[pg] != 0
    step[unique(pg[off_grid])] <- 1
    jump  <- round(spacing / step[pg])
    skip  <- jump > 1
    if (!any(skip)) {
        return(NULL)
    }

    calendar <- intermittent_row_calendar(idx, g, unique(pg[skip]), k)
    skip     <- skip & !calendar$found[pg]
    if (!any(skip)) {
        return(NULL)
    }
    out <- list(n_missing = sum(jump[skip] - 1), after = pair[which(skip)[1]])
    lacking <- calendar$lacking[[pg[which(skip)[1]]]]
    if (!is.null(lacking)) {
        out[c("n_lack", "n_open", "first_open")] <- lacking
    }
    out
}

# Seconds of the dates `idx` (`sec`, in order of series `g` and date), with
# the dates of the weekly series among `series` that a holiday moved to
# another weekday put on the usual weekday of their series. A series is
# weekly when its dates are whole days apart on the wall clock (within 0.01
# day, for time stamps with some jitter) and its median spacing is 7 days.
# As in time_future_weeks(), a weekday is rare when the series uses it in
# fewer than half of the weeks that it spans, and the rare weekdays may hold
# at most one in ten of its dates. A date on a rare weekday moves to the
# nearest date on the weekday that the series uses most (up to 3 days back
# or ahead): a Monday date moved to the Friday before, or to Wednesday,
# counts for the Monday of its week. A series keeps its dates when the
# moves would put two of them on one day.
intermittent_weekly_moves <- function(idx, sec, g, series) {
    k    <- max(g)
    rows <- which(g %in% series)
    if (length(rows) < 3) {
        return(sec)
    }
    # Only series with a median spacing near a week in elapsed time, so that
    # the wall clock is read for few rows of a daily panel
    gr     <- g[rows]
    n      <- length(rows)
    within <- gr[-1] == gr[-n]
    med    <- drift_group_median(diff(sec[rows])[within] / 86400, gr[-1][within], k)
    rows   <- rows[(!is.na(med) & abs(med - 7) < 0.1)[gr]]
    if (length(rows) < 3) {
        return(sec)
    }
    tz <- if (inherits(idx, "Date")) "UTC" else (attr(idx, "tzone") %||% "")[1]
    w  <- if (tz %in% c("UTC", "GMT")) sec[rows] else time_wall_seconds(sec[rows], tz)
    gr <- g[rows]
    n  <- length(rows)

    # Whole days from the first date of each series
    w1  <- w[match(gr, gr)]
    rel <- (w - w1) / 86400
    day <- round(rel)
    within <- gr[-1] == gr[-n]
    dd  <- diff(rel)[within]
    pg  <- gr[-1][within]
    bad <- tabulate(pg[abs(dd - round(dd)) >= 0.01 | round(dd) < 1], nbins = k) > 0
    med <- drift_group_median(dd, pg, k)
    weekly <- !bad & !is.na(med) & abs(med - 7) < 0.01
    if (!any(weekly[gr])) {
        return(sec)
    }

    # Weekday of each date (0 is a Thursday), weeks spanned by each series
    wday   <- (floor(w1 / 86400) + day) %% 7
    n_week <- rep(NA_real_, k)
    last   <- !duplicated(gr, fromLast = TRUE)
    n_week[gr[last]] <- day[last] %/% 7 + 1
    key  <- gr * 7 + wday
    used <- unique(key)
    n_at <- tabulate(match(key, used), length(used))
    ug   <- (used - used %% 7) / 7
    rare <- n_at < n_week[ug] / 2
    # The weekday that each series uses most
    o     <- order(ug, -n_at)
    top   <- o[!duplicated(ug[o])]
    usual <- rep(NA_real_, k)
    usual[ug[top]] <- used[top] %% 7
    n_rare <- tabulate(rep(ug[rare], n_at[rare]), nbins = k)
    moves  <- weekly & n_rare > 0 & n_rare <= 0.1 * tabulate(gr, nbins = k)

    at    <- moves[gr] & rare[match(key, used)]
    shift <- rep(0, n)
    shift[at] <- (usual[gr[at]] - wday[at]) %% 7
    shift[at] <- ifelse(shift[at] > 3, shift[at] - 7, shift[at])
    # The moved dates must stay in date order without two on one day
    new_day <- day + shift
    clash   <- tabulate(pg[diff(new_day)[within] < 1], nbins = k) > 0
    keep    <- moves[gr] & !clash[gr]
    sec[rows[keep]] <- sec[rows[keep]] + 86400 * shift[keep]
    sec
}

# Whether each series in `series` follows a calendar with periods closed in
# every week or month (business days, 6-day weeks, Mon/Wed/Fri, intraday
# sessions, semi-monthly and dekadal data): its dates show the calendar (see
# intermittent_calendar_shown()). They do not for rows only in the periods
# with a demand of daily, weekly or monthly data, nor for rows missing at
# random. A series too short to show the calendar (business days with fewer
# than two weekends) follows it when the series of the panel that show one
# give a calendar that its dates fill without a gap. Series with the same
# dates are checked once. Returns `found`, a logical vector for the series 1
# to k, and `lacking`, a list for the series 1 to k: for a series whose own
# calendar holds all its dates but lacks more than one in 20 of its open
# periods, the number lacking, the number of open periods and the first
# missing one (see intermittent_calendar_shown()), else NULL.
intermittent_row_calendar <- function(idx, g, series, k) {
    out   <- rep(FALSE, k)
    lack  <- vector("list", k)
    rows  <- g %in% series
    parts <- split(idx[rows], g[rows])
    codes <- as.integer(names(parts))
    keys  <- vapply(parts, function(d) paste(baseline_seconds(d), collapse = " "), character(1))
    first <- !duplicated(keys)

    checks <- lapply(parts[first], intermittent_calendar_shown)
    at     <- match(keys, keys[first])
    shown  <- vapply(checks, function(x) x$shown, logical(1))
    found  <- shown[at]
    lack[codes] <- lapply(checks[at], function(x) x$lacking)
    if (any(found) && !all(found)) {
        history <- vctrs::vec_c(!!!unname(parts[found]))
        rest    <- which(first & !found)
        fills   <- vapply(parts[rest], function(d) {
            cal <- time_future_index(d[1], length(d) - 1, history = vctrs::vec_c(d, history))
            if (is.null(cal)) {
                return(FALSE)
            }
            # Within half a step, for time stamps with some jitter
            cs   <- baseline_seconds(cal)
            half <- intermittent_half_step(baseline_seconds(d[1]), cs)
            all(abs(cs - baseline_seconds(d[-1])) < half)
        }, logical(1))
        found <- found | keys %in% keys[rest][fills]
    }
    out[codes] <- found
    lack[out] <- list(NULL)
    list(found = out, lacking = lack)
}

# Whether the sorted dates `d` of one series show a calendar with closed
# periods: time_future_index() learns one from them (its closures account
# for at least half of the periods that gaps of at most a week skip), the
# calendar continued from the first date holds every date, and the series
# lacks at most one in 20 of the periods of that calendar up to its last
# date (holidays, or rows missing there). Rows missing at random leave more
# gaps than that. Returns `shown`, and `lacking`: NULL, or for a calendar
# that holds every date but lacks more than one in 20 of its open periods
# (up to 19 in 20), a list of the number lacking, the number of open
# periods and the first missing one (of the class of `d`).
intermittent_calendar_shown <- function(d) {
    no <- list(shown = FALSE, lacking = NULL)
    n  <- length(d)
    s  <- baseline_seconds(d)
    # Enough periods to reach the last date with one in 20 missing, and up
    # to 20 times the dates to find the open periods that a calendar lacks
    h   <- ceiling(20 * n / 19)
    cal <- time_future_index(d[1], h, history = d)
    if (is.null(cal)) {
        return(no)
    }
    cs   <- baseline_seconds(cal)
    half <- intermittent_half_step(s[1], cs)
    while (cs[length(cs)] < s[n] - half && length(cs) < 20 * n) {
        h   <- min(20 * n, ceiling(1.2 * length(cs) * (s[n] - s[1]) / (cs[length(cs)] - s[1])) + 1)
        cal <- time_future_index(d[1], h, history = d)
        cs  <- baseline_seconds(cal)
    }
    # Each date must be within half a step of its own calendar date, one
    # date per calendar date: time stamps with some jitter are off it by a
    # little, and a holiday can move a date by a day in Mon/Thu data
    inside <- cs[cs < s[n] + half]
    slot   <- findInterval(s[-1], inside - half)
    held   <- slot >= 1 & abs(s[-1] - inside[pmax(slot, 1)]) < half & !duplicated(slot)
    if (!all(held) || (length(inside) == length(cs) && cs[length(cs)] < s[n] - half)) {
        return(no)
    }
    n_open <- length(inside) + 1
    if (20 * (n_open - n) <= n_open) {
        return(list(shown = TRUE, lacking = NULL))
    }
    open    <- setdiff(seq_along(inside), slot)
    lacking <- list(n_lack = n_open - n, n_open = n_open, first_open = cal[open[1]])
    list(shown = FALSE, lacking = lacking)
}

# Half the step of a calendar that time_future_index() continues from the
# date `s1` (in seconds) with the dates `cs`: half the smallest spacing of
# its open periods. The spacing from `s1` counts only when `cs` holds one
# date: `s1` can be a date moved off its period (a Monday moved to Tuesday
# in Mon/Thu data), whose spacing to the next period is no step of the
# calendar
intermittent_half_step <- function(s1, cs) {
    if (length(cs) > 1) min(diff(cs)) / 2 else (cs[1] - s1) / 2
}

# Whether the dates of each series are equally spaced: the same number of
# seconds, or the same number of calendar months (at least one), between
# consecutive dates. `idx` is sorted by series `g` (series 1 to k) and date.
# Series with fewer than three dates are equally spaced.
intermittent_equal_spacing <- function(idx, g) {
    k <- max(g)
    n <- length(idx)
    within <- g[-1] == g[-n]
    pair_g <- g[-1][within]
    if (length(pair_g) == 0) {
        return(rep(TRUE, k))
    }
    lt  <- as.POSIXlt(idx)
    sec <- diff(baseline_seconds(idx))[within]
    mon <- diff(lt$year * 12 + lt$mon)[within]

    first <- match(pair_g, pair_g)  # first pair of each series
    off_sec <- abs(sec - sec[first]) > 1e-3
    off_mon <- mon != mon[first] | mon[first] < 1
    tabulate(pair_g[off_sec], nbins = k) == 0 | tabulate(pair_g[off_mon], nbins = k) == 0
}
