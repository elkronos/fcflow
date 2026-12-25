#' Tuning parameters for PROPHET models
#'
#' These functions create `dials` parameters for tuning [prophet_reg()] and
#' [prophet_boost()].
#'
#' @inheritParams dials::learn_rate
#' @param values A vector of possible values.
#'
#' @return A `dials` parameter.
#'
#' @details
#' - `growth`: The trend. The default values are "linear" and "logistic". To also tune over
#'   a constant trend, which needs prophet 1.0 or later, use
#'   `growth(values = c("linear", "logistic", "flat"))`.
#' - `logistic_cap`, `logistic_floor`: The upper and lower bounds of logistic growth, on
#'   the scale of the outcome. Their range is unknown, so set it before tuning,
#'   for example with `update(params, logistic_cap = logistic_cap(c(100, 200)))`.
#' - `changepoint_num`: The number of potential changepoints in the trend.
#' - `changepoint_range`: The proportion of the series, counted from its start, that can hold
#'   changepoints. Larger values make the trend more flexible.
#' - `seasonality_yearly`, `seasonality_weekly`, `seasonality_daily`: Whether to model
#'   yearly, weekly (for example in daily data) and daily (for example in hourly data)
#'   seasonality.
#' - `season`: The form of the seasonality, "additive" or "multiplicative". See [season()].
#' - `prior_scale_changepoints`, `prior_scale_seasonality`, `prior_scale_holidays`: The
#'   flexibility of the changepoints, seasonality and holidays. `transform_log10()`
#'   puts the range on a log scale: the default covers 0.001 to 100 and samples
#'   small values more often.
#'
#' @examples
#'
#' growth()
#'
#' logistic_cap(range = c(100, 200))
#'
#' changepoint_num()
#'
#' season()
#'
#' prior_scale_changepoints()
#'
#' @name prophet_params


#' @export
#' @rdname prophet_params
growth <- function(values = c("linear", "logistic")) {
    dials::new_qual_param(
        type     = c("character"),
        values   = values,
        # default  = "linear",
        label    = c(growth = "Growth Trend"),
        finalize = NULL
    )
}

#' @export
#' @rdname prophet_params
logistic_cap <- function(range = c(dials::unknown(), dials::unknown()), trans = NULL) {
    dials::new_quant_param(
        type      = "double",
        range     = range,
        inclusive = c(TRUE, TRUE),
        trans     = trans,
        label     = c(logistic_cap = "Logistic Growth Cap"),
        finalize  = NULL
    )
}

#' @export
#' @rdname prophet_params
logistic_floor <- function(range = c(dials::unknown(), dials::unknown()), trans = NULL) {
    dials::new_quant_param(
        type      = "double",
        range     = range,
        inclusive = c(TRUE, TRUE),
        trans     = trans,
        label     = c(logistic_floor = "Logistic Growth Floor"),
        finalize  = NULL
    )
}

#' @export
#' @rdname prophet_params
changepoint_num <- function(range = c(0L, 50L), trans = NULL) {
    dials::new_quant_param(
        type      = "integer",
        range     = range,
        inclusive = c(TRUE, TRUE),
        trans     = trans,
        label     = c(changepoint_num = "Number of Possible Trend Changepoints"),
        finalize  = NULL
    )
}

#' @export
#' @rdname prophet_params
changepoint_range <- function(range = c(0.6, 0.9), trans = NULL) {
    dials::new_quant_param(
        type      = "double",
        range     = range,
        inclusive = c(TRUE, TRUE),
        trans     = trans,
        label     = c(changepoint_range = "Range of Trend Changepoints"),
        finalize  = NULL
    )
}

#' @export
#' @rdname prophet_params
seasonality_yearly <- function(values = c(TRUE, FALSE)) {
    dials::new_qual_param(
        type     = c("logical"),
        values   = values,
        # default  = TRUE,
        label    = c(seasonality_yearly = "Use Yearly Seasonality"),
        finalize = NULL
    )
}

#' @export
#' @rdname prophet_params
seasonality_weekly <- function(values = c(TRUE, FALSE)) {
    dials::new_qual_param(
        type     = c("logical"),
        values   = values,
        # default  = TRUE,
        label    = c(seasonality_weekly = "Use Weekly Seasonality"),
        finalize = NULL
    )
}

#' @export
#' @rdname prophet_params
seasonality_daily <- function(values = c(TRUE, FALSE)) {
    dials::new_qual_param(
        type     = c("logical"),
        values   = values,
        # default  = TRUE,
        label    = c(seasonality_daily = "Use Daily Seasonality"),
        finalize = NULL
    )
}

#' @export
#' @rdname prophet_params
#' @importFrom scales transform_log10
prior_scale_changepoints <- function(range = c(-3, 2), trans = transform_log10()) {
    dials::new_quant_param(
        type      = "double",
        range     = range,
        inclusive = c(TRUE, TRUE),
        trans     = trans,
        label     = c(prior_scale_changepoints = "Prior Scale Changepoints"),
        finalize  = NULL
    )
}

#' @export
#' @rdname prophet_params
#' @importFrom scales transform_log10
prior_scale_seasonality <- function(range = c(-3, 2), trans = transform_log10()) {
    dials::new_quant_param(
        type      = "double",
        range     = range,
        inclusive = c(TRUE, TRUE),
        trans     = trans,
        label     = c(prior_scale_seasonality = "Prior Scale Seasonality"),
        finalize  = NULL
    )
}

#' @export
#' @rdname prophet_params
#' @importFrom scales transform_log10
prior_scale_holidays <- function(range = c(-3, 2), trans = transform_log10()) {
    dials::new_quant_param(
        type      = "double",
        range     = range,
        inclusive = c(TRUE, TRUE),
        trans     = trans,
        label     = c(prior_scale_holidays = "Prior Scale Holidays"),
        finalize  = NULL
    )
}



