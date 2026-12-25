#' Tuning parameters for exponential smoothing models
#'
#' Use these parameters to tune the arguments of [exp_smoothing()].
#'
#' @inheritParams dials::Laplace
#' @param values A character vector of possible values.
#'
#' @details
#'
#' - `error()`: The form of the error term. A multiplicative error needs data
#'    above zero.
#' - `trend()`: The form of the trend term for the `ets` engine.
#' - `trend_smooth()`: The form of the trend term for the `smooth_es` engine,
#'    which adds the damped trends.
#' - `season()`: The form of the seasonal term.
#' - `damping()`: Whether the `ets` engine damps the trend.
#' - `damping_smooth()`: The damping parameter "phi" of a damped trend in the
#'    `smooth_es` engine. Keep it above 0 and at most 1: the forecast grows
#'    without bound for larger values.
#' - `smooth_level()`: The smoothing factor for the level, often called "alpha".
#' - `smooth_trend()`: The smoothing factor for the trend, often called "beta".
#' - `smooth_seasonal()`: The smoothing factor for the seasonal component, often
#'    called "gamma".
#'
#' The smoothing factors default to a range of 0.001 to 0.999 because
#' `forecast::ets()` rejects 0 and 1. `forecast::ets()` also needs
#' `smooth_trend <= smooth_level` and `smooth_seasonal <= 1 - smooth_level`.
#' If you tune several of them together, the candidates that break these
#' constraints fail to fit. To avoid them, narrow the ranges with `update()`, for
#' example to `smooth_trend(c(0.001, 0.2))`.
#'
#' @return A dials parameter object.
#'
#' @examples
#'
#' error()
#'
#' trend()
#'
#' season()
#'
#' @name exp_smoothing_params


#' @export
#' @rdname exp_smoothing_params
error <- function(values = c("additive", "multiplicative")) {
    dials::new_qual_param(
        type     = c("character"),
        values   = values,
        # default  = "additive",
        label    = c(error = "Error Term"),
        finalize = NULL
    )
}

#' @export
#' @rdname exp_smoothing_params
trend <- function(values = c("additive", "multiplicative", "none")) {
    dials::new_qual_param(
        type     = c("character"),
        values   = values,
        # default  = "additive",
        label    = c(trend = "Trend Term"),
        finalize = NULL
    )
}

#' @export
#' @rdname exp_smoothing_params
trend_smooth <- function(values = c("additive", "multiplicative", "none", "additive_damped", "multiplicative_damped")) {
    dials::new_qual_param(
        type     = c("character"),
        values   = values,
        # default  = "additive",
        label    = c(trend = "Trend Term"),
        finalize = NULL
    )
}

#' @export
#' @rdname exp_smoothing_params
season <- function(values = c("additive", "multiplicative", "none")) {
    dials::new_qual_param(
        type     = c("character"),
        values   = values,
        # default  = "additive",
        label    = c(season = "Season Term"),
        finalize = NULL
    )
}

#' @export
#' @rdname exp_smoothing_params
damping <- function(values = c("none", "damped")) {
    dials::new_qual_param(
        type     = c("character"),
        values   = values,
        # default  = "none",
        label    = c(damping = "Damping Term"),
        finalize = NULL
    )
}

#' @export
#' @rdname exp_smoothing_params
damping_smooth <- function(range = c(0.8, 1), trans = NULL) {
    dials::new_quant_param(
        type      = "double",
        range     = range,
        inclusive = c(TRUE, TRUE),
        trans     = trans,
        label     = c(damping_smooth = "Damping Term"),
        finalize  = NULL
    )
}

#' @export
#' @rdname exp_smoothing_params
smooth_level <- function(range = c(0.001, 0.999), trans = NULL) {
    dials::new_quant_param(
        type      = "double",
        range     = range,
        inclusive = c(TRUE, TRUE),
        trans     = trans,
        label     = c(smooth_level = "The smoothing factor for the base level (alpha) in exponential models"),
        finalize  = NULL
    )
}

#' @export
#' @rdname exp_smoothing_params
smooth_trend <- function(range = c(0.001, 0.999), trans = NULL) {
    dials::new_quant_param(
        type      = "double",
        range     = range,
        inclusive = c(TRUE, TRUE),
        trans     = trans,
        label     = c(smooth_trend = "The smoothing factor for the trend level (beta) in exponential models"),
        finalize  = NULL
    )
}

#' @export
#' @rdname exp_smoothing_params
smooth_seasonal <- function(range = c(0.001, 0.999), trans = NULL) {
    dials::new_quant_param(
        type      = "double",
        range     = range,
        inclusive = c(TRUE, TRUE),
        trans     = trans,
        label     = c(smooth_seasonal = "The smoothing factor for the seasonal level (gamma) in exponential models"),
        finalize  = NULL
    )
}

