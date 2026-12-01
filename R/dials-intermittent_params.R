#' Tuning Parameters for Intermittent Demand Models
#'
#' @inheritParams dials::Laplace
#'
#' @details
#' The parameters of [intermittent_reg()] that the other models do not have:
#'
#' - `smooth_probability`: the weight that smooths the probability of a
#'   demand in each period (beta in Teunter, Syntetos and Babai, 2011). Used
#'   by the "tsb" engine. The default range is 0.001 to 0.999, like
#'   [smooth_level()].
#' - `aggregation_period`: the number of periods in each bucket of temporal
#'   aggregation (Nikolopoulos et al., 2011). Used by the "adida" engine. The
#'   default range is 1 to 12 periods; 1 smooths the series without
#'   aggregating it.
#'
#' `smooth_level` ([smooth_level()], range 0.001 to 0.999) is the weight of
#' every engine. Weights from 0.05 to 0.3 are common for intermittent demand;
#' narrow the ranges with arguments such as `smooth_level(c(0.05, 0.3))` or
#' `aggregation_period(c(2, 6))`.
#'
#' @references
#' Nikolopoulos, K., Syntetos, A. A., Boylan, J. E., Petropoulos, F. and
#' Assimakopoulos, V. (2011). An aggregate-disaggregate intermittent demand
#' approach (ADIDA) to forecasting: an empirical proposition and analysis.
#' Journal of the Operational Research Society, 62(3), 544-554.
#'
#' Teunter, R. H., Syntetos, A. A. and Babai, M. Z. (2011). Intermittent
#' demand: linking forecasting to inventory obsolescence. European Journal of
#' Operational Research, 214(3), 606-615.
#'
#' @examples
#' smooth_probability()
#'
#' aggregation_period()
#'
#' aggregation_period(c(2, 6))
#'
#' @name intermittent_params


#' @export
#' @rdname intermittent_params
smooth_probability <- function(range = c(0.001, 0.999), trans = NULL) {
    dials::new_quant_param(
        type      = "double",
        range     = range,
        inclusive = c(TRUE, TRUE),
        trans     = trans,
        label     = c(smooth_probability = "The smoothing factor for the demand probability (beta) in TSB models"),
        finalize  = NULL
    )
}

#' @export
#' @rdname intermittent_params
aggregation_period <- function(range = c(1L, 12L), trans = NULL) {
    dials::new_quant_param(
        type      = "integer",
        range     = range,
        inclusive = c(TRUE, TRUE),
        trans     = trans,
        label     = c(aggregation_period = "Periods per bucket of temporal aggregation in ADIDA models"),
        finalize  = NULL
    )
}
