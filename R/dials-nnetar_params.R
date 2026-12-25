#' Tuning parameters for NNETAR models
#'
#' `num_networks()` creates a `dials` parameter for tuning [nnetar_reg()]. The other
#' arguments of the model use parameters from the functions under See Also.
#'
#' @inheritParams dials::epochs
#'
#' @return A `dials` parameter.
#'
#' @details
#' - `non_seasonal_ar`: The number of non-seasonal auto-regressive (AR) lags, "p" in pdq-notation.
#' - `seasonal_ar`: The number of seasonal auto-regressive (SAR) lags, "P" in PDQ-notation.
#' - `hidden_units`: The number of units in the hidden layer.
#' - `num_networks`: The number of networks to fit, each with different random starting weights. The forecast is their average.
#' - `penalty`: The weight decay, a non-negative number.
#' - `epochs`: The number of training iterations.
#'
#' @seealso
#' [non_seasonal_ar()], [seasonal_ar()], [dials::hidden_units()], [dials::penalty()], [dials::epochs()]
#'
#' @examples
#'
#' num_networks()
#'
#' @name nnetar_params


#' @export
#' @rdname nnetar_params
num_networks <- function(range = c(1L, 100L), trans = NULL) {
    dials::new_quant_param(
        type      = "integer",
        range     = range,
        inclusive = c(TRUE, TRUE),
        trans     = trans,
        label     = c(num_networks = "Number of Neural Networks to Average"),
        finalize  = NULL
    )
}
