#' Tuning parameters for temporal hierarchy models
#'
#' These functions create `dials` parameters for tuning [temporal_hierarchy()].
#'
#' @param values A vector of possible values.
#'
#' @return A `dials` parameter.
#'
#' @details
#'  - `combination_method`: How to combine the forecasts of the levels.
#'  - `use_model`: The model that forecasts each aggregation level. Its values are fixed.
#'
#' @examples
#' combination_method()
#'
#' use_model()
#'
#' @name temporal_hierarchy_params


#' @export
#' @rdname temporal_hierarchy_params
combination_method <- function(values = c("struc", "mse", "ols", "bu", "shr", "sam")) {
    dials::new_qual_param(
        type      = "character",
        values    = values,
        label     = c(combination_method = "Combination method of temporal hierarchies."),
        finalize  = NULL
    )
}


#' @export
#' @rdname temporal_hierarchy_params
use_model <- function() {
    dials::new_qual_param(
        type      = "character",
        values    = c("ets", "arima", "theta", "naive", "snaive"),
        label     = c(use_model = "Model used for forecasting each aggregation level."),
        finalize  = NULL
    )
}
