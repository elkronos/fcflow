#' Tuning parameter for the seasonal period
#'
#' Use `seasonal_period()` to tune the seasonal period of a time series model.
#'
#' @param values A character vector of time-based phrases, or `"none"` for no
#'  seasonality.
#'
#' @details
#' Set the period from what you know about the data where you can, and tune it only
#' to experiment. Common choices are:
#'
#' - Hourly data: a daily season (24 rows)
#' - Daily data: a weekly season (7 rows)
#' - Weekly, monthly and quarterly data: a yearly season (12 rows for monthly data)
#'
#' [temporal_hierarchy()] needs a period greater than 1, and so does the first period
#' of [seasonal_reg()]. The candidate `"none"` fails there.
#'
#' @return A dials parameter object.
#'
#' @examples
#' seasonal_period()
#'
#' @name time_series_params


#' @export
#' @rdname time_series_params
seasonal_period <- function(values = c("none", "daily", "weekly", "yearly")) {
    dials::new_qual_param(
        type     = c("character"),
        values   = values,
        # default  = "none",
        label    = c(seasonal_period = "Period (Seasonal Frequency)"),
        finalize = NULL
    )
}

# period <- function(range = c(1L, 1L), trans = NULL) {
#     dials::new_quant_param(
#         type = "integer",
#         range = range,
#         inclusive = c(TRUE, TRUE),
#         trans = trans,
#         label = c(period = "Period (Seasonal Frequency)"),
#         finalize = NULL
#     )
# }




