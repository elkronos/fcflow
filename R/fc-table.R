#' Create a Model Table
#'
#' Collects fitted models in one table, so that you can calibrate, compare, refit and forecast
#' them together.
#'
#' @param ... Fitted parsnip models or workflows. The name of an
#'  argument, such as `fc_table(arima = model_fit_arima)`, becomes the description
#'  of its model.
#' @param .l A list of fitted parsnip models or workflows.
#'  The names of the list become the descriptions of the models.
#' @param date_var The name of the date column of the rows, as a string. All models keep it.
#'  There is no data yet, so the first function that gets some checks the name. `NULL` (the
#'  default) keeps the choice of each model, if any. See [fc_calibrate()].
#'
#' @return A Model Table: a tibble of class `fc_tbl` with one row per model and the columns
#'  `.model_id`, `.model` and `.model_desc`.
#'
#' @details
#'
#' Use `as_fc_table()` for models that you stored in a list.
#'
#' Both functions stop with an error when an object is not a parsnip model or workflow, or
#' when a model is not fitted. A model without a name gets a description made from the model,
#' such as "ARIMA(0,1,1)".
#'
#' @examples
#' library(dplyr)
#' library(timetk)
#' library(parsnip)
#' library(rsample)
#'
#' # Data
#' m750 <- m4_monthly %>% filter(id == "M750")
#'
#' # Split Data 90/10
#' splits <- initial_time_split(m750, prop = 0.9)
#'
#' # Models
#'
#' # Model 1: auto_arima
#' model_fit_arima <- arima_reg() %>%
#'     set_engine(engine = "auto_arima") %>%
#'     fit(value ~ date, data = training(splits))
#'
#'
#' # Model table
#'
#' # Make a Model Table
#' models_tbl <- fc_table(
#'     model_fit_arima
#' )
#'
#' # Can also convert a list of models
#' list(model_fit_arima) %>%
#'     as_fc_table()
#'
#' # Calibrate
#'
#' calibration_tbl <- models_tbl %>%
#'     fc_calibrate(new_data = testing(splits))
#'
#' # Accuracy
#'
#' calibration_tbl %>%
#'     fc_accuracy()
#'
#' # Forecast
#'
#' calibration_tbl %>%
#'     fc_forecast(
#'         new_data    = testing(splits),
#'         actual_data = m750
#'     )
#'
#' @export
#' @name fc_table
fc_table <- function(..., date_var = NULL) {
    as_fc_table(list(...), date_var = date_var)
}

# The names of a list of models, NA for the models without a name
model_list_names <- function(models) {
    nms <- names(models)
    if (is.null(nms)) return(rep(NA_character_, length(models)))
    nms[!is.na(nms) & !nzchar(nms)] <- NA_character_
    unname(nms)
}

#' @export
print.fc_tbl <- function(x, ...) {
    cat("# Model Table\n")
    y <- x
    class(y) <- class(y)[!(class(y) %in% c("fc_tbl"))]
    print(y, ...)
    invisible(x)
}

#' @export
#' @rdname fc_table
as_fc_table <- function(.l, date_var = NULL) {

    check_date_var_arg(date_var)

    ret <- tibble::tibble(
        .model = .l
    ) %>%
        tibble::rowid_to_column(var = ".model_id")

    # CHECKS
    validate_model_classes(ret, accept_classes = c("model_fit", "workflow", "fc_ensemble"))
    validate_models_are_trained(ret)

    # There is no data yet: the functions that get some check the name
    ret$.model <- set_named_dates(ret$.model, date_var)

    # CREATE FCFLOW OBJECT
    # A model with a name in the list is described by its name
    user_desc <- model_list_names(.l)
    ret <- ret %>%
        dplyr::mutate(.model_desc = dplyr::coalesce(
            .env$user_desc,
            unname(purrr::map_chr(.model, .f = get_model_description))
        ))

    class(ret) <- c("fc_tbl", class(ret))

    return(ret)
}


