#' Scale forecast analysis with a Model Table
#'
#' Designed to perform forecasts at scale using models created with
#' `fcflow`, `parsnip`, `workflows`, and regression modeling extensions
#' in the `tidymodels` ecosystem.
#'
#' @param ... Fitted `parsnip` model or `workflow` objects. The name of an
#'  argument, such as `fc_table(arima = model_fit_arima)`, becomes the description
#'  of its model.
#' @param .l A list containing fitted `parsnip` model or `workflow` objects.
#'  The names of the list become the descriptions of the models.
#'
#' @details
#'
#' `fc_table()`:
#'
#' 1. Creates a table of models
#' 2. Validates that all objects are models (parsnip or workflows objects) and
#'  all models have been fitted (trained)
#' 3. Provides an ID and Description of the models. A model with a name in the
#'  list gets the name as its description (`.model_desc`). The other models get
#'  a description made from the model, such as "ARIMA(0,1,1)".
#'
#' `as_fc_table()`:
#'
#' Converts a `list` of models to a model table. Useful if programatically creating
#' Model Tables from models stored in a `list`.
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
#' # Split Data 80/20
#' splits <- initial_time_split(m750, prop = 0.9)
#'
#' # --- MODELS ---
#'
#' # Model 1: prophet ----
#' model_fit_prophet <- prophet_reg() %>%
#'     set_engine(engine = "prophet") %>%
#'     fit(value ~ date, data = training(splits))
#'
#'
#' # ---- MODEL TABLE ----
#'
#' # Make a Model Table
#' models_tbl <- fc_table(
#'     model_fit_prophet
#' )
#'
#' # Can also convert a list of models
#' list(model_fit_prophet) %>%
#'     as_fc_table()
#'
#' # ---- CALIBRATE ----
#'
#' calibration_tbl <- models_tbl %>%
#'     fc_calibrate(new_data = testing(splits))
#'
#' # ---- ACCURACY ----
#'
#' calibration_tbl %>%
#'     fc_accuracy()
#'
#' # ---- FORECAST ----
#'
#' calibration_tbl %>%
#'     fc_forecast(
#'         new_data    = testing(splits),
#'         actual_data = m750
#'     )
#'
#' @export
#' @name fc_table
fc_table <- function(...) {
    as_fc_table(list(...))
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
as_fc_table <- function(.l) {

    ret <- tibble::tibble(
        .model = .l
    ) %>%
        tibble::rowid_to_column(var = ".model_id")

    # CHECKS
    validate_model_classes(ret, accept_classes = c("model_fit", "workflow", "fc_ensemble"))
    validate_models_are_trained(ret)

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


