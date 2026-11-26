# FCFLOW TALBE HELPERS ----


# COMBINING MODEL TABLES -----

#' Combine multiple Model Tables into a single Model Table
#'
#' @param ... Multiple Model Tables (class `fc_tbl`)
#'
#' @details
#' This function combines multiple Model Tables.
#'
#'  - The `.model_id` will automatically be renumbered to ensure
#' each model has a unique ID.
#'  - Only the `.model_id`, `.model`, and `.model_desc` columns will be returned.
#'
#' __Re-Training Models on the Same Datasets__
#'
#' One issue can arise if your models are trained on different datasets.
#' If your models have been trained on different datasets, you can run
#' [fc_refit()] to train all models on the same data.
#'
#' __Re-Calibrating Models__
#'
#' If your data has been calibrated using [fc_calibrate()],
#' the `.test` and `.calibration_data` columns will be removed.
#' To re-calibrate, simply run [fc_calibrate()] on the newly
#' combined Model Table.
#'
#' @seealso
#' - [combine_fc_tables()]: Combine 2 or more Model Tables together
#' - [add_fc_model()]: Adds a new row with a new model to a Model Table
#' - [drop_fc_model()]: Drop one or more models from a Model Table
#' - [update_modeltime_description()]: Updates a description for a model inside a Model Table
#' - [update_fc_model()]: Updates a model inside a Model Table
#' - [pull_modeltime_model()]: Extracts a model from a Model Table
#'
#' @examples
#' library(tidymodels)
#' library(timetk)
#' library(dplyr)
#' library(lubridate)
#'
#' # Setup
#' m750 <- m4_monthly %>% filter(id == "M750")
#'
#' splits <- time_series_split(m750, assess = "3 years", cumulative = TRUE)
#'
#' model_fit_arima <- arima_reg() %>%
#'     set_engine("auto_arima") %>%
#'     fit(value ~ date, training(splits))
#'
#' model_fit_prophet <- prophet_reg() %>%
#'     set_engine("prophet") %>%
#'     fit(value ~ date, training(splits))
#'
#' # Multiple Model Tables
#' model_tbl_1 <- fc_table(model_fit_arima)
#' model_tbl_2 <- fc_table(model_fit_prophet)
#'
#' # Combine
#' combine_fc_tables(model_tbl_1, model_tbl_2)
#'
#' @export
combine_fc_tables <- function(...) {

    dots <- list(...)

    # CHECKS
    meta_data <- tibble::enframe(dots, name = ".id", value = ".model_table")
    validate_fc_table_classes(meta_data, accept_classes = c("fc_tbl"))

    # UNCALIBRATE
    meta_ncol_check_tbl      <- meta_data %>% check_ncols(.model_table, accept_ncol = 3)
    meta_data_fail_check_tbl <- meta_ncol_check_tbl %>% dplyr::filter(fail_check)
    if (nrow(meta_data_fail_check_tbl) > 0) {
        message(stringr::str_glue("Some Model Tables have more than 3 columns, likely due to calibration.
                                  - Models: {stringr::str_c(meta_data_fail_check_tbl$.id, collapse = ', ')} have more than 3 columns.
                                  Calibration data is being removed. Please use `fc_calibrate()` to re-calibrate following combining model tables."))

        dots <- meta_ncol_check_tbl %>%
            dplyr::mutate(.model_table_clean = purrr::map(.model_table, function(df) {
                df %>%
                    dplyr::select(.model_id, .model, .model_desc)
            })) %>%
            dplyr::pull(.model_table_clean)

    }


    # CREATE FCFLOW OBJECT
    combined_tbl <- dplyr::bind_rows(dots)

    # Renumber .model_ids
    ret <- combined_tbl %>%
        dplyr::mutate(.model_id = dplyr::row_number())

    class(ret) <- c("fc_tbl", class(ret)) %>% unique()

    return(ret)

}

# ADD MODEL -----

#' Add a Model into a Model Table
#'
#' @param object Multiple Model Tables (class `fc_tbl`)
#' @param model A model of class `model_fit` or a fitted `workflow` object
#' @param location Where to add the model. Either "top" or "bottom". Default: "bottom".
#'  Any other value is an error.
#'
#' @seealso
#' - [combine_fc_tables()]: Combine 2 or more Model Tables together
#' - [add_fc_model()]: Adds a new row with a new model to a Model Table
#' - [drop_fc_model()]: Drop one or more models from a Model Table
#' - [update_modeltime_description()]: Updates a description for a model inside a Model Table
#' - [update_fc_model()]: Updates a model inside a Model Table
#' - [pull_modeltime_model()]: Extracts a model from a Model Table
#'
#' @examples
#' \donttest{
#' library(tidymodels)
#'
#' model_fit_ets <- exp_smoothing() %>%
#'     set_engine("ets") %>%
#'     fit(value ~ date, training(m750_splits))
#'
#' m750_models %>%
#'     add_fc_model(model_fit_ets)
#' }
#'
#' @export
add_fc_model <- function(object, model, location = "bottom") {

    location <- rlang::arg_match(location, c("bottom", "top"))

    object_1 <- object
    object_2 <- fc_table(model)

    if (location == "bottom") {
        ret <- combine_fc_tables(object_1, object_2)
    } else {
        ret <- combine_fc_tables(object_2, object_1)
    }

    return(ret)

}

# DROP MODEL -----

#' Drop a Model from a Model Table
#'
#' @param object A Model Table (class `fc_tbl`)
#' @param .model_id A numeric value matching the .model_id that you want to drop
#'
#' @seealso
#' - [combine_fc_tables()]: Combine 2 or more Model Tables together
#' - [add_fc_model()]: Adds a new row with a new model to a Model Table
#' - [drop_fc_model()]: Drop one or more models from a Model Table
#' - [update_modeltime_description()]: Updates a description for a model inside a Model Table
#' - [update_fc_model()]: Updates a model inside a Model Table
#' - [pull_modeltime_model()]: Extracts a model from a Model Table
#'
#' @examples
#' \donttest{
#' library(tidymodels)
#'
#'
#' m750_models %>%
#'     drop_fc_model(.model_id = c(2,3))
#' }
#'
#' @export
drop_fc_model <- function(object, .model_id) {

    if (!rlang::is_bare_numeric(.model_id)){
        rlang::abort(".model_id must be numeric")
    }

    if (!is_fc_table(object)){
        rlang::abort("object must be a 'fc_table'")
    }

    ret <- object %>%
           dplyr::filter(!(.model_id %in% !!.model_id))

    return(ret)

}

# UPDATE MODEL ----

#' Update the model by model id in a Model Table
#'
#'
#' @param object A Model Table
#' @param .model_id A single number matching the `.model_id` of the model to update.
#'  An id that is not in the table is an error.
#' @param .new_model A fitted workflow, model_fit, or fc_ensemble object
#'
#' @details
#' If the Model Table is calibrated, the calibration of the replaced model
#' belongs to the old model. Its `.type` is set to `NA`, the `.prediction` and
#' `.residuals` columns of its `.calibration_data` are set to `NA`, and a message
#' asks you to run [fc_calibrate()] again. The time index and actual values
#' of the calibration data are kept, so [fc_forecast()] still forecasts
#' the model over the calibration window or with `h`. Until you calibrate again,
#' [fc_accuracy()] returns `NA` for that model with a warning, and
#' [fc_forecast()] has no residuals to build its intervals from, so they are `NA`.
#'
#' @seealso
#' - [combine_fc_tables()]: Combine 2 or more Model Tables together
#' - [add_fc_model()]: Adds a new row with a new model to a Model Table
#' - [drop_fc_model()]: Drop one or more models from a Model Table
#' - [update_modeltime_description()]: Updates a description for a model inside a Model Table
#' - [update_fc_model()]: Updates a model inside a Model Table
#' - [pull_modeltime_model()]: Extracts a model from a Model Table
#'
#' @examples
#' \donttest{
#' library(tidymodels)
#'
#' model_fit_ets <- exp_smoothing() %>%
#'     set_engine("ets") %>%
#'     fit(value ~ date, training(m750_splits))
#'
#' m750_models %>%
#'     update_fc_model(1, model_fit_ets)
#' }
#'
#' @export
update_fc_model <- function(object, .model_id, .new_model) {
    UseMethod("update_fc_model", object)
}


#' @export
update_fc_model.fc_tbl <- function(object, .model_id, .new_model) {

    # Check .new_model is a trained model
    if (!is_trained(.new_model)) {
        rlang::abort("Could not update the model. The '.new_model' is not a trained model of class 'workflow', 'model_fit', or 'fc_ensemble'.")
    }

    row <- validate_single_model_id(object, .model_id)

    object$.model[[row]]    <- .new_model
    object$.model_desc[row] <- get_model_description(.new_model)

    # The stored predictions and residuals belong to the replaced model. The
    # time index and actual values stay, so forecasts with `h` or over the
    # calibration window still work.
    has_type        <- ".type" %in% names(object)
    has_calibration <- ".calibration_data" %in% names(object)
    if (has_type) object$.type[row] <- NA_character_
    if (has_calibration) {
        cal <- object$.calibration_data[[row]]
        if (is.data.frame(cal)) {
            for (col in intersect(c(".prediction", ".residuals"), names(cal))) {
                cal[[col]] <- rep(NA_real_, nrow(cal))
            }
            object$.calibration_data[[row]] <- cal
        }
    }
    if (has_type || has_calibration) {
        cli::cli_inform(c(
            "i" = "Model {(.model_id)} was replaced, so the predictions and residuals of its calibration were removed.",
            "i" = "Run {.fn fc_calibrate} again before computing accuracy or forecast intervals."
        ))
    }

    object

}



# UPDATE MODEL DESCRIPTION ----

#' Update the model description by model id in a Model Table
#'
#' The `update_model_description()` and `update_modeltime_description()` functions
#' are synonyms.
#'
#' @param object A Model Table
#' @param .model_id A single number matching the `.model_id` of the model to update.
#'  An id that is not in the table is an error.
#' @param .new_model_desc Text describing the new model description
#'
#' @seealso
#' - [combine_fc_tables()]: Combine 2 or more Model Tables together
#' - [add_fc_model()]: Adds a new row with a new model to a Model Table
#' - [drop_fc_model()]: Drop one or more models from a Model Table
#' - [update_modeltime_description()]: Updates a description for a model inside a Model Table
#' - [update_fc_model()]: Updates a model inside a Model Table
#' - [pull_modeltime_model()]: Extracts a model from a Model Table
#'
#' @examples
#'
#' m750_models %>%
#'     update_modeltime_description(2, "PROPHET - No Regressors")
#'
#' @export
update_model_description <- function(object, .model_id, .new_model_desc) {
    UseMethod("update_model_description", object)
}


#' @export
update_model_description.fc_tbl <- function(object, .model_id, .new_model_desc) {

    row <- validate_single_model_id(object, .model_id)

    if (length(.new_model_desc) != 1) {
        cli::cli_abort("{.arg .new_model_desc} must be a single description, not length {length(.new_model_desc)}.")
    }

    object$.model_desc[row] <- as.character(.new_model_desc)

    object
}

#' @export
#' @rdname update_model_description
update_modeltime_description <- update_model_description




# PULL / PLUCK FCFLOW MODEL ----

#' Extract model by model id in a Model Table
#'
#' The `pull_modeltime_model()` and `pluck_fc_model()` functions are synonymns.
#'
#' @param object A Model Table
#' @param .model_id A single number matching the `.model_id` of the model to extract.
#'  An id that is not in the table is an error.
#'
#' @seealso
#' - [combine_fc_tables()]: Combine 2 or more Model Tables together
#' - [add_fc_model()]: Adds a new row with a new model to a Model Table
#' - [drop_fc_model()]: Drop one or more models from a Model Table
#' - [update_modeltime_description()]: Updates a description for a model inside a Model Table
#' - [update_fc_model()]: Updates a model inside a Model Table
#' - [pull_modeltime_model()]: Extracts a model from a Model Table
#'
#' @examples
#'
#' m750_models %>%
#'     pluck_fc_model(2)
#'
#' @name pluck_fc_model

#' @export
#' @rdname pluck_fc_model
pluck_fc_model <- function(object, .model_id) {
    UseMethod("pluck_fc_model", object)
}

#' @export
#' @rdname pluck_fc_model
pluck_fc_model.fc_tbl <- function(object, .model_id) {

    row <- validate_single_model_id(object, .model_id)

    object$.model[[row]]
}

#' @export
#' @rdname pluck_fc_model
pull_modeltime_model <- pluck_fc_model

