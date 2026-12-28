# FCFLOW TALBE HELPERS ----


# COMBINING MODEL TABLES -----

#' Combine Model Tables
#'
#' Combines several Model Tables into one and numbers the models again, so that each model has
#' its own `.model_id`.
#'
#' @param ... Model Tables (class `fc_tbl`).
#'
#' @return A Model Table with the columns `.model_id`, `.model` and `.model_desc`.
#'
#' @details
#' `combine_fc_tables()` removes the `.type` and `.calibration_data` columns of calibrated
#' tables, with a message. Run [fc_calibrate()] on the combined table to calibrate it again.
#'
#' If you trained the models on different datasets, run [fc_refit()] to train them all on the
#' same data.
#'
#' @seealso
#' - [combine_fc_tables()]: Combine Model Tables
#' - [add_fc_model()]: Add a model to a Model Table
#' - [drop_fc_model()]: Drop models from a Model Table
#' - [update_model_description()]: Change the description of a model
#' - [update_fc_model()]: Replace a model
#' - [pluck_fc_model()]: Extract a model
#'
#' @examples
#' library(parsnip)
#' library(rsample)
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
#' model_fit_ets <- exp_smoothing() %>%
#'     set_engine("ets") %>%
#'     fit(value ~ date, training(splits))
#'
#' # Multiple Model Tables
#' model_tbl_1 <- fc_table(model_fit_arima)
#' model_tbl_2 <- fc_table(model_fit_ets)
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

    # bind_rows() keeps the attributes of the first table only. fc_calibrate()
    # needs the refit dates whichever table was refit.
    refit_info <- purrr::compact(purrr::map(unname(list(...)), ~ attr(.x, "fc_refit", exact = TRUE)))
    attr(ret, "fc_refit") <- if (length(refit_info) > 0) purrr::reduce(refit_info, combine_refit_info)

    return(ret)

}

# ADD MODEL -----

#' Add a model to a Model Table
#'
#' Adds a fitted model as a new row, using [combine_fc_tables()]. This numbers the models again
#' and removes any calibration data, so run [fc_calibrate()] afterwards.
#'
#' @param object A Model Table (class `fc_tbl`).
#' @param model A fitted parsnip model (`model_fit`) or `workflow`.
#' @param location Where to add the model. Either "top" or "bottom". Default: "bottom".
#'  Any other value is an error.
#'
#' @return A Model Table with the columns `.model_id`, `.model` and `.model_desc`.
#'
#' @seealso
#' - [combine_fc_tables()]: Combine Model Tables
#' - [add_fc_model()]: Add a model to a Model Table
#' - [drop_fc_model()]: Drop models from a Model Table
#' - [update_model_description()]: Change the description of a model
#' - [update_fc_model()]: Replace a model
#' - [pluck_fc_model()]: Extract a model
#'
#' @examples
#' \donttest{
#' library(parsnip)
#' library(rsample)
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

#' Drop models from a Model Table
#'
#' Removes one or more models by ID. The other models keep their IDs and calibration data.
#'
#' @param object A Model Table (class `fc_tbl`).
#' @param .model_id One or more numbers matching the `.model_id` of the models to drop.
#'  `drop_fc_model()` ignores an ID that is not in the table.
#'
#' @return The Model Table without the dropped models.
#'
#' @seealso
#' - [combine_fc_tables()]: Combine Model Tables
#' - [add_fc_model()]: Add a model to a Model Table
#' - [drop_fc_model()]: Drop models from a Model Table
#' - [update_model_description()]: Change the description of a model
#' - [update_fc_model()]: Replace a model
#' - [pluck_fc_model()]: Extract a model
#'
#' @examples
#' \donttest{
#' m750_models %>%
#'     drop_fc_model(.model_id = 2)
#' }
#'
#' @export
drop_fc_model <- function(object, .model_id) {

    if (!rlang::is_bare_numeric(.model_id)){
        rlang::abort(".model_id must be numeric")
    }

    if (!is_fc_table(object)){
        rlang::abort("object must be a Model Table (class 'fc_tbl'). Try using `fc_table()`.")
    }

    ret <- object %>%
           dplyr::filter(!(.model_id %in% !!.model_id))

    return(ret)

}

# UPDATE MODEL ----

#' Replace a model in a Model Table
#'
#' Replaces the model with the given ID, and its description, with a new fitted model.
#'
#' @param object A Model Table.
#' @param .model_id A single number matching the `.model_id` of the model to replace.
#'  An ID that is not in the table is an error.
#' @param .new_model A fitted `workflow`, `model_fit` or `fc_ensemble` object.
#'
#' @return The updated Model Table.
#'
#' @details
#' In a calibrated Model Table, the stored predictions belong to the old model. For the
#' replaced model, `update_fc_model()` sets `.type` and the `.prediction` and `.residuals`
#' columns of `.calibration_data` to `NA`, and a message asks you to run [fc_calibrate()] again.
#'
#' Until you do, [fc_accuracy()] returns `NA` for that model with a warning. [fc_forecast()]
#' still forecasts it over the calibration window or with `h`, because the dates and actual
#' values stay, but its intervals are `NA`.
#'
#' @seealso
#' - [combine_fc_tables()]: Combine Model Tables
#' - [add_fc_model()]: Add a model to a Model Table
#' - [drop_fc_model()]: Drop models from a Model Table
#' - [update_model_description()]: Change the description of a model
#' - [update_fc_model()]: Replace a model
#' - [pluck_fc_model()]: Extract a model
#'
#' @examples
#' \donttest{
#' library(parsnip)
#' library(rsample)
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
    # A factor has no level for the new description
    object$.model_desc      <- as.character(object$.model_desc)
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

#' Change the description of a model
#'
#' Sets the description of the model with the given ID. [fc_refit()] keeps a description that
#' you set.
#'
#' @param object A Model Table.
#' @param .model_id A single number matching the `.model_id` of the model to update.
#'  An ID that is not in the table is an error.
#' @param .new_model_desc The new description, as a single string.
#'
#' @return The updated Model Table.
#'
#' @seealso
#' - [combine_fc_tables()]: Combine Model Tables
#' - [add_fc_model()]: Add a model to a Model Table
#' - [drop_fc_model()]: Drop models from a Model Table
#' - [update_model_description()]: Change the description of a model
#' - [update_fc_model()]: Replace a model
#' - [pluck_fc_model()]: Extract a model
#'
#' @examples
#'
#' m750_models %>%
#'     update_model_description(2, "GLMNET - Elastic Net")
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

    # A factor has no level for the new description
    object$.model_desc      <- as.character(object$.model_desc)
    object$.model_desc[row] <- as.character(.new_model_desc)

    object
}





# PULL / PLUCK FCFLOW MODEL ----

#' Extract a model from a Model Table
#'
#' Returns the fitted model with the given ID.
#'
#' @param object A Model Table.
#' @param .model_id A single number matching the `.model_id` of the model to extract.
#'  An ID that is not in the table is an error.
#'
#' @return The fitted parsnip model or workflow.
#'
#' @seealso
#' - [combine_fc_tables()]: Combine Model Tables
#' - [add_fc_model()]: Add a model to a Model Table
#' - [drop_fc_model()]: Drop models from a Model Table
#' - [update_model_description()]: Change the description of a model
#' - [update_fc_model()]: Replace a model
#' - [pluck_fc_model()]: Extract a model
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

