# MODELTIME RESIDUALS ----

#' Extract Residuals Information
#'
#' This is a convenience function to unnest model residuals
#'
#' @param object A Modeltime Table
#' @param new_data A `tibble` to predict and calculate residuals on.
#'  If provided, overrides any calibration data.
#' @param quiet Hide errors (`TRUE`, the default), or display them as they occur?
#'  Passed to [modeltime_calibrate()] when `new_data` is provided.
#' @param ... Passed to [modeltime_calibrate()] when `new_data` is provided,
#'  for example `id`.
#'
#' @return A tibble with residuals. When the table was calibrated with `id`, the
#'  tibble has the id column, and its name is stored in the attribute
#'  `modeltime_id_cols`. [modeltime_residuals_test()] and
#'  [plot_modeltime_residuals()] use it to find the series.
#'
#' @examples
#' library(dplyr)
#' library(lubridate)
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
#' # ---- MODELTIME TABLE ----
#'
#' models_tbl <- modeltime_table(
#'     model_fit_prophet
#' )
#'
#' # ---- RESIDUALS ----
#'
#' # In-Sample
#' models_tbl %>%
#'     modeltime_calibrate(new_data = training(splits)) %>%
#'     modeltime_residuals() %>%
#'     plot_modeltime_residuals(.interactive = FALSE)
#'
#' # Out-of-Sample
#' models_tbl %>%
#'     modeltime_calibrate(new_data = testing(splits)) %>%
#'     modeltime_residuals() %>%
#'     plot_modeltime_residuals(.interactive = FALSE)
#'
#'
#' @name modeltime_residuals
NULL

#' @export
#' @rdname modeltime_residuals
modeltime_residuals <- function(object, new_data = NULL, quiet = TRUE, ...) {
    if (!is_calibrated(object)) {
       if (is.null(new_data)) {
           rlang::abort("Modeltime Table must be calibrated (see 'modeltime_calibrate()') or include 'new_data'.")
       }
    }

    UseMethod("modeltime_residuals")
}

#' @export
modeltime_residuals.default <- function(object, new_data = NULL, quiet = TRUE, ...) {
    rlang::abort(stringr::str_glue("Received an object of class: {class(object)[1]}. Expected an object of class:\n 1. 'mdl_time_tbl' - A Model Time Table made with 'modeltime_table()' and calibrated with 'modeltime_calibrate()'."))
}


#' @export
modeltime_residuals.mdl_time_tbl <- function(object, new_data = NULL, quiet = TRUE, ...) {

    data <- object

    # Handle New Data ----
    if (!is.null(new_data)) {
        data <- data %>%
            modeltime_calibrate(new_data = new_data, quiet = quiet, ...)
    }

    # Calibration made before modeltime_refit(): say so (once per session)
    inform_calibration_before_refit(data)


    # Residuals Extraction ----
    # The first column of each calibration data frame is its time index.
    # Rename it there, so extra columns in the table cannot shift it.
    ret <- data %>%
        dplyr::ungroup() %>%
        dplyr::select(-".model") %>%
        dplyr::mutate(.calibration_data = purrr::map(.calibration_data, function(cal) {
            if (is.data.frame(cal) && ncol(cal) > 0) names(cal)[1] <- ".index"
            cal
        })) %>%
        tidyr::unnest(.calibration_data)

    # Record the id columns of calibration with `id`, so that columns added
    # to the residuals later are not taken for series ids
    cal_1 <- first_calibration_data(data)
    attr(ret, "modeltime_id_cols") <- if (is.data.frame(cal_1)) {
        setdiff(names(cal_1)[-1], c(".actual", ".prediction", ".residuals"))
    } else {
        character()
    }

    return(ret)
}




