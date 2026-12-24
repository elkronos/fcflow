# FCFLOW RESIDUALS ----

#' Extract Residuals Information
#'
#' This is a convenience function to unnest model residuals
#'
#' @param object A Model Table
#' @param new_data A `tibble` to predict and calculate residuals on, or resamples
#'  (see [fc_calibrate()]).
#'  If provided, overrides any calibration data.
#' @param quiet Hide errors (`TRUE`, the default), or display them as they occur?
#'  Passed to [fc_calibrate()] when `new_data` is provided.
#' @param ... Passed to [fc_calibrate()] when `new_data` is provided: only
#'  `id`, the series identifier column. Other arguments are ignored with a
#'  warning, and so is `id` without `new_data`.
#'
#' @return A tibble with residuals. When the table was calibrated with `id`, the
#'  tibble has the id column, and its name is stored in the attribute
#'  `fc_id_cols`. [fc_residuals_test()] and
#'  [plot_fc_residuals()] use it to find the series. A table calibrated on
#'  resamples also gives the columns `.resample` and `.horizon`, and each resample
#'  counts as a series.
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
#' # Model 1: auto_arima ----
#' model_fit_arima <- arima_reg() %>%
#'     set_engine(engine = "auto_arima") %>%
#'     fit(value ~ date, data = training(splits))
#'
#'
#' # ---- MODEL TABLE ----
#'
#' models_tbl <- fc_table(
#'     model_fit_arima
#' )
#'
#' # ---- RESIDUALS ----
#'
#' # In-Sample
#' models_tbl %>%
#'     fc_calibrate(new_data = training(splits)) %>%
#'     fc_residuals() %>%
#'     plot_fc_residuals(.interactive = FALSE)
#'
#' # Out-of-Sample
#' models_tbl %>%
#'     fc_calibrate(new_data = testing(splits)) %>%
#'     fc_residuals() %>%
#'     plot_fc_residuals(.interactive = FALSE)
#'
#'
#' @name fc_residuals
NULL

#' @export
#' @rdname fc_residuals
fc_residuals <- function(object, new_data = NULL, quiet = TRUE, ...) {
    if (!is_calibrated(object)) {
       if (is.null(new_data)) {
           rlang::abort("Model Table must be calibrated (see 'fc_calibrate()') or include 'new_data'.")
       }
    }

    UseMethod("fc_residuals")
}

#' @export
fc_residuals.default <- function(object, new_data = NULL, quiet = TRUE, ...) {
    rlang::abort(stringr::str_glue("Received an object of class: {class(object)[1]}. Expected an object of class:\n 1. 'fc_tbl' - A Model Table made with 'fc_table()' and calibrated with 'fc_calibrate()'."))
}


#' @export
fc_residuals.fc_tbl <- function(object, new_data = NULL, quiet = TRUE, ...) {

    data <- object

    # fc_calibrate() takes `id` from ... when new_data is given; a warning
    # names the other arguments
    calibrate_args <- calibrate_dots(
        rlang::enquos(...), fn = "fc_residuals", calibrates = !is.null(new_data)
    )

    # Handle New Data ----
    if (!is.null(new_data)) {
        data <- rlang::eval_tidy(rlang::quo(
            fc_calibrate(data, new_data = new_data, quiet = quiet, !!!calibrate_args)
        ))
    }

    # Calibration made before fc_refit(): say so (once per session)
    inform_calibration_before_refit(data)


    # Residuals Extraction ----
    # The first column of each calibration data frame is its time index.
    # Rename it there, so extra columns in the table cannot shift it.
    data <- dplyr::ungroup(data)

    # An id column can have the name of a column of the result
    cal_1 <- first_calibration_data(data)
    clash <- intersect(names(cal_1)[-1], c(".index", setdiff(names(data), c(".model", ".calibration_data"))))
    if (length(clash) > 0) {
        cli::cli_abort("The id column {.field {clash}} has the name of a column in the result of {.fn fc_residuals}. Rename it before calibrating.")
    }

    ret <- data %>%
        dplyr::select(-".model") %>%
        dplyr::mutate(.calibration_data = purrr::map(.calibration_data, function(cal) {
            if (is.data.frame(cal) && ncol(cal) > 0) names(cal)[1] <- ".index"
            cal
        })) %>%
        tidyr::unnest(.calibration_data)

    # Record the id columns of calibration with `id`, so that columns added
    # to the residuals later are not taken for series ids
    attr(ret, "fc_id_cols") <- if (is.data.frame(cal_1)) {
        # Each resample is a series of its own
        c(calibration_id_cols(cal_1), if (is_resampled_calibration(cal_1)) ".resample")
    } else {
        character()
    }

    return(ret)
}




