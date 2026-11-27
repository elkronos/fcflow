#' Test if object contains a fitted fcflow model
#'
#' This function returns `TRUE` for trained workflows and parsnip objects
#' that contain fcflow models
#'
#' @param object An object to detect if contains a fitted fcflow model
#'
#' @keywords internal
#' @export
is_fc_model <- function(object) {
    UseMethod("is_fc_model", object)
}

#' @export
is_fc_model.default <- function(object) {
    FALSE
}

#'@export
is_fc_model.workflow <- function(object) {
    inherits(object$fit$fit$fit, "fc_bridge")
}

#' @export
is_fc_model.model_fit <- function(object) {
    inherits(object$fit, "fc_bridge")
}

#' Test if object is a Model Table
#'
#' This function returns `TRUE` for objects that contain class `fc_tbl`
#'
#' @param object An object to detect if is a Model Table
#'
#' @keywords internal
#' @export
is_fc_table <- function(object) {
    inherits(object, "fc_tbl")
}

#' Test if a Model Table has been calibrated
#'
#' This function returns `TRUE` for objects that contains columns
#' ".type" and ".calibration_data"
#'
#' @param object An object to detect if is a Calibrated Model Table
#'
#' @keywords internal
#' @export
is_calibrated <- function(object) {
    all(c(".type", ".calibration_data") %in% names(object) )
}



#' Test if a table contains residuals.
#'
#' This function returns `TRUE` for objects that contains the column name '.residuals'.
#'
#' @param object An object to detect if it provides from fcflow::fc_residuals().
#'
#' @keywords internal
#' @export
is_residuals <- function(object) {
    all(c(".residuals") %in% names(object) )
}
