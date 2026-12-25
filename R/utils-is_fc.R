#' Test if an object contains a fitted fcflow model
#'
#' @param object The object to test.
#'
#' @return `TRUE` for a trained workflow or a fitted parsnip model that contains a model
#'  from fcflow, otherwise `FALSE`.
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

#' Test if an object is a Model Table
#'
#' @param object The object to test.
#'
#' @return `TRUE` if the object has the class `fc_tbl`, otherwise `FALSE`.
#'
#' @keywords internal
#' @export
is_fc_table <- function(object) {
    inherits(object, "fc_tbl")
}

#' Test if a Model Table has been calibrated
#'
#' @param object The object to test.
#'
#' @return `TRUE` if the object has the columns `.type` and `.calibration_data`,
#'  otherwise `FALSE`.
#'
#' @keywords internal
#' @export
is_calibrated <- function(object) {
    all(c(".type", ".calibration_data") %in% names(object) )
}



#' Test if a table contains residuals
#'
#' @param object The object to test, such as a result of [fc_residuals()].
#'
#' @return `TRUE` if the object has a `.residuals` column, otherwise `FALSE`.
#'
#' @keywords internal
#' @export
is_residuals <- function(object) {
    all(c(".residuals") %in% names(object) )
}
