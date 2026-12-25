# HELPERS FOR FCFLOW RESIDUALS ----

#' Extracts residuals data from an fcflow model
#'
#' If an fcflow model contains `data` with residuals information,
#' this function will extract the data frame.
#'
#' @param object A fitted `parsnip` / `fcflow` model or `workflow`
#'
#' @return A `tibble` containing the model timestamp, actual, fitted, and residuals data.
#'  `.residuals` holds the residuals of the engine. For some models these are not
#'  `.actual - .fitted`: they are relative errors for ETS and ADAM models with a
#'  multiplicative error, and on the transformed scale with a Box-Cox `lambda`.
#'  [fc_calibrate()] and [fc_residuals()] always use actual minus prediction.
#'
#' @export
pull_fc_residuals <- function(object) {
    UseMethod("pull_fc_residuals")
}

#' @export
pull_fc_residuals.model_fit <- function(object) {

    if (is_fc_model(object)) {
        ret <- object$fit$data %>% tibble::as_tibble()
    } else {
        ret <- NA
    }

    return(ret)

}

#' @export
pull_fc_residuals.workflow <- function(object) {

    if (is_fc_model(object)) {
        ret <- object$fit$fit$fit$data %>% tibble::as_tibble()
    } else {
        ret <- NA
    }

    return(ret)

}

