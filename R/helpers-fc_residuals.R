# HELPERS FOR FCFLOW RESIDUALS ----

#' Extracts fcflow residuals data from a fcflow Model
#'
#' If a fcflow model contains `data` with residuals information,
#' this function will extract the data frame.
#'
#' @param object A fitted `parsnip` / `fcflow` model or `workflow`
#'
#' @return A `tibble` containing the model timestamp, actual, fitted, and residuals data
#'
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

