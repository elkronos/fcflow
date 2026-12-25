# PARSNIP HELPERS ----

#' Get the formula of a fitted parsnip model
#'
#' @param object A fitted parsnip model (class `model_fit`).
#'
#' @return The formula the model was fitted with. The function stops when the fitted
#'  model does not store one. Use a workflow for such a model.
#'
#' @export
pull_parsnip_preprocessor <- function(object) {
    UseMethod("pull_parsnip_preprocessor", object)
}

#' @export
pull_parsnip_preprocessor.model_fit <- function(object) {

    form <- NULL

    fit_interface <- object$spec$method$fit$interface

    if (fit_interface == "formula") {

        # Formula interface includes preprocessing internally to the object's fit method
        # - Need to extract formula using find_formula()

        form <- object %>% find_parsnip_formula_form()

    } else {

        # fit_interface is either "data.frame" or "matrix"

        form <- object %>% find_parsnip_formula_matrix()

    }

    if (is.null(form)) {
        rlang::abort("The model formula could not be located. Consider using a 'workflow()' instead to ensure model refitting is possible.")
    }

    return(form)

}

find_parsnip_formula_form <- function(object) {

    if (is_fc_model(object)){
        object <- object$fit$models$model_1
    } else {
        object <- object$fit
    }

    find_formula(object)
}

find_parsnip_formula_matrix <- function(object) {

    form <- NULL

    # check for formula in object$peproc$terms
    if ("terms" %in% names(object$preproc)) {
        if (inherits(object$preproc$terms, "formula")) {
            form <- stats::formula(object$preproc$terms)
        }
    }

    return(form)
}


# FORMULA SEARCH ----

# Finds the formula stored in a fitted model object: an S4 slot or a list
# element. Fits often store several (glm: formula and terms; gam: formula,
# terms, pred.formula and pterms), so "formula" is preferred, then "terms",
# then the first one found. glm keeps the dot of `y ~ .` in "formula", and a
# refit would expand it to the columns of the new data. "terms" has the
# predictors of the fit, so it comes first for such a formula. When the first level has none, a list stored
# under the exact name "formula" is searched. Returns NULL when there is no
# formula.
find_formula <- function(object) {

    if (isS4(object)) {
        slots    <- methods::slotNames(object)
        elements <- purrr::map(slots, ~ methods::slot(object, .x))
        names(elements) <- slots
    } else if (is.list(object)) {
        elements <- unclass(object)
    } else {
        return(NULL)
    }

    if (length(elements) == 0) return(NULL)

    form <- pick_stored_formula(elements)

    if (is.null(form) && !isS4(object)) {
        nested <- elements[["formula"]]
        if (is.list(nested) && !isS4(nested)) {
            form <- pick_stored_formula(unclass(nested))
        }
    }

    form
}

pick_stored_formula <- function(elements) {

    is_form <- purrr::map_lgl(elements, rlang::is_formula)
    if (!any(is_form)) return(NULL)

    nms <- names(elements)
    if (is.null(nms)) nms <- rep("", length(elements))

    candidates <- which(is_form)
    ranked     <- c(
        candidates[nms[candidates] == "formula"],
        candidates[nms[candidates] == "terms"],
        candidates
    )

    form <- stats::formula(elements[[ranked[1]]])
    if ("." %in% all.vars(form) && inherits(elements[["terms"]], "terms")) {
        form <- stats::formula(elements[["terms"]])
    }
    form
}

# Left-hand side of the stored formula, or NULL when there is no formula or
# it is one-sided
find_formula_lhs <- function(object) {

    form <- find_formula(object)
    if (is.null(form)) return(NULL)

    rlang::f_lhs(form)
}
