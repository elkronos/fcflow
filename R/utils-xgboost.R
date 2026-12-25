# XGBOOST UTILITIES ----


#' Wrapper for parsnip::xgb_train
#'
#' Leaves out rows where `y` is `NA`, `NaN` or infinite, because xgboost does not
#' accept missing labels. The boosted models pass the residuals of the first model as
#' `y`, and those are missing where the outcome has gaps.
#'
#' @inheritParams parsnip::xgb_train
#' @param validation The proportion of rows, in `[0, 1)`, to hold out at random
#'  for performance assessment and early stopping.
#' @param early_stop `NULL` or a whole number of at least 2: training stops after
#'  this many iterations without improvement. Performance comes from the validation
#'  set if `validation` is above 0, otherwise from the training set. A value of
#'  `nrounds` or more becomes `nrounds - 1`, with a warning.
#' @param weights `NULL` or a numeric vector with one weight per row of `x`. The
#'  weights of rows that are left out are left out too.
#'
#' @keywords internal
#' @export
xgboost_impl <- function(x, y,
                         max_depth = 6, nrounds = 15, eta  = 0.3, colsample_bynode = NULL,
                         colsample_bytree = NULL, min_child_weight = 1, gamma = 0, subsample = 1,
                         validation = 0, early_stop = NULL, objective = NULL, counts = TRUE,
                         event_level = c("first", "second"), weights = NULL, ...) {

    check_engine_pkg("xgboost")
    check_xgboost_parsnip()

    if (!is.null(colsample_bytree)) {
        if (colsample_bytree == 1) {
            if (counts) {
                rlang::warn("`colsample_bytree = 1` with `counts = TRUE` will only sample a single column.
                            Set `counts = FALSE` to use a proportion (100% of columns).")
            }
        }
    }
    if (!is.null(colsample_bynode)) {
        if (colsample_bynode == 1) {
            if (counts) {
                rlang::warn("`colsample_bynode = 1` with `counts = TRUE` will only sample a single column.
                            Set `counts = FALSE` to use a proportion (100% of columns).")
            }
        }
    }

    # xgboost rejects missing labels; the boosted models still predict every
    # row afterwards
    if (is.null(dim(y))) {
        keep <- if (is.numeric(y)) is.finite(y) else !is.na(y)
        if (!any(keep)) {
            cli::cli_abort("XGBoost has no finite values of {.arg y} to train on.")
        }
        if (!all(keep)) {
            x <- x[keep, , drop = FALSE]
            y <- y[keep]
            if (length(weights) == length(keep)) weights <- weights[keep]
        }
    }

    parsnip::xgb_train(x, y,
                       max_depth = max_depth,
                       nrounds = nrounds,
                       eta  = eta,
                       colsample_bynode = colsample_bynode,
                       colsample_bytree = colsample_bytree,
                       min_child_weight = min_child_weight,
                       gamma = gamma,
                       subsample = subsample,
                       validation = validation,
                       early_stop = early_stop,
                       objective = objective,
                       counts = counts,
                       event_level = event_level,
                       weights = weights,
                       ...)

}

#' Wrapper for xgboost::predict
#'
#' @inheritParams stats::predict
#' @param newdata The new data to predict: a data frame, a matrix or an `xgb.DMatrix`.
#'
#' @keywords internal
#' @export
xgboost_predict <- function(object, newdata, ...) {

    # Loading xgboost registers its predict() method. parsnip's predict() loads
    # it too (load_libs()), so this matters for direct calls of this function
    check_engine_pkg("xgboost")

    if (!inherits(newdata, "xgb.DMatrix")) {
        newdata <- as.matrix(newdata)
        newdata <- xgboost::xgb.DMatrix(data = newdata, missing = NA)
    }

    res <- stats::predict(object, newdata, ...)

    # to work for all xgboost versions
    if (is.null(object$params)) {
        objective <- attr(object, "params")$objective
        num_class <- attr(object, "params")$num_class
    } else {
        objective <- object$params$objective
        num_class <- object$params$num_class
    }

    # xgboost does not store an objective that is a function. Its predictions
    # are then used as they are, as parsnip does.
    if (!is.character(objective)) return(res)

    x = switch(
        objective,
        "reg:linear" = , "reg:logistic" = , "binary:logistic" = res,
        "binary:logitraw" = stats::binomial()$linkinv(res),
        "multi:softprob" = matrix(res, ncol = num_class, byrow = TRUE),
        res
    )
    x
}
