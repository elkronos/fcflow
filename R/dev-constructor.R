#' Construct a bridge object for a new fcflow model
#'
#' Use `new_fc_bridge()` in the fit function of a parsnip engine you add. It
#' bundles the fitted models with the training data, and fcflow recognises the
#' result as one of its models.
#'
#' @param class Character vector. The class of the bridge object, which you use
#'  to write its `print()` and `predict()` methods.
#' @param models A list of one or more fitted models, named `model_1`,
#'  `model_2` and so on.
#' @param data A data frame with 4 columns: the date column, with the same name
#'  as in the input data, `.actual`, `.fitted` and `.residuals`.
#' @param extras An optional list for anything else the predict method needs,
#'  such as a preprocessing recipe.
#' @param desc An optional string that describes the model. `print()` shows it, and
#'  [get_model_description()] returns it.
#'
#' @return A list with the elements `models`, `data`, `extras` and `desc`, and the
#'  classes `class` and `"fc_bridge"`. The function stops when an argument does
#'  not have the form described above.
#'
#' @examples
#' library(dplyr)
#' library(lubridate)
#' library(timetk)
#'
#' lm_model <- lm(value ~ as.numeric(date) + hour(date) + wday(date, label = TRUE),
#'                data = taylor_30_min)
#'
#' data = tibble(
#'     date        = taylor_30_min$date, # Use the name of the date column in the modeled data
#'     # The next three names are fixed
#'     .actual     = taylor_30_min$value,
#'     .fitted     = lm_model$fitted.values %>% as.numeric(),
#'     .residuals  = lm_model$residuals %>% as.numeric()
#' )
#'
#' new_fc_bridge(
#'     class  = "lm_time_series_impl",
#'     models = list(model_1 = lm_model),
#'     data   = data,
#'     extras = NULL
#' )
#'
#'
#' @export
new_fc_bridge <- function(class, models, data, extras = NULL, desc = NULL) {

    if (missing(class)) rlang::abort("'class' must be a character vector. This is used to define a print method.")
    if (!is.character(class)) rlang::abort("'class' must be a character vector. This is used to define a print method.")

    msg <- "'models' should be a list:\n 1. The first model should named 'model_1'.\n 2. Subsequent models should be named 'model_2' and so on."
    if (missing(models)) rlang::abort(paste0("'models' is missing.\n\n", msg))
    if (!is.list(models)) rlang::abort(paste0("'models' is not a list().\n\n", msg))
    model_names <- names(models)
    if (length(models) == 0 || is.null(model_names) || !isTRUE(all(stringr::str_detect(model_names, pattern = "^model_")))) {
        rlang::abort(paste0("'models' has missing or bad list names. Try naming 'model_1'.\n\n", msg))
    }

    msg <- "'data' should be a data frame (or tibble) containing 4 columns:\n 1. date column (with name that matches input data)\n 2. .actual (these are the original values your model trains from)\n 3. .fitted (these are your model's in-sample training results)\n 4. .residuals (these are your model's in-sample errors)"
    if (missing(data)) rlang::abort(paste0("'data' is missing.\n\n", msg))
    if (!is.data.frame(data)) rlang::abort(paste0("'data' is not a data.frame\n\n", msg))
    if (ncol(data) != 4) rlang::abort(paste0("'data' does not have 4 columns\n\n", msg))
    if (!all(c(".actual", ".fitted", ".residuals") %in% names(data))) {
        rlang::abort(paste0("Column names don't contain: .actual, .fitted, and .residuals.\n\n", msg))
    }

    msg <- "'extras' should be a list. It's often used for adding preprocessing recipes."
    if (!is.null(extras)) {
        if (!is.list(extras)) rlang::abort(msg)
    }

    msg <- "'desc' should be a single character value. It's often used for printing a description of your model using a print method."
    if (!is.null(desc)) {
        if (!is.character(desc)) rlang::abort(paste0("'desc' is not of class character.\n", msg))
        if (length(desc) != 1) rlang::abort(paste0("'desc' length is not 1.\n", msg))
    }

    # CONSTRUCTOR
    ret <- list(
        models = models,
        data   = data,
        extras = extras,
        desc   = desc
    )

    class(ret) <- c(class, "fc_bridge")

    return(ret)

}

#' @export
print.fc_bridge <- function(x, ...) {
    if (!is.null(x$desc)) cat(paste0(x$desc, "\n"))
    print(x$models)
    invisible(x)
}
