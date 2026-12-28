# WINDOW FORECAST MODEL ----

#' General interface for window forecast models
#'
#' `window_reg()` creates a _specification_ of a window model, which applies a
#'  function to the last observations of a series and repeats the result as the forecast.
#'
#' @param mode The model mode. The only value is "regression".
#' @param id The name of the column that identifies each series in panel data, as
#'  a string (for example "id"). You cannot tune it.
#' @param window_size The number of observations in the window: a single whole number of
#'  at least 1, `Inf` or `"all"` (default) for the full data set, or a time-based phrase
#'  such as `"12 months"`. With the full data set, the default
#'  `mean()` gives old observations the same weight as recent ones.
#'
#' @return A parsnip model specification of class `window_reg`.
#'
#' @details
#' Choose an engine with `set_engine()`. Without it, the engine is "window_function":
#'
#'  - "window_function": Applies the engine parameter `window_function` to a
#'    window of `window_size` observations
#'
#' @section Engine Details:
#'
#' __window_function__
#'
#' The engine uses [window_function_fit_impl()]. It applies `window_function` to the last
#' `window_size` observations of each series. The function can return one value or several,
#' which the forecast repeats in date order.
#'
#' Common uses:
#'
#'  - __Moving average:__ the mean of the last 20 days
#'  - __Weighted average:__ more weight on the most recent observations
#'  - __Median:__ the median of the last 20 days
#'  - __Repeating values:__ the last 12 observations of a monthly series, as in a
#'    seasonal naive forecast
#'
#' Set `window_function` in `set_engine()`. The default is `mean()`. It accepts:
#'
#'  - A function, for example `mean`. Additional `set_engine()` arguments, such as
#'    `na.rm = TRUE`, go to this function.
#'  - A `purrr`-style formula, for example `~ mean(., na.rm = TRUE)`, which
#'    fcflow converts to a function.
#'
#' @section Fit Details:
#'
#' __Dates__
#'
#' Include a date or date-time column as a predictor, for example
#' `fit(y ~ date)`.
#'
#
#' __Panel data__
#'
#' Set `id` to the column that identifies each series, and include that column as
#' a predictor:
#'
#'  - `window_reg(id = "series_id")` names the column.
#'  - `fit(y ~ date + series_id)` supplies it.
#'
#' __Window size__
#'
#' Values for `window_size`:
#'
#' 1. `"all"` or `Inf`: The full data set. This is the default.
#' 2. A whole number, for example 12 for the last 12 observations.
#' 3. A time-based phrase, for example `"1 year"`, which gives 12 for monthly data.
#'    `"yearly"`, `"weekly"` and `"daily"` also work.
#'
#' In panel data, a phrase counts the dates of all series together, as series with
#' gaps complete each other. Monthly series are counted by month, also when some have the first
#' and others the last day. Series on different days, such as Mondays and Tuesdays, are counted
#' separately. One period applies to all series, so the model warns when these counts differ.
#'
#' __Regressors__
#'
#' These models are univariate. They ignore predictors other than the date and
#' `id` columns.
#'
#' @seealso [parsnip::fit.model_spec()], [parsnip::set_engine()]
#'
#' @examples
#' library(dplyr)
#' library(parsnip)
#' library(rsample)
#' library(timetk)
#'
#' # Data
#' m750 <- m4_monthly %>% filter(id == "M750")
#' m750
#'
#' # Split data 80/20
#' splits <- initial_time_split(m750, prop = 0.8)
#'
#' # Window function
#'
#' # Use a window function for:
#' # - mean and median forecasts
#' # - repeating forecasts
#'
#' # Median forecast
#'
#' # Model spec
#' model_spec <- window_reg(
#'         window_size     = 12
#'     ) %>%
#'     # median() receives na.rm
#'     set_engine(
#'         engine          = "window_function",
#'         window_function = median,
#'         na.rm           = TRUE
#'     )
#'
#' # Fit
#' model_fit <- model_spec %>%
#'     fit(log(value) ~ date, data = training(splits))
#' model_fit
#'
#' # Predict
#' # The 12-month median repeats
#' predict(model_fit, testing(splits))
#'
#' # Panel data, weighted average
#'
#' # Weighted average forecast
#' model_spec <- window_reg(
#'         # Column that identifies each series
#'         id          = "id",
#'         window_size = 12
#'     ) %>%
#'     set_engine(
#'         engine = "window_function",
#'         # Weighted average of the last three values
#'         window_function = ~ sum(tail(.x, 3) * c(0.1, 0.3, 0.6)),
#'     )
#'
#' # Fit
#' model_fit <- model_spec %>%
#'     fit(log(value) ~ date + id, data = training(splits))
#' model_fit
#'
#' # Predict: the weighted average repeats
#' predict(model_fit, testing(splits))
#'
#' # Panel data, repeating values
#'
#' # Repeat the last 12 observations into the future,
#' # as a seasonal naive forecast does
#' model_spec <- window_reg(
#'         id          = "id",
#'         window_size = Inf
#'     ) %>%
#'     set_engine(
#'         engine          = "window_function",
#'         window_function = ~ tail(.x, 12),
#'     )
#'
#' # Fit
#' model_fit <- model_spec %>%
#'     fit(log(value) ~ date + id, data = training(splits))
#' model_fit
#'
#' # Predict: the 12 values repeat
#' predict(model_fit, testing(splits))
#'
#' @export
window_reg <- function(mode = "regression",
                      id = NULL,
                      window_size = NULL
                      ) {

    args <- list(
        id               = rlang::enquo(id),
        window_size      = rlang::enquo(window_size)
    )

    parsnip::new_model_spec(
        "window_reg",
        args     = args,
        eng_args = NULL,
        mode     = mode,
        method   = NULL,
        engine   = "window_function"
    )

}

#' @export
print.window_reg <- function(x, ...) {
    cat("Window Forecast Model Specification (", x$mode, ")\n\n", sep = "")
    parsnip::model_printer(x, ...)

    if(!is.null(x$method$fit$args)) {
        cat("Model fit template:\n")
        print(parsnip::show_call(x))
    }

    invisible(x)
}

#' @export
#' @importFrom stats update
update.window_reg <- function(object, parameters = NULL,
                              id = NULL,
                              window_size = NULL,
                              fresh = FALSE, ...) {

    eng_args <- parsnip::update_engine_parameters(object$eng_args, fresh, ...)

    if (!is.null(parameters)) {
        parameters <- parsnip::check_final_param(parameters)
    }

    args <- list(
        id               = rlang::enquo(id),
        window_size      = rlang::enquo(window_size)
    )

    args <- parsnip::update_main_parameters(args, parameters)

    if (fresh) {
        object$args <- args
        object$eng_args <- eng_args
    } else {
        null_args <- purrr::map_lgl(args, parsnip::null_value)
        if (any(null_args))
            args <- args[!null_args]
        if (length(args) > 0)
            object$args[names(args)] <- args
        if (length(eng_args) > 0)
            object$eng_args[names(eng_args)] <- eng_args
    }

    parsnip::new_model_spec(
        "window_reg",
        args     = object$args,
        eng_args = object$eng_args,
        mode     = object$mode,
        method   = NULL,
        engine   = object$engine
    )
}


#' @export
#' @importFrom parsnip translate
translate.window_reg <- function(x, engine = x$engine, ...) {
    if (is.null(engine)) {
        message("Used `engine = 'window_function'` for translation.")
        engine <- "window_function"
    }
    x <- parsnip::translate.default(pin_spec_args(x), engine, ...)

    x
}




# WINDOW FUNCTION ----

#' Low-level window fit function
#'
#' @param x A data frame of predictors, including a date or date-time column.
#' @param y A numeric vector of values to fit.
#' @param id The name of the column that identifies each series, as a string, or `NULL`.
#' @param window_function A function or formula to apply to the window. The default is `mean()`.
#' @param window_size The number of observations in the window: a single whole number of
#'  at least 1, `Inf` or `"all"` (the full data set), or a time-based phrase such as
#'  `"12 months"`.
#' @param ... Additional arguments for `window_function`, for example `na.rm = TRUE`
#'  for `mean()`.
#'
#' @keywords internal
#' @export
window_function_fit_impl <- function(x, y, id = NULL,
                            window_size = "all",
                            window_function = NULL,
                            ...) {


    # X & Y
    # Expect outcomes  = vector
    # Expect predictor = data.frame
    outcome    <- y
    predictor  <- x

    # WINDOW FUNCTION
    if (is.null(window_function)) {
        message("window_reg: Using mean() forecast")
        window_function <- mean
    }

    # WINDOW SIZE
    # Check the value before it is compared with "all". NA, NULL or a vector
    # would otherwise fail inside if(), and 0 or a negative number would
    # silently select the wrong rows.
    valid_window_size <- length(window_size) == 1 && !is.na(window_size) && (
        is.character(window_size) ||
            (is.numeric(window_size) && window_size >= 1 &&
                 (is.infinite(window_size) || window_size == round(window_size)))
    )
    if (!valid_window_size) {
        window_size_text <- paste(deparse(window_size), collapse = " ")
        cli::cli_abort(c(
            "{.arg window_size} must be a single whole number of at least 1, {.val all} or a time-based phrase such as {.val 12 months}.",
            "x" = "Got {.code {window_size_text}}."
        ))
    }

    # INDEX & PERIOD
    # Determine Period, Index Col, and Index
    index_tbl <- parse_index_from_data(predictor)
    if (window_size == "all") {
        message("window_reg: Using window_size = Inf")
        period = Inf
    } else {
        # A phrase such as "12 months" can give a median like 10.5 rows
        period    <- round(parse_period(index_tbl, window_size, group = series_ids(predictor, id)))
    }
    idx_col   <- names(index_tbl)
    idx       <- timetk::tk_index(index_tbl)
    check_reserved_columns(c(id, idx_col), "value")


    # VALUE COLUMN
    value_tbl <- tibble::tibble(value = y)

    # PREPARE GROUPS
    is_grouped <- FALSE
    id_tbl     <- NULL
    if (!is.null(id)) {
        is_grouped <- TRUE
        id_tbl <- x %>% dplyr::select(dplyr::all_of(id))
    }

    constructed_tbl <- dplyr::bind_cols(id_tbl, index_tbl, value_tbl)

    if (is_grouped) {
        window_model <- constructed_tbl %>%
            dplyr::group_by(!!rlang::sym(id))
    } else {
        window_model <- constructed_tbl
    }

    window_model <- window_model %>%
        dplyr::arrange(dplyr::pick(dplyr::all_of(idx_col))) %>%
        dplyr::slice_tail(n = period)

    window_function <- rlang::as_function(window_function)


    window_model <-
        dplyr::reframe(
            window_model,
            dplyr::across(value, .fns = function(.x) .env$window_function(.x, ...)),
            )

    # Without a warning, the forecasts of these series would be NA unnoticed
    n_na <- sum(is.na(window_model$value))
    if (n_na > 0) {
        n_series <- if (is_grouped) length(unique(window_model[[id]][is.na(window_model$value)])) else 1
        rlang::warn(c(
            paste0("The window function returns NA for ", n_series, " series, so ", if (n_series == 1) "its" else "their", " forecasts are NA."),
            "i" = "The window has missing values, or too few rows for the function. With `mean()` and similar functions, set `na.rm = TRUE` in `set_engine()`."
        ), class = "fc_window_na")
    }

    # RETURN A NEW FCFLOW BRIDGE

    # Class - Add a class for the model
    class <- "window_function_fit_impl"

    # Models - Insert model_1 and model_2 into a list
    models <- list(
        model_1 = window_model
    )

    # Data - Start with index tbl and add .actual, .fitted, and .residuals columns
    # In-sample fitted value: the window function applied to the values before each row
    fitted_values <- baseline_window_fitted(
        y, idx, id = id_tbl[[id]], window = period, fun = window_function, fun_args = list(...)
    )

    data <- index_tbl %>%
        dplyr::mutate(
            .actual    =  .env$y,
            .fitted    =  .env$fitted_values,
            .residuals = .actual - .fitted
        )

    # Extras - Pass on transformation recipe
    extras <- list(
        id                = id,
        idx_column        = idx_col,
        value_column      = "value",
        id_values         = if (is_grouped) id_tbl[[id]] else NULL,  # matches stored rows to ids in calibration
        is_grouped        = is_grouped,
        period            = period
    )

    # Model Description - Gets printed to describe the high-level model structure
    desc <- glue::glue("WINDOW FUNC [{period}]")

    # Create new model
    fcflow::new_fc_bridge(
        class  = class,
        models = models,
        data   = data,
        extras = extras,
        desc   = desc
    )

}

#' Fit function of the window_function engine
#'
#' Calls [window_function_fit_impl()]. The arguments of `window_function` come
#' first, so that one named `w` or `i` does not match `window_size` or `id` by its
#' first letters. `parsnip` leaves out arguments that are `NULL`.
#'
#' @inheritParams window_function_fit_impl
#'
#' @keywords internal
#' @export
window_function_fit <- function(x, y, ..., id = NULL, window_size = "all", window_function = NULL) {
    window_function_fit_impl(
        x, y, id = id, window_size = window_size, window_function = window_function, ...
    )
}

#' @export
print.window_function_fit_impl <- function(x, ...) {
    cat(x$desc)
    cat("\n")
    cat("--------")
    cat("\nModel: \n")
    print(x$models$model_1)
    invisible(x)
}

#' Bridge prediction function for window models
#'
#' @inheritParams parsnip::predict.model_fit
#'
#' @keywords internal
#' @export
window_function_predict_impl <- function(object, new_data) {

    # PREPARE INPUTS
    model           <- object$models$model_1
    id              <- object$extras$id
    idx_col         <- object$extras$idx_column
    is_grouped      <- object$extras$is_grouped

    # Window values are assigned in date order within each id, so the
    # forecast does not depend on the row order of new_data
    if (!is_grouped) {
        preds <- recycle_in_date_order(model$value, new_data, idx_col)
    } else {
        preds <- make_grouped_predictions(
            model    = model,
            new_data = new_data,
            id_col   = id,
            idx_col  = idx_col
        )
    }

    return(preds)

}

#' @export
predict.window_function_fit_impl <- function(object, new_data, ...) {
    window_function_predict_impl(object, new_data, ...)
}


# # WINDOW LM FUNCTION ----
#
# #' Low-Level Window Linear Regression Function
# #'
# #' @param x A dataframe of xreg (exogenous regressors)
# #' @param y A numeric vector of values to fit
# #' @param id An optional ID feature to identify different time series. Should be a quoted name.
# #' @param window_size The period to apply the window function to
# #' @param ... Additional arguments for the `stats::lm()` function.
# #'
# #' @export
# window_lm_fit_impl <- function(x, y, id = NULL,
#                                window_size = "all",
#                                ...) {
#
#
#     # X & Y
#     # Expect outcomes  = vector
#     # Expect predictor = data.frame
#     outcome    <- y
#     predictor  <- x
#
#
#     # INDEX & PERIOD
#     # Determine Period, Index Col, and Index
#     index_tbl <- parse_index_from_data(predictor)
#     if (window_size == "all") {
#         message("window_reg: Using window_size = Inf")
#         period = Inf
#     } else {
#         period    <- parse_period_from_index(index_tbl, window_size)
#     }
#     idx_col   <- names(index_tbl)
#     idx       <- timetk::tk_index(index_tbl)
#
#
#     # VALUE COLUMN
#     value_tbl <- tibble::tibble(value = y)
#
#     # GROUPS
#     is_grouped <- FALSE
#     if (!is.null(id)) {
#         is_grouped <- TRUE
#     }
#
#
#     # CONSTRUCTED TBL
#     constructed_tbl <- dplyr::bind_cols(value_tbl, x)
#
#     if (is_grouped) {
#         window_df <- constructed_tbl %>%
#             dplyr::group_by(!! rlang::sym(id))
#     } else {
#         window_df <- constructed_tbl
#     }
#
#     # APPLY WINDOW
#     window_df <- window_df %>%
#         dplyr::arrange(dplyr::pick(dplyr::all_of(idx_col))) %>%
#         dplyr::slice_tail(n = period) %>%
#         dplyr::ungroup()
#
#     # XREGS
#     # Clean names, get xreg recipe, process predictors
#     value_window_tbl  <- window_df %>% dplyr::select(value)
#     index_window_tbl  <- window_df %>% dplyr::select(dplyr::all_of(idx_col))
#     predictors_window <- window_df %>% dplyr::select(-value, -dplyr::all_of(idx_col))
#
#     if (ncol(predictors_window) > 0) {
#         xreg_recipe       <- create_xreg_recipe(predictors_window, prepare = TRUE)
#     } else {
#         xreg_recipe <- NULL
#     }
#     xreg_tbl   <- juice_xreg_recipe(xreg_recipe, format = "tbl")
#
#     # CONSTRUCT WINDOW TIBBLE
#     constructed_window_tbl <- dplyr::bind_cols(value_window_tbl, index_window_tbl, xreg_tbl)
#
#     # FIT
#     fit_lm <- stats::lm(value ~ ., data = constructed_window_tbl, ...)
#
#     # RETURN A NEW FCFLOW BRIDGE
#
#     # Class - Add a class for the model
#     class <- "window_lm_fit_impl"
#
#     # Models - Insert model_1 and model_2 into a list
#     models <- list(
#         model_1 = fit_lm
#     )
#
#     # Data - Start with index tbl and add .actual, .fitted, and .residuals columns
#     data <- index_tbl %>%
#         dplyr::mutate(
#             .actual    =  y,
#             .fitted    =  NA,
#             .residuals = .actual - .fitted
#         )
#
#     # Extras - Pass on transformation recipe
#     extras <- list(
#         id                = id,
#         idx_column        = idx_col,
#         value_column      = "value",
#         xreg_recipe       = xreg_recipe,
#         is_grouped        = is_grouped,
#         period            = period
#     )
#
#     # Model Description - Gets printed to describe the high-level model structure
#     desc <- glue::glue("WINDOW LM [{period}]")
#
#     # Create new model
#     fcflow::new_fc_bridge(
#         class  = class,
#         models = models,
#         data   = data,
#         extras = extras,
#         desc   = desc
#     )
#
# }
#
# #' @export
# print.window_lm_fit_impl <- function(x, ...) {
#     cat(x$desc)
#     cat("\n")
#     cat("--------")
#     cat("\nModel: \n")
#     print(x$models$model_1)
#     invisible(x)
# }
#
# #' Bridge prediction function for window Models
# #'
# #' @inheritParams parsnip::predict.model_fit
# #'
# #' @export
# window_lm_predict_impl <- function(object, new_data) {
#
#     # PREPARE INPUTS
#     model           <- object$models$model_1
#     id              <- object$extras$id
#     idx_col         <- object$extras$idx_col
#     is_grouped      <- object$extras$is_grouped
#     xreg_recipe     <- object$extras$xreg_recipe
#
#     # INDEX
#     index_tbl <- new_data %>% dplyr::select(dplyr::all_of(idx_col))
#
#     # XREG
#     xreg_tbl <- bake_xreg_recipe(xreg_recipe, new_data, format = "tbl")
#
#     predictor_tbl <- dplyr::bind_cols(index_tbl, xreg_tbl)
#
#     preds <- stats::predict(model, predictor_tbl) %>% as.numeric()
#
#     return(preds)
#
# }
#
# #' @export
# predict.window_lm_fit_impl <- function(object, new_data, ...) {
#     window_lm_predict_impl(object, new_data, ...)
# }
