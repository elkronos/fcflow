#' Multiple seasonality regression models (TBATS, STLM)
#'
#' `seasonal_reg()` specifies a model for a series with up to three seasonal
#' periods: TBATS, or a seasonal decomposition (STL) with an ETS or ARIMA model of
#' the seasonally adjusted series. The engines come from the `forecast` package.
#'
#' @param mode The model mode. The only value is "regression".
#' @param seasonal_period_1 (required) The seasonal period: `"auto"` (the default), a number of
#'  rows such as `12`, or a time-based phrase such as `"1 year"`.
#'  See Fit Details below.
#'  It must resolve to a period greater than 1.
#' @param seasonal_period_2 (optional) A second seasonal period, in the same forms.
#'  `NULL` (the default) leaves it out, and so does a period that resolves to 1.
#' @param seasonal_period_3 (optional) A third seasonal period, in the same forms.
#'  `NULL` (the default) leaves it out, and so does a period that resolves to 1.
#'
#' @details
#' Choose an engine with `set_engine()`. Without it, the engine is "tbats":
#'
#' - "tbats": [forecast::tbats()]
#' - "stlm_ets": [forecast::stlm()] with `method = "ets"`
#' - "stlm_arima": [forecast::stlm()] with `method = "arima"`
#'
#' To change the arguments of an existing specification, use `update()`.
#'
#' @return A parsnip model specification of class `seasonal_reg`.
#'
#' @section Engine Details:
#'
#' The arguments of `seasonal_reg()` map to these engine arguments:
#'
#' ```{r echo = FALSE}
#' # parsnip::convert_args("seasonal_reg")
#' tibble::tribble(
#'     ~ "fcflow", ~ "forecast::stlm", ~ "forecast::tbats",
#'     "seasonal_period_1, seasonal_period_2, seasonal_period_3", "msts(seasonal.periods)", "msts(seasonal.periods)"
#' ) %>% knitr::kable()
#' ```
#'
#' Set other engine arguments in `set_engine()`.
#'
#' __tbats__
#'
#' `forecast::tbats()` selects the model. The engine sets `use.parallel = FALSE`,
#' which you can change in `set_engine()`. TBATS fits the longest stretch without
#' missing outcomes, so the fit stops unless that stretch ends at the last
#' training row. Impute the outcome first, for example with
#' [timetk::ts_impute_vec()].
#'
#' ```{r echo = FALSE}
#' str(forecast::tbats)
#' ```
#'
#' __stlm_ets and stlm_arima__
#'
#' By default, `forecast::stlm()` selects the ETS or ARIMA model.
#'
#' ```{r echo = FALSE}
#' str(forecast::stlm)
#' ```
#'
#' @section Fit Details:
#'
#' __Dates__
#'
#' Include a date or date-time column as a predictor, for example
#' `fit(y ~ date)`. The engine sorts the rows by date and takes them as
#' consecutive periods of one series. It warns when dates repeat or when the
#' series skips periods.
#' `fit()` with a formula drops the rows with a missing outcome.
#'
#' __Seasonal periods__
#'
#' Set each period to one of:
#'
#' - `"auto"`: the usual season of the time scale, such as 12 for monthly
#'    and 7 for daily data. A series with fewer than three such cycles gets the
#'    next shorter period (3 for monthly data), or 1 when that is too long as well.
#'    Yearly data gets 1, and half-yearly data 2.
#' - A number of rows, such as `12` for a yearly season in monthly data.
#' - A time-based phrase, such as `"1 year"` or `"12 months"`, which gives 12 for
#'    monthly data. `"daily"`, `"weekly"` and `"yearly"` also work.
#'
#' The fit stops when `seasonal_period_1` is `1` or `"none"`, or when `"auto"` or
#' a time-based phrase resolves to 1.
#'
#' __Regressors (xregs)__
#'
#' The `stlm_arima` engine accepts regressors. Add them as predictors next to the
#' date. The `tbats` and `stlm_ets` engines ignore them with a message.
#'
#' - Numeric and logical columns enter as they are. The engine converts
#'    factors, ordered factors and character columns to dummy variables.
#' - It leaves out date and date-time columns, and columns that are constant
#'    in the training data.
#' - The data you predict on must have the same regressor columns.
#'
#' For example, both of these calls use `month.lbl` as a regressor:
#'
#' - `fit(y ~ date + month.lbl, data = data)`
#' - `fit_xy(data[, c("date", "month.lbl")], y = data$y)`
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
#' taylor_30_min
#'
#' # Split the data 80/20
#' splits <- initial_time_split(taylor_30_min, prop = 0.8)
#'
#' # Seasonal decomposition and ETS
#'
#' # Model specification
#' model_spec <- seasonal_reg() %>%
#'     set_engine("stlm_ets")
#'
#' # Fit
#' model_fit <- model_spec %>%
#'     fit(log(value) ~ date, data = training(splits))
#' model_fit
#'
#' # Seasonal decomposition and ARIMA
#'
#' # Model specification
#' model_spec <- seasonal_reg() %>%
#'     set_engine("stlm_arima")
#'
#' # Fit
#' model_fit <- model_spec %>%
#'     fit(log(value) ~ date, data = training(splits))
#' model_fit
#'
#' @export
seasonal_reg <- function(mode = "regression",
                            seasonal_period_1 = NULL, seasonal_period_2 = NULL, seasonal_period_3 = NULL) {

    args <- list(
        seasonal_period_1           = rlang::enquo(seasonal_period_1),
        seasonal_period_2           = rlang::enquo(seasonal_period_2),
        seasonal_period_3           = rlang::enquo(seasonal_period_3)
    )

    parsnip::new_model_spec(
        "seasonal_reg",
        args     = args,
        eng_args = NULL,
        mode     = mode,
        method   = NULL,
        engine   = "tbats"
    )

}

#' @export
print.seasonal_reg <- function(x, ...) {
    cat("Seasonal Regression Model Specification (", x$mode, ")\n\n", sep = "")
    parsnip::model_printer(x, ...)

    if(!is.null(x$method$fit$args)) {
        cat("Model fit template:\n")
        print(parsnip::show_call(x))
    }

    invisible(x)
}

#' @export
#' @importFrom stats update
update.seasonal_reg <- function(object, parameters = NULL,
                                seasonal_period_1 = NULL, seasonal_period_2 = NULL, seasonal_period_3 = NULL,
                                fresh = FALSE, ...) {

    eng_args <- parsnip::update_engine_parameters(object$eng_args, fresh, ...)

    if (!is.null(parameters)) {
        parameters <- parsnip::check_final_param(parameters)
    }

    args <- list(
        seasonal_period_1           = rlang::enquo(seasonal_period_1),
        seasonal_period_2           = rlang::enquo(seasonal_period_2),
        seasonal_period_3           = rlang::enquo(seasonal_period_3)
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
        "seasonal_reg",
        args     = object$args,
        eng_args = object$eng_args,
        mode     = object$mode,
        method   = NULL,
        engine   = object$engine
    )
}


#' @export
#' @importFrom parsnip translate
translate.seasonal_reg <- function(x, engine = x$engine, ...) {
    if (is.null(engine)) {
        message("Used `engine = 'tbats'` for translation.")
        engine <- "tbats"
    }
    x <- parsnip::translate.default(pin_spec_args(x), engine, ...)

    x
}

# FIT - PERIOD CHECK -----

# Parses the required first seasonal period, then checks that it is greater
# than 1. The check runs on the parsed value, so "auto" or a time-based phrase
# that resolves to 1 stops the fit instead of fitting a non-seasonal model.
parse_seasonal_period_1 <- function(index_tbl, period_1) {

    if (is.null(period_1) || length(period_1) != 1 || is.na(period_1)) {
        cli::cli_abort(
            "The 'seasonal_period_1' must be a single number greater than 1, \"auto\" or a time-based phrase such as \"1 year\"."
        )
    }

    period <- parse_period_from_index(index_tbl, period_1)

    if (!is.numeric(period) || length(period) != 1 || is.na(period) || period <= 1) {
        msg <- c(
            "The 'seasonal_period_1' must be greater than 1 (i.e. have seasonality). Try increasing the seasonality.",
            "x" = "seasonal_period_1 = {.val {period_1}} resolves to a period of {period}."
        )
        if (identical(tolower(as.character(period_1)), "auto")) {
            msg <- c(
                msg,
                "i" = "\"auto\" resolves to 1 when the series is too short for three cycles of any usual period. Set the period with a number or a time-based phrase."
            )
        }
        cli::cli_abort(msg)
    }

    period
}

# A second or third period that resolves to 1 ("none", or "weekly" for monthly
# data) is no season. forecast::stlm() fails on it, so it is left out.
parse_optional_period <- function(index_tbl, period) {
    if (is.null(period)) return(NULL)
    period <- parse_period_from_index(index_tbl, period)
    if (is.numeric(period) && length(period) == 1 && isTRUE(period <= 1)) return(NULL)
    period
}

# Two periods can give the same number, such as "auto" and "weekly" for daily
# data. forecast.stlm() then adds the season twice.
# stlm() needs whole numbers: with a period such as 52.18, forecast.stlm()
# repeats the season too few times and the last forecasts are NA.
distinct_periods <- function(..., whole = FALSE) {
    periods <- c(...)
    if (whole) periods <- pmax(round(periods), 1)
    # A second period that rounds to 1 has no season
    if (any(periods > 1)) periods <- periods[periods > 1]
    unique(periods)
}

# forecast::tbats() and stlm(method = "arima") fit only the longest stretch
# without missing values, and forecast from its end. That end must be the last
# training row. Shorter fitted values are filled with NA for the first rows.
check_missing_stretch <- function(y, model) {
    if (!anyNA(y)) return(invisible(NULL))
    runs    <- rle(!is.na(y))
    longest <- which.max(ifelse(runs$values, runs$lengths, 0L))
    if (!runs$values[longest] || longest != length(runs$lengths)) {
        cli::cli_abort(c(
            "{model} cannot use an outcome with missing values inside the series.",
            x = "It fits only the longest stretch without missing values, so its forecasts would start at the wrong date.",
            i = "Impute the outcome first, for example with {.fn timetk::ts_impute_vec}."
        ))
    }
    invisible(NULL)
}

pad_front <- function(x, n) {
    x <- as.numeric(x)
    c(rep(NA_real_, max(n - length(x), 0)), x)
}

# FIT - TBATS -----

#' Fit a TBATS model with forecast::tbats()
#'
#' @param x A data frame of predictors: a date or date-time column. The model ignores other columns.
#' @param y A numeric vector of values to fit
#' @param period_1 (required) The first seasonal period: `"auto"`, a number of rows, or a
#'  time-based phrase such as `"2 weeks"`. It must
#'  resolve to a period greater than 1.
#' @param period_2 (optional) The second seasonal period: `"auto"`, a number of rows, or a
#'  time-based phrase such as `"2 weeks"`.
#'  `NULL` (the default) leaves it out.
#' @param period_3 (optional) The third seasonal period: `"auto"`, a number of rows, or a
#'  time-based phrase such as `"2 weeks"`.
#'  `NULL` (the default) leaves it out.
#' @param use.parallel Whether to use parallel processing.
#' @param ... Additional arguments passed to `forecast::tbats()`
#'
#' @return An object of class `tbats_fit_impl`, made with [new_fc_bridge()].
#'
#' @keywords internal
#' @export
tbats_fit_impl <- function(x, y, period_1 = "auto", period_2 = NULL, period_3 = NULL, use.parallel = length(y) > 1000, ...) {

    # The engine takes the rows as consecutive periods
    row_order <- training_date_order(x)
    if (!is.null(row_order)) {
        x <- x[row_order, , drop = FALSE]
        y <- y[row_order]
    }

    # X & Y
    # Expect outcomes  = vector
    # Expect predictor = data.frame
    outcome    <- y
    predictor  <- x

    # INDEX & PERIOD
    # Determine Period, Index Col, and Index
    index_tbl <- parse_index_from_data(predictor)

    period_1  <- parse_seasonal_period_1(index_tbl, period_1)
    period_2  <- parse_optional_period(index_tbl, period_2)
    period_3  <- parse_optional_period(index_tbl, period_3)

    idx_col   <- names(index_tbl)
    idx       <- timetk::tk_index(index_tbl)
    warn_skipped_periods(idx, period_1)

    # XREGS - NOT USED FOR TBATS METHOD
    # Clean names, get xreg recipe, process predictors
    # xreg_recipe <- create_xreg_recipe(predictor, prepare = TRUE)
    # xreg_matrix <- juice_xreg_recipe(xreg_recipe, format = "matrix")
    if (ncol(predictor) > 1) {
        message("External regressors (xregs) detected. TBATS is a univariate method. Ignoring xregs.")
    }

    # FIT
    check_missing_stretch(y, "TBATS")
    outcome   <- forecast::msts(outcome,
                                seasonal.periods = distinct_periods(period_1, period_2, period_3))
    fit_tbats <- forecast::tbats(y = outcome, use.parallel = use.parallel, ...)

    # RETURN
    new_fc_bridge(
        class = "tbats_fit_impl",

        # Models
        models = list(
            model_1 = fit_tbats
        ),

        # Data - Date column (matches original), .actual, .fitted, and .residuals columns
        data = restore_row_order(tibble::tibble(
            !! idx_col  := idx,
            .actual      =  as.numeric(y),
            .fitted      =  pad_front(fit_tbats$fitted.values, length(y)),
            .residuals   =  .actual - .fitted
        ), row_order),

        # Preprocessing Recipe (prepped) - Used in predict method
        extras = list(),

        # Description - Convert tbats model parameters to short description
        desc = get_tbats_description(fit_tbats)
    )

}

#' @export
print.tbats_fit_impl <- function(x, ...) {
    model <- x$models$model_1
    print(model)
    invisible(x)
}




# PREDICT - TBATS ----
# - auto.arima produces an Arima model

#' @export
predict.tbats_fit_impl <- function(object, new_data, ...) {
    tbats_predict_impl(object, new_data, ...)
}

#' Predict from a TBATS model
#'
#' @inheritParams parsnip::predict.model_fit
#' @param ... Additional arguments passed to `forecast::forecast()`
#'
#' @return A numeric vector with one prediction per row of `new_data`.
#'
#' @keywords internal
#' @export
tbats_predict_impl <- function(object, new_data, ...) {

    if (nrow(new_data) == 0) return(numeric())

    # PREPARE INPUTS
    model       <- object$models$model_1
    h_horizon   <- nrow(new_data)

    # XREG
    # NOT REQUIRED FOR ETS.
    # xreg_recipe <- object$extras$xreg_recipe
    # xreg_matrix <- bake_xreg_recipe(xreg_recipe, new_data, format = "matrix")

    # PREDICTIONS
    preds_forecast <- forecast::forecast(model, h = h_horizon, ...)

    # Return predictions as numeric vector
    preds <- as.numeric(preds_forecast$mean)

    return(preds)

}


# FIT - STLM ETS -----

#' Fit an STL decomposition with an ETS model
#'
#' @param x A data frame of predictors: a date or date-time column. The model ignores other columns.
#' @param y A numeric vector of values to fit
#' @param period_1 (required) The first seasonal period: `"auto"`, a number of rows, or a
#'  time-based phrase such as `"2 weeks"`. It must
#'  resolve to a period greater than 1.
#' @param period_2 (optional) The second seasonal period: `"auto"`, a number of rows, or a
#'  time-based phrase such as `"2 weeks"`.
#'  `NULL` (the default) leaves it out.
#' @param period_3 (optional) The third seasonal period: `"auto"`, a number of rows, or a
#'  time-based phrase such as `"2 weeks"`.
#'  `NULL` (the default) leaves it out.
#' @param ... Additional arguments passed to `forecast::stlm()`
#'
#' @return An object of class `stlm_ets_fit_impl`, made with [new_fc_bridge()].
#'
#' @keywords internal
#' @export
stlm_ets_fit_impl <- function(x, y, period_1 = "auto", period_2 = NULL, period_3 = NULL, ...) {

    # The engine takes the rows as consecutive periods
    row_order <- training_date_order(x)
    if (!is.null(row_order)) {
        x <- x[row_order, , drop = FALSE]
        y <- y[row_order]
    }

    # X & Y
    # Expect outcomes  = vector
    # Expect predictor = data.frame
    outcome    <- y
    predictor  <- x

    # INDEX & PERIOD
    # Determine Period, Index Col, and Index
    index_tbl <- parse_index_from_data(predictor)

    period_1  <- parse_seasonal_period_1(index_tbl, period_1)
    period_2  <- parse_optional_period(index_tbl, period_2)
    period_3  <- parse_optional_period(index_tbl, period_3)

    idx_col   <- names(index_tbl)
    idx       <- timetk::tk_index(index_tbl)
    warn_skipped_periods(idx, period_1)

    # XREGS - NOT USED FOR ETS METHOD
    # Clean names, get xreg recipe, process predictors
    # xreg_recipe <- create_xreg_recipe(predictor, prepare = TRUE)
    # xreg_matrix <- juice_xreg_recipe(xreg_recipe, format = "matrix")
    if (ncol(predictor) > 1) {
        message("External regressors (xregs) detected. STLM + ETS is a univariate method. Ignoring xregs.")
    }

    # FIT
    outcome  <- forecast::msts(outcome, seasonal.periods = distinct_periods(period_1, period_2, period_3, whole = TRUE))
    fit_stlm <- forecast::stlm(y = outcome, method = "ets", ...)

    # RETURN
    new_fc_bridge(
        class = "stlm_ets_fit_impl",

        # Models
        models = list(
            model_1 = fit_stlm
        ),

        # Data - Date column (matches original), .actual, .fitted, and .residuals columns
        data = restore_row_order(tibble::tibble(
            !! idx_col  := idx,
            .actual      =  as.numeric(fit_stlm$x),
            .fitted      =  as.numeric(fit_stlm$fitted),
            .residuals   =  as.numeric(fit_stlm$residuals)
        ), row_order),

        # Preprocessing Recipe (prepped) - Used in predict method
        extras = list(),

        # Description - Convert arima model parameters to short description
        desc = stringr::str_c("SEASONAL DECOMP: ", fit_stlm$model$method)
    )

}

#' @export
print.stlm_ets_fit_impl <- function(x, ...) {
    model <- x$models$model_1$model

    cat(x$desc)
    # cat("\n")
    # print(model$call)
    cat("\n\n")
    print(
        tibble::tibble(
            aic    = model$aic,
            bic    = model$bic,
            aicc   = model$aicc,
            loglik = model$loglik,
            mse    = model$mse
        )
    )
    invisible(x)
}




# PREDICT - STLM ETS ----
# - auto.arima produces an Arima model

#' @export
predict.stlm_ets_fit_impl <- function(object, new_data, ...) {
    stlm_ets_predict_impl(object, new_data, ...)
}

#' Predict from an STL decomposition with an ETS model
#'
#' @inheritParams parsnip::predict.model_fit
#' @param ... Additional arguments passed to `forecast::forecast()`
#'
#' @return A numeric vector with one prediction per row of `new_data`.
#'
#' @keywords internal
#' @export
stlm_ets_predict_impl <- function(object, new_data, ...) {

    if (nrow(new_data) == 0) return(numeric())

    # PREPARE INPUTS
    model       <- object$models$model_1
    h_horizon   <- nrow(new_data)

    # XREG
    # NOT REQUIRED FOR ETS.
    # xreg_recipe <- object$extras$xreg_recipe
    # xreg_matrix <- bake_xreg_recipe(xreg_recipe, new_data, format = "matrix")

    # PREDICTIONS
    preds_forecast <- forecast::forecast(model, h = h_horizon, ...)

    # Return predictions as numeric vector
    preds <- as.numeric(preds_forecast$mean)

    return(preds)

}


# FIT - STLM ARIMA -----

#' Fit an STL decomposition with an ARIMA model
#'
#' @param x A data frame of predictors: a date or date-time column and any regressors
#' @param y A numeric vector of values to fit
#' @param period_1 (required) The first seasonal period: `"auto"`, a number of rows, or a
#'  time-based phrase such as `"2 weeks"`. It must
#'  resolve to a period greater than 1.
#' @param period_2 (optional) The second seasonal period: `"auto"`, a number of rows, or a
#'  time-based phrase such as `"2 weeks"`.
#'  `NULL` (the default) leaves it out.
#' @param period_3 (optional) The third seasonal period: `"auto"`, a number of rows, or a
#'  time-based phrase such as `"2 weeks"`.
#'  `NULL` (the default) leaves it out.
#' @param ... Additional arguments passed to `forecast::stlm()`
#'
#' @return An object of class `stlm_arima_fit_impl`, made with [new_fc_bridge()].
#'
#' @keywords internal
#' @export
stlm_arima_fit_impl <- function(x, y, period_1 = "auto", period_2 = NULL, period_3 = NULL, ...) {

    # The engine takes the rows as consecutive periods
    row_order <- training_date_order(x)
    if (!is.null(row_order)) {
        x <- x[row_order, , drop = FALSE]
        y <- y[row_order]
    }

    # X & Y
    # Expect outcomes  = vector
    # Expect predictor = data.frame
    outcome    <- y
    predictor  <- x

    # INDEX & PERIOD
    # Determine Period, Index Col, and Index
    index_tbl <- parse_index_from_data(predictor)

    period_1  <- parse_seasonal_period_1(index_tbl, period_1)
    period_2  <- parse_optional_period(index_tbl, period_2)
    period_3  <- parse_optional_period(index_tbl, period_3)

    idx_col   <- names(index_tbl)
    idx       <- timetk::tk_index(index_tbl)
    warn_skipped_periods(idx, period_1)

    # XREGS - NOT USED FOR ETS METHOD
    # Clean names, get xreg recipe, process predictors
    xreg_recipe <- create_xreg_recipe(predictor, prepare = TRUE, one_hot = FALSE)
    xreg_matrix <- juice_xreg_recipe(xreg_recipe, format = "matrix")
    xreg_recipe <- drop_recipe_training_data(xreg_recipe)

    # FIT
    outcome  <- forecast::msts(outcome, seasonal.periods = distinct_periods(period_1, period_2, period_3, whole = TRUE))

    if (!is.null(xreg_matrix)) {
        fit_stlm   <- forecast::stlm(outcome, method = "arima", xreg = xreg_matrix, ...)
    } else {
        fit_stlm   <- forecast::stlm(outcome, method = "arima", ...)
    }

    # RETURN
    new_fc_bridge(
        class = "stlm_arima_fit_impl",

        # Models
        models = list(
            model_1 = fit_stlm
        ),

        # Data - Date column (matches original), .actual, .fitted, and .residuals columns
        data = restore_row_order(tibble::tibble(
            !! idx_col  := idx,
            .actual      =  pad_front(fit_stlm$x, length(y)),
            .fitted      =  pad_front(fit_stlm$fitted, length(y)),
            .residuals   =  pad_front(fit_stlm$residuals, length(y))
        ), row_order),

        # Preprocessing Recipe (prepped) - Used in predict method
        extras = list(
            xreg_recipe = xreg_recipe
        ),

        # Description - Convert arima model parameters to short description
        desc = stringr::str_c("SEASONAL DECOMP: ", get_arima_description(fit_stlm$model))
    )

}

#' @export
print.stlm_arima_fit_impl <- function(x, ...) {
    model <- x$models$model_1$model

    cat(x$desc)
    # cat("\n")
    # print(model$call)
    cat("\n\n")
    print(model)
    # print(
    #     tibble::tibble(
    #         aic    = model$aic,
    #         bic    = model$bic,
    #         aicc   = model$aicc,
    #         loglik = model$loglik,
    #         mse    = model$mse
    #     )
    # )
    invisible(x)
}




# PREDICT - STLM ARIMA ----
# - auto.arima produces an Arima model

#' @export
predict.stlm_arima_fit_impl <- function(object, new_data, ...) {
    stlm_arima_predict_impl(object, new_data, ...)
}

#' Predict from an STL decomposition with an ARIMA model
#'
#' @inheritParams parsnip::predict.model_fit
#' @param ... Additional arguments passed to `forecast::forecast()`
#'
#' @return A numeric vector with one prediction per row of `new_data`.
#'
#' @keywords internal
#' @export
stlm_arima_predict_impl <- function(object, new_data, ...) {

    if (nrow(new_data) == 0) return(numeric())

    # PREPARE INPUTS
    model       <- object$models$model_1
    h_horizon   <- nrow(new_data)

    # XREG
    # NOT REQUIRED FOR ETS.
    xreg_recipe <- object$extras$xreg_recipe
    xreg_matrix <- bake_xreg_recipe(xreg_recipe, new_data, format = "matrix")

    # PREDICTIONS
    # forecast.stlm() takes future regressors as `newxreg`
    if (!is.null(xreg_matrix)) {
        preds_forecast <- forecast::forecast(model, h = h_horizon, newxreg = xreg_matrix, ...)
    } else {
        preds_forecast <- forecast::forecast(model, h = h_horizon, ...)
    }

    # Return predictions as numeric vector
    preds <- as.numeric(preds_forecast$mean)

    return(preds)

}







