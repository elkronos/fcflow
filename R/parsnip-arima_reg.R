#' ARIMA regression models
#'
#' `arima_reg()` specifies an ARIMA model, with automatic or fixed orders. The
#' engines come from the `forecast` package.
#'
#' @param mode The model mode. The only value is "regression".
#' @param seasonal_period The seasonal period: `"auto"` (the default), a number of
#'  rows such as `12`, or a time-based phrase such as `"1 year"`.
#'  See Fit Details below.
#' @param non_seasonal_ar The order of the non-seasonal auto-regressive (AR) terms ("p").
#' @param non_seasonal_differences The order of non-seasonal differencing ("d").
#' @param non_seasonal_ma The order of the non-seasonal moving average (MA) terms ("q").
#' @param seasonal_ar The order of the seasonal auto-regressive (SAR) terms ("P").
#' @param seasonal_differences The order of seasonal differencing ("D").
#' @param seasonal_ma The order of the seasonal moving average (SMA) terms ("Q").
#'
#' @details
#' Choose an engine with `set_engine()`. Without it, the engine is "auto_arima":
#'
#' - "auto_arima": [forecast::auto.arima()] selects the orders
#' - "arima": [forecast::Arima()] fits the orders you give
#'
#' To change the arguments of an existing specification, use `update()`.
#'
#' @return A parsnip model specification of class `arima_reg`.
#'
#' @section Engine Details:
#'
#' The arguments of `arima_reg()` map to these engine arguments
#' (engine defaults in parentheses):
#'
#' ```{r echo = FALSE}
#' # parsnip::convert_args("arima_reg")
#' tibble::tribble(
#'     ~ "fcflow", ~ "forecast::auto.arima", ~ "forecast::Arima",
#'     "seasonal_period", "ts(frequency)", "ts(frequency)",
#'     "non_seasonal_ar, non_seasonal_differences, non_seasonal_ma", "max.p(5), max.d(2), max.q(5)", "order = c(p(0), d(0), q(0))",
#'     "seasonal_ar, seasonal_differences, seasonal_ma", "max.P(2), max.D(1), max.Q(2)", "seasonal = c(P(0), D(0), Q(0))"
#' ) %>% knitr::kable()
#' ```
#'
#' Set other engine arguments in `set_engine()`. Pass regressors as predictors in `fit()`. Do not set `xreg` in `set_engine()`:
#' the forecast would
#' fail.
#'
#' __auto_arima__
#'
#' The orders you set are upper limits. `auto.arima()` selects the orders of the
#' model within them.
#'
#' ```{r echo = FALSE}
#' str(forecast::auto.arima)
#' ```
#'
#' __arima__
#'
#' This engine sets `method = "ML"` (maximum likelihood), where
#' `forecast::Arima()` itself defaults to `"CSS-ML"`. `"ML"` is slower and more
#' robust. With
#' `set_engine("arima", method = "CSS-ML")`, the fit takes its starting values
#' from the conditional sum of squares.
#'
#' ```{r echo = FALSE}
#' str(forecast::Arima)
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
#' __Seasonal period__
#'
#' Set `seasonal_period` to one of:
#'
#' - `"auto"`: the usual season of the time scale, such as 12 for monthly
#'    and 7 for daily data. A series with fewer than three such cycles gets the
#'    next shorter period (3 for monthly data), or 1 when that is too long as well.
#'    Yearly data gets 1, and half-yearly data 2.
#' - A number of rows, such as `12` for a yearly season in monthly data.
#' - A time-based phrase, such as `"1 year"` or `"12 months"`, which gives 12 for
#'    monthly data. `"daily"`, `"weekly"` and `"yearly"` also work.
#' - `1` or `"none"`: no seasonality.
#'
#' __Regressors (xregs)__
#'
#' Both engines accept regressors. Add them as predictors next to the date.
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
#' m750 <- m4_monthly %>% filter(id == "M750")
#' m750
#'
#' # Split the data 80/20
#' splits <- initial_time_split(m750, prop = 0.8)
#'
#' # Automatic ARIMA
#'
#' # Model specification
#' model_spec <- arima_reg() %>%
#'     set_engine("auto_arima")
#'
#' # Fit
#' model_fit <- model_spec %>%
#'     fit(log(value) ~ date, data = training(splits))
#' model_fit
#'
#' # ARIMA with fixed orders
#'
#' # Model specification
#' model_spec <- arima_reg(
#'         seasonal_period          = 12,
#'         non_seasonal_ar          = 3,
#'         non_seasonal_differences = 1,
#'         non_seasonal_ma          = 3,
#'         seasonal_ar              = 1,
#'         seasonal_differences     = 0,
#'         seasonal_ma              = 1
#'     ) %>%
#'     set_engine("arima")
#'
#' # Fit
#' model_fit <- model_spec %>%
#'     fit(log(value) ~ date, data = training(splits))
#' model_fit
#'
#' @export
arima_reg <- function(mode = "regression", seasonal_period = NULL,
                      non_seasonal_ar = NULL, non_seasonal_differences = NULL, non_seasonal_ma = NULL,
                      seasonal_ar = NULL, seasonal_differences = NULL, seasonal_ma = NULL) {

    args <- list(
        seasonal_period           = rlang::enquo(seasonal_period),
        non_seasonal_ar           = rlang::enquo(non_seasonal_ar),
        non_seasonal_differences  = rlang::enquo(non_seasonal_differences),
        non_seasonal_ma           = rlang::enquo(non_seasonal_ma),
        seasonal_ar               = rlang::enquo(seasonal_ar),
        seasonal_differences      = rlang::enquo(seasonal_differences),
        seasonal_ma               = rlang::enquo(seasonal_ma)
    )

    parsnip::new_model_spec(
        "arima_reg",
        args     = args,
        eng_args = NULL,
        mode     = mode,
        method   = NULL,
        engine   = "auto_arima"
    )

}

#' @export
print.arima_reg <- function(x, ...) {
    cat("ARIMA Regression Model Specification (", x$mode, ")\n\n", sep = "")
    parsnip::model_printer(x, ...)

    if(!is.null(x$method$fit$args)) {
        cat("Model fit template:\n")
        print(parsnip::show_call(x))
    }

    invisible(x)
}

#' @export
#' @importFrom stats update
update.arima_reg <- function(object, parameters = NULL,
                             seasonal_period = NULL, non_seasonal_ar = NULL, non_seasonal_differences = NULL, non_seasonal_ma = NULL,
                             seasonal_ar = NULL, seasonal_differences = NULL, seasonal_ma = NULL,
                             fresh = FALSE, ...) {

    eng_args <- parsnip::update_engine_parameters(object$eng_args, fresh, ...)

    if (!is.null(parameters)) {
        parameters <- parsnip::check_final_param(parameters)
    }

    args <- list(
        seasonal_period            = rlang::enquo(seasonal_period),
        non_seasonal_ar            = rlang::enquo(non_seasonal_ar),
        non_seasonal_differences   = rlang::enquo(non_seasonal_differences),
        non_seasonal_ma            = rlang::enquo(non_seasonal_ma),
        seasonal_ar                = rlang::enquo(seasonal_ar),
        seasonal_differences       = rlang::enquo(seasonal_differences),
        seasonal_ma                = rlang::enquo(seasonal_ma)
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
        "arima_reg",
        args     = object$args,
        eng_args = object$eng_args,
        mode     = object$mode,
        method   = NULL,
        engine   = object$engine
    )
}


#' @export
#' @importFrom parsnip translate
translate.arima_reg <- function(x, engine = x$engine, ...) {
    if (is.null(engine)) {
        message("Used `engine = 'auto_arima'` for translation.")
        engine <- "auto_arima"
    }
    x <- parsnip::translate.default(pin_spec_args(x), engine, ...)

    x
}


# FIT - Arima -----

#' Fit an ARIMA model with forecast::Arima()
#'
#' @param x A data frame of predictors: a date or date-time column and any regressors
#' @param y A numeric vector of values to fit
#' @param period The seasonal period: `"auto"`, a number of rows, or a
#'  time-based phrase such as `"2 weeks"`.
#' @param p The order of the non-seasonal auto-regressive (AR) terms.
#' @param d The order of non-seasonal differencing.
#' @param q The order of the non-seasonal moving average (MA) terms.
#' @param P The order of the seasonal auto-regressive (SAR) terms.
#' @param D The order of seasonal differencing.
#' @param Q The order of the seasonal moving average (SMA) terms.
#' @param ... Additional arguments passed to `forecast::Arima()`
#'
#' @return An object of class `Arima_fit_impl`, made with [new_fc_bridge()].
#'
#' @keywords internal
#' @export
Arima_fit_impl <- function(x, y, period = "auto",
                           p = 0, d = 0, q = 0, P = 0, D = 0, Q = 0,
                           ...) {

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
    period    <- parse_period_from_index(index_tbl, period)
    idx_col   <- names(index_tbl)
    idx       <- timetk::tk_index(index_tbl)
    warn_skipped_periods(idx, period)

    # XREGS
    # Clean names, get xreg recipe, process predictors
    xreg_recipe <- create_xreg_recipe(predictor, prepare = TRUE)
    xreg_matrix <- juice_xreg_recipe(xreg_recipe, format = "matrix")
    xreg_recipe <- drop_recipe_training_data(xreg_recipe)

    # FIT
    outcome <- stats::ts(outcome, frequency = period)

    if (!is.null(xreg_matrix)) {
        fit_arima   <- forecast::Arima(outcome, order = c(p, d, q), seasonal = c(P, D, Q), xreg = xreg_matrix, ...)
    } else {
        fit_arima <- forecast::Arima(outcome, order = c(p, d, q), seasonal = c(P, D, Q), ...)
    }

    # RETURN
    new_fc_bridge(
        class = "Arima_fit_impl",

        # Models
        models = list(
            model_1 = fit_arima
        ),

        # Data - Date column (matches original), .actual, .fitted, and .residuals columns
        data = restore_row_order(tibble::tibble(
            !! idx_col  := idx,
            .actual      =  as.numeric(fit_arima$x),
            .fitted      =  as.numeric(fit_arima$fitted),
            .residuals   =  as.numeric(fit_arima$residuals)
        ), row_order),

        # Preprocessing Recipe (prepped) - Used in predict method
        extras = list(
            xreg_recipe = xreg_recipe
        ),

        # Description - Convert arima model parameters to short description
        desc = get_arima_description(fit_arima)
    )

}

#' @export
print.Arima_fit_impl <- function(x, ...) {
    print(x$models$model_1)
    invisible(x)
}


# FIT - Auto Arima -----

#' Fit an ARIMA model with forecast::auto.arima()
#'
#' @param x A data frame of predictors: a date or date-time column and any regressors
#' @param y A numeric vector of values to fit
#' @param period The seasonal period: `"auto"`, a number of rows, or a
#'  time-based phrase such as `"2 weeks"`.
#' @param max.p The maximum order of the non-seasonal auto-regressive (AR) terms.
#' @param max.d The maximum order of non-seasonal differencing.
#' @param max.q The maximum order of the non-seasonal moving average (MA) terms.
#' @param max.P The maximum order of the seasonal auto-regressive (SAR) terms.
#' @param max.D The maximum order of seasonal differencing.
#' @param max.Q The maximum order of the seasonal moving average (SMA) terms.
#' @param ... Additional arguments passed to `forecast::auto.arima()`
#'
#' @return An object of class `auto_arima_fit_impl`, made with [new_fc_bridge()].
#'
#' @keywords internal
#' @export
auto_arima_fit_impl <- function(x, y, period = "auto",
                                max.p = 5, max.d = 2, max.q = 5,
                                max.P = 2, max.D = 1, max.Q = 2, ...) {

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
    period    <- parse_period_from_index(index_tbl, period)
    idx_col   <- names(index_tbl)
    idx       <- timetk::tk_index(index_tbl)
    warn_skipped_periods(idx, period)

    # XREGS
    # Clean names, get xreg recipe, process predictors
    xreg_recipe <- create_xreg_recipe(predictor, prepare = TRUE)
    xreg_matrix <- juice_xreg_recipe(xreg_recipe, format = "matrix")
    xreg_recipe <- drop_recipe_training_data(xreg_recipe)

    # FIT
    outcome <- stats::ts(outcome, frequency = period)

    if (!is.null(xreg_matrix)) {
        xreg_matrix <- as.matrix(xreg_matrix)
        fit_arima   <- forecast::auto.arima(outcome,
                                            max.p = max.p, max.d = max.d, max.q = max.q,
                                            max.P = max.P, max.D = max.D, max.Q = max.Q,
                                            xreg = xreg_matrix, ...)
    } else {
        fit_arima <- forecast::auto.arima(outcome,
                                          max.p = max.p, max.d = max.d, max.q = max.q,
                                          max.P = max.P, max.D = max.D, max.Q = max.Q,
                                          ...)
    }

    # RETURN
    new_fc_bridge(
        class = "auto_arima_fit_impl",

        # Models
        models = list(
            model_1 = fit_arima
        ),

        # Data - Date column (matches original), .actual, .fitted, and .residuals columns.
        # auto.arima() drops missing values at the start of the series.
        data = restore_row_order(tibble::tibble(
            !! idx_col  := idx,
            .actual      =  pad_front(fit_arima$x, length(y)),
            .fitted      =  pad_front(fit_arima$fitted, length(y)),
            .residuals   =  pad_front(fit_arima$residuals, length(y))
        ), row_order),

        # Preprocessing Recipe (prepped) - Used in predict method
        extras = list(
            xreg_recipe = xreg_recipe
        ),

        # Description - Converts arima model arguments to short description
        desc = get_arima_description(fit_arima)
    )

}

#' @export
print.auto_arima_fit_impl <- function(x, ...) {
    print(x$models$model_1)
    invisible(x)
}


# PREDICT ----
# - auto.arima produces an Arima model

#' @export
predict.auto_arima_fit_impl <- function(object, new_data, ...) {
    Arima_predict_impl(object, new_data, ...)
}

#' @export
predict.Arima_fit_impl <- function(object, new_data, ...) {
    Arima_predict_impl(object, new_data, ...)
}

#' Predict from an ARIMA model
#'
#' @inheritParams parsnip::predict.model_fit
#' @param ... Additional arguments passed to `forecast::forecast()`
#'
#' @return A numeric vector with one prediction per row of `new_data`.
#'
#' @keywords internal
#' @export
Arima_predict_impl <- function(object, new_data, ...) {

    if (nrow(new_data) == 0) return(numeric())

    # PREPARE INPUTS
    model       <- object$models$model_1
    idx_train   <- object$data %>% timetk::tk_index()
    xreg_recipe <- object$extras$xreg_recipe
    h_horizon   <- nrow(new_data)

    # XREG
    xreg_matrix <- bake_xreg_recipe(xreg_recipe, new_data, format = "matrix")

    # PREDICTIONS
    if (!is.null(xreg_matrix)) {
        preds_forecast <- forecast::forecast(model, h = h_horizon, xreg = xreg_matrix, ...)
    } else {
        preds_forecast <- forecast::forecast(model, h = h_horizon, ...)
    }

    # Return predictions as numeric vector
    preds <- as.numeric(preds_forecast$mean)

    return(preds)

}










