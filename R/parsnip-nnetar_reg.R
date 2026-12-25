# NNETAR ----

#' General interface for NNETAR regression models
#'
#' `nnetar_reg()` creates a _specification_ of an NNETAR model, a neural network with
#'  lagged values of the outcome as inputs. Its engine uses the `forecast` package.
#'
#' @inheritParams arima_reg
#' @inheritParams parsnip::mlp
#' @param num_networks The number of networks to fit, each with different random
#'  starting weights. The forecast is their average.
#'
#' @return A parsnip model specification of class `nnetar_reg`.
#'
#' @details
#' Choose an engine with `set_engine()`. Without it, the engine is "nnetar":
#'
#'  - "nnetar": [forecast::nnetar()]
#'
#' To change the arguments of an existing specification, use `update()`.
#'
#' @section Engine Details:
#'
#' The model arguments map to these engine arguments (fcflow defaults in
#' parentheses):
#'
#' ```{r echo = FALSE}
#' # parsnip::convert_args("nnetar_reg")
#' tibble::tribble(
#'     ~ "fcflow", ~ "forecast::nnetar",
#'     "seasonal_period", "ts(frequency)",
#'     "non_seasonal_ar", "p (1)",
#'     "seasonal_ar", "P (1)",
#'     "hidden_units", "size (10)",
#'     "num_networks", "repeats (20)",
#'     "epochs", "maxit (100)",
#'     "penalty", "decay (0)"
#' ) %>% knitr::kable()
#' ```
#'
#' Set other options with `set_engine()`.
#'
#' __nnetar__
#'
#' The engine uses [forecast::nnetar()].
#'
#' Function parameters:
#' ```{r echo = FALSE}
#' str(forecast::nnetar)
#' ```
#'
#' Parameter notes:
#'  - `xreg`: Comes from the predictors in `fit()`. Do not set it yourself.
#'  - `size`: 10 by default. `forecast::nnetar()` itself derives it from the number of inputs.
#'  - `p` and `P`: 1 by default. `forecast::nnetar()` itself selects `p` from the data.
#'  - `maxit` and `decay`: Parameters of `nnet::nnet()`, set with `epochs` and `penalty`.
#'
#' @section Fit Details:
#'
#' __Dates__
#'
#' Include a date or date-time column as a predictor, for example
#' `fit(y ~ date)`.
#'
#' The engine sorts the rows by date and takes them as consecutive periods of
#' one series. It warns when dates repeat or when the series skips periods. For
#' several series, fit one model per series, for example with [fc_nested_fit()].
#'
#' __Seasonal period__
#'
#' Set `seasonal_period` to one of:
#'
#' - `"auto"`: the usual season of the time scale, such as 12 for monthly
#'   and 7 for daily data. A series with fewer than three such cycles gets the
#'   next shorter period (3 for monthly data), or 1 when that is too long as well.
#'   Yearly data gets 1, and half-yearly data 2.
#' - A number of rows, such as `12` for a yearly season in monthly data.
#' - A time-based phrase, such as `"1 year"` or `"12 months"`, which gives 12 for
#'   monthly data. `"daily"`, `"weekly"` and `"yearly"` also work.
#' - `1` or `"none"`: no seasonality.
#'
#' __Regressors__
#'
#' Add regressors as predictors next to the date. Both of these calls use
#' `month.lbl` as a regressor:
#'
#' - `fit(y ~ date + month.lbl, data = data)`
#' - `fit_xy(data[, c("date", "month.lbl")], y = data$y)`
#'
#' Numeric and logical columns enter as they are. The engine converts factor and
#' character columns to dummy variables. It leaves out date columns, and columns that
#' are constant in the training data. The data you predict on must have the
#' same regressor columns.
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
#' # NNETAR
#'
#' # Model spec
#' model_spec <- nnetar_reg() %>%
#'     set_engine("nnetar")
#'
#' # Fit
#' set.seed(123)
#' model_fit <- model_spec %>%
#'     fit(log(value) ~ date, data = training(splits))
#' model_fit
#'
#' @export
nnetar_reg <- function(mode = "regression", seasonal_period = NULL,
                       non_seasonal_ar = NULL, seasonal_ar = NULL,
                       hidden_units = NULL, num_networks = NULL,
                       penalty = NULL, epochs = NULL) {

    args <- list(
        seasonal_period           = rlang::enquo(seasonal_period),
        non_seasonal_ar           = rlang::enquo(non_seasonal_ar),
        seasonal_ar               = rlang::enquo(seasonal_ar),
        hidden_units              = rlang::enquo(hidden_units),
        num_networks              = rlang::enquo(num_networks),
        penalty                   = rlang::enquo(penalty),
        epochs                    = rlang::enquo(epochs)
    )

    parsnip::new_model_spec(
        "nnetar_reg",
        args     = args,
        eng_args = NULL,
        mode     = mode,
        method   = NULL,
        engine   = "nnetar"
    )

}

#' @export
print.nnetar_reg <- function(x, ...) {
    cat("Neural Network Auto Regression (NNETAR) Model Specification (", x$mode, ")\n\n", sep = "")
    parsnip::model_printer(x, ...)

    if(!is.null(x$method$fit$args)) {
        cat("Model fit template:\n")
        print(parsnip::show_call(x))
    }

    invisible(x)
}

#' @export
#' @importFrom stats update
update.nnetar_reg <- function(object, parameters = NULL,
                             seasonal_period = NULL,
                             non_seasonal_ar = NULL, seasonal_ar = NULL,
                             hidden_units = NULL, num_networks = NULL,
                             penalty = NULL, epochs = NULL,
                             fresh = FALSE, ...) {

    eng_args <- parsnip::update_engine_parameters(object$eng_args, fresh, ...)

    if (!is.null(parameters)) {
        parameters <- parsnip::check_final_param(parameters)
    }

    args <- list(
        seasonal_period           = rlang::enquo(seasonal_period),
        non_seasonal_ar           = rlang::enquo(non_seasonal_ar),
        seasonal_ar               = rlang::enquo(seasonal_ar),
        hidden_units              = rlang::enquo(hidden_units),
        num_networks              = rlang::enquo(num_networks),
        penalty                   = rlang::enquo(penalty),
        epochs                    = rlang::enquo(epochs)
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
        "nnetar_reg",
        args     = object$args,
        eng_args = object$eng_args,
        mode     = object$mode,
        method   = NULL,
        engine   = object$engine
    )
}


#' @export
#' @importFrom parsnip translate
translate.nnetar_reg <- function(x, engine = x$engine, ...) {
    if (is.null(engine)) {
        message("Used `engine = 'nnetar'` for translation.")
        engine <- "nnetar"
    }
    x <- parsnip::translate.default(pin_spec_args(x), engine, ...)

    x
}


# FIT - NNETAR -----

#' Low-level NNETAR fit function
#'
#' @inheritParams forecast::nnetar
#' @param x A data frame of predictors, including a date or date-time column.
#' @param y A numeric vector of values to fit.
#' @param period The seasonal period: `"auto"`, a number of rows, or a
#'  time-based phrase such as `"2 weeks"`.
#' @param decay The weight decay. The default is 0.
#' @param maxit The maximum number of iterations. The default is 100.
#' @param ... Additional arguments passed to `forecast::nnetar()`.
#'
#' @keywords internal
#' @export
nnetar_fit_impl <- function(x, y, period = "auto",
                            p = 1, P = 1, size = 10, repeats = 20,
                            decay = 0, maxit = 100,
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
    outcome    <- stats::ts(outcome, frequency = period)
    fit_nnetar <- forecast::nnetar(y = outcome,
                                   # forecast args
                                   p = p, P = P, size = size, repeats = repeats, xreg = xreg_matrix,
                                   # nnet args
                                   decay = decay, maxit = maxit,
                                   ...)

    # RETURN
    new_fc_bridge(
        class = "nnetar_fit_impl",

        # Models
        models = list(
            model_1 = fit_nnetar
        ),

        # Data - Date column (matches original), .actual, .fitted, and .residuals columns
        data = restore_row_order(tibble::tibble(
            !! idx_col  := idx,
            .actual      =  as.numeric(fit_nnetar$x),
            .fitted      =  as.numeric(fit_nnetar$fitted),
            .residuals   =  as.numeric(fit_nnetar$residuals)
        ), row_order),

        # Preprocessing Recipe (prepped) - Used in predict method
        extras = list(
            xreg_recipe = xreg_recipe
        ),

        # Description - Convert arima model parameters to short description
        desc = fit_nnetar$method
    )

}

#' @export
print.nnetar_fit_impl <- function(x, ...) {
    print(x$models$model_1)
    invisible(x)
}


# PREDICT ----

#' @export
predict.nnetar_fit_impl <- function(object, new_data, ...) {
    nnetar_predict_impl(object, new_data, ...)
}

#' Bridge prediction function for NNETAR models
#'
#' @inheritParams parsnip::predict.model_fit
#' @param ... Additional arguments passed to `forecast::forecast()`.
#'
#' @keywords internal
#' @export
nnetar_predict_impl <- function(object, new_data, ...) {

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










