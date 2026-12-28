# HIERARCHICAL REGRESSION ----

#' General interface for temporal hierarchical forecasting (THIEF) models
#'
#' @description
#' `temporal_hierarchy()` creates a _specification_ of a temporal hierarchical
#'  forecasting model, which forecasts the series at several levels of time aggregation
#'  and combines the results. Its engine requires the `thief` package.
#'
#' @param mode The model mode. The only value is "regression".
#' @param seasonal_period The seasonal period: `"auto"` (the default), a number of
#'  rows such as `12`, or a time-based phrase such as `"1 year"`.
#'  See Fit Details below.
#' @param combination_method How to combine the forecasts of the levels:
#'
#'  * "struc" (default): Structural scaling: weights from the temporal hierarchy
#'  * "mse": Variance scaling: weights from the in-sample MSE
#'  * "ols": Unscaled OLS combination weights
#'  * "bu": Bottom-up combination, which ignores all aggregate forecasts
#'  * "shr": GLS with a shrinkage (to block diagonal) estimate of residuals
#'  * "sam": GLS with the sample covariance matrix of residuals
#'
#' @param use_model The model that forecasts each aggregation level:
#'
#'  * "ets" (default): exponential smoothing
#'  * "arima": ARIMA
#'  * "theta": theta
#'  * "naive": random walk forecasts
#'  * "snaive": seasonal naive forecasts, which repeat the last season
#'
#' @return A parsnip model specification of class `temporal_hierarchy`.
#'
#' @references
#' - For forecasting with temporal hierarchies see: Athanasopoulos G., Hyndman R.J., Kourentzes N., Petropoulos F. (2017) Forecasting with Temporal Hierarchies. *European Journal of Operational Research*, 262(1), 60-74.
#' - For combination operators see: Kourentzes N., Barrow B.K., Crone S.F. (2014) Neural network ensemble operators for time series forecasting. *Expert Systems with Applications*, 41(9), 4235-4244.
#'
#' @details
#' Choose an engine with `set_engine()`. Without it, the engine is "thief":
#'
#'  - "thief": `thief::thief()`
#'
#' @section Engine Details:
#'
#' The model arguments map to these engine arguments:
#'
#' ```{r echo = FALSE, eval = rlang::is_installed("thief")}
#' # parsnip::convert_args("temporal_hierarchy")
#' tibble::tribble(
#'     ~ "fcflow", ~ "thief::thief()",
#'     "combination_method", "comb",
#'     "use_model", "usemodel") %>% knitr::kable()
#' ```
#'
#' Set other options with `set_engine()`.
#'
#' __thief__
#'
#' The engine uses `thief::thief()`.
#'
#' Function parameters:
#' ```{r echo = FALSE, eval = rlang::is_installed("thief")}
#' str(thief::thief)
#' ```
#'
#' The model needs a seasonal period above 1 and at least two seasons of data. With
#' fewer than three, set `seasonal_period` to a number, because `"auto"` can choose 1. If
#' `new_data` has more rows than two seasonal periods, `predict()` fits the model again
#' to the training outcome for that horizon, unless you set a longer `h` in
#' `set_engine()`.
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
#'
#' The period must be greater than 1: `fit()` stops with `1` or `"none"`.
#'
#' __Regressors__
#'
#' This model is univariate. It ignores predictors other than the date column.
#'
#' @seealso [parsnip::fit.model_spec()], [parsnip::set_engine()]
#'
#' @examplesIf rlang::is_installed("thief")
#' library(dplyr)
#' library(parsnip)
#' library(rsample)
#' library(timetk)
#' library(thief)
#'
#' # Data
#' m750 <- m4_monthly %>% filter(id == "M750")
#' m750
#'
#' # Split data 80/20
#' splits <- initial_time_split(m750, prop = 0.8)
#'
#' # Temporal hierarchy
#'
#' # Model spec with the defaults: combination_method = "struc",
#' # use_model = "ets"
#' model_spec <- temporal_hierarchy() %>%
#'     set_engine("thief")
#'
#' # Fit
#' model_fit <- model_spec %>%
#'     fit(log(value) ~ date, data = training(splits))
#' model_fit
#'
#' @export
temporal_hierarchy <- function(mode = "regression", seasonal_period = NULL,
                               combination_method = NULL, use_model = NULL) {

    args <- list(
        seasonal_period    = rlang::enquo(seasonal_period),
        combination_method = rlang::enquo(combination_method),
        use_model          = rlang::enquo(use_model)
    )

    parsnip::new_model_spec(
        "temporal_hierarchy",
        args     = args,
        eng_args = NULL,
        mode     = mode,
        method   = NULL,
        engine   = "thief"
    )

}

#' @export
print.temporal_hierarchy <- function(x, ...) {
    cat("Temporal Hierarchical Forecasting Model Specification (", x$mode, ")\n\n", sep = "")
    parsnip::model_printer(x, ...)

    if(!is.null(x$method$fit$args)) {
        cat("Model fit template:\n")
        print(parsnip::show_call(x))
    }

    invisible(x)
}

#' @export
#' @importFrom stats update
update.temporal_hierarchy <- function(object, parameters = NULL,
                                      seasonal_period = NULL,
                                      combination_method = NULL, use_model = NULL,
                                      fresh = FALSE, ...) {

    eng_args <- parsnip::update_engine_parameters(object$eng_args, fresh, ...)

    if (!is.null(parameters)) {
        parameters <- parsnip::check_final_param(parameters)
    }

    args <- list(
        seasonal_period    = rlang::enquo(seasonal_period),
        combination_method = rlang::enquo(combination_method),
        use_model          = rlang::enquo(use_model)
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
        "temporal_hierarchy",
        args     = object$args,
        eng_args = object$eng_args,
        mode     = object$mode,
        method   = NULL,
        engine   = object$engine
    )
}


#' @export
#' @importFrom parsnip translate
translate.temporal_hierarchy <- function(x, engine = x$engine, ...) {
    if (is.null(engine)) {
        message("Used `engine = 'thief'` for translation.")
        engine <- "thief"
    }
    x <- parsnip::translate.default(pin_spec_args(x), engine, ...)

    x
}


# temporal_hierarchy -----

#' Low-level temporal hierarchy fit function
#'
#' @param x A data frame of predictors, including a date or date-time column.
#' @param y A numeric vector of values to fit.
#' @param period The seasonal period: `"auto"`, a number of rows, or a
#'  time-based phrase such as `"2 weeks"`.
#' @param comb How to combine the forecasts of the levels.
#' @param usemodel The model that forecasts each aggregation level.
#' @param ... Additional arguments passed to `thief::thief()`.
#'
#' @keywords internal
#' @export
temporal_hier_fit_impl <- function(x, y,
                                   period = "auto",
                                   comb = c("struc", "mse", "ols", "bu", "shr", "sam"),
                                   usemodel = c("ets", "arima", "theta", "naive", "snaive"),
                                   ...) {

    others <- list(...)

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

    outcome <- stats::ts(y, frequency = period)

    fit_thief <- thief::thief(y = outcome, comb = comb, usemodel = usemodel, ...)

    # Rows of the date-ordered data that thief keeps
    kept <- seq_along(idx)

    if (length(idx) != length(as.numeric(fit_thief$fitted))){

        # SUPPRESS WARNING MESSAGE FROM tk_tbl()
        # Warning message:
        #     `type_convert()` only converts columns of type 'character'.
        # - `df` has no columns of type 'character'
        suppressWarnings({
            x         <- fit_thief$x %>% timetk::tk_tbl() %>% tibble::rowid_to_column()
            fitted    <- fit_thief$fitted %>% timetk::tk_tbl()
            residuals <- fit_thief$residuals %>% timetk::tk_tbl()
        })

        val <- x %>%
              dplyr::inner_join(fitted, by = "index") %>%
              dplyr::rename(x = value.x, fitted = value.y) %>%
              dplyr::inner_join(residuals, by = "index") %>%
              dplyr::rename(residuals = value)

        kept <- val$rowid

        idx <- idx %>%
            timetk::tk_tbl(preserve_index = FALSE) %>%
            tibble::rowid_to_column() %>%
            dplyr::filter(rowid %in% .env$val$rowid)

        data <- tibble::tibble(
            !! idx_col := idx$data,
            .actual    = val$x,
            .fitted    = val$fitted,
            .residuals = val$residuals
        )

    } else {

        data <- tibble::tibble(
            !! idx_col  := idx,
            .actual      =  as.numeric(fit_thief$x),
            .fitted      =  as.numeric(fit_thief$fitted),
            .residuals   =  as.numeric(fit_thief$residuals)
        )

    }

    # RETURN
    new_fc_bridge(
        class = "temporal_hier_fit_impl",

        # Models
        models = list(
            model_1 = fit_thief
        ),

        # Data - Date column (matches original), .actual, .fitted, and .residuals columns
        data = restore_row_order(data, row_order, kept),

        # Preprocessing Recipe (prepped) - Used in predict method
        extras = list(
            outcome  = outcome,
            comb     = comb,
            usemodel = usemodel,
            others   = others
        ),

        # Description
        desc = "Temporal Hierarchical Forecasting Model"
    )

}

#' @export
print.temporal_hier_fit_impl <- function(x, ...) {
    print(x$models$model_1)
    invisible(x)
}



#' @export
predict.temporal_hier_fit_impl <- function(object, new_data, ...) {
    temporal_hier_predict_impl(object, new_data, ...)
}

#' Bridge prediction function for temporal hierarchy models
#'
#' @inheritParams parsnip::predict.model_fit
#' @param ... Not used.
#'
#' @keywords internal
#' @export
temporal_hier_predict_impl <- function(object, new_data, ...) {
    if (nrow(new_data) == 0) return(numeric())

    # PREPARE INPUTS
    model         <- object$models$model_1
    outcome       <- object$extras$outcome
    comb          <- object$extras$comb
    usemodel      <- object$extras$usemodel
    others        <- object$extras$others

    h_horizon      <- nrow(new_data)

    # The stored fit forecasts two seasonal cycles. Longer horizons refit
    # with the same engine arguments so the forecast comes from the same model.
    if (h_horizon <= length(model$mean)) {
        pred_forecast <- forecast::forecast(model, h = h_horizon)
    } else {
        others$h <- NULL
        pred_forecast <- rlang::exec(
            thief::thief, y = outcome, h = h_horizon, comb = comb, usemodel = usemodel, !!!others
        )
    }

    preds <- as.numeric(pred_forecast$mean)

    return(preds)
}






