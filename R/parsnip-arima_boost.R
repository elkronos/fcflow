# ARIMA BOOST ----

#' Boosted ARIMA regression models
#'
#' `arima_boost()` specifies a model in two stages: an ARIMA model of the series,
#' then an XGBoost model that uses your regressors to predict the errors of the
#' ARIMA model. The forecast is the sum of both. You need the `xgboost` package.
#'
#' @inheritParams parsnip::boost_tree
#' @param mode The model mode. The only value is "regression".
#' @param sample_size A number between 0 and 1 for the proportion of rows
#'  sampled for each boosting iteration (xgboost `subsample`). When you tune it,
#'  the candidates come from `dials::sample_prop()` with a range of 0.5 to 1.
#' @param seasonal_period The seasonal period: `"auto"` (the default), a number of
#'  rows such as `12`, or a time-based phrase such as `"1 year"`.
#'  See Fit Details below.
#' @param non_seasonal_ar The order of the non-seasonal auto-regressive (AR) terms ("p").
#' @param non_seasonal_differences The order of non-seasonal differencing ("d").
#' @param non_seasonal_ma The order of the non-seasonal moving average (MA) terms ("q").
#' @param seasonal_ar The order of the seasonal auto-regressive (SAR) terms ("P").
#' @param seasonal_differences The order of seasonal differencing ("D").
#' @param seasonal_ma The order of the seasonal moving average (SMA) terms ("Q").
#' @param stop_iter The number of iterations without improvement before
#'   stopping, at least 2 (`xgboost` only).
#'
#' @details
#' Choose an engine with `set_engine()`. Without it, the engine is "auto_arima_xgboost":
#'
#' - "auto_arima_xgboost": [forecast::auto.arima()] selects the ARIMA orders,
#'   then [xgboost::xgb.train()] fits the errors
#' - "arima_xgboost": [forecast::Arima()] fits the orders you give, then
#'   [xgboost::xgb.train()] fits the errors
#'
#' To change the arguments of an existing specification, use `update()`.
#'
#' @return A parsnip model specification of class `arima_boost`.
#'
#' @section Engine Details:
#'
#' The arguments of `arima_boost()` map to these engine arguments
#' (engine defaults in parentheses):
#'
#' Model 1, ARIMA:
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
#' Model 2, XGBoost:
#'
#' ```{r echo = FALSE}
#' # parsnip::convert_args("arima_boost")
#' tibble::tribble(
#'     ~ "fcflow", ~ "xgboost::xgb.train",
#'     "tree_depth", "max_depth (6)",
#'     "trees", "nrounds (15)",
#'     "learn_rate", "eta (0.3)",
#'     "mtry", "colsample_bynode (all columns)",
#'     "min_n", "min_child_weight (1)",
#'     "loss_reduction", "gamma (0)",
#'     "sample_size", "subsample (1)",
#'     "stop_iter", "early_stopping_rounds (none)"
#' ) %>% knitr::kable()
#' ```
#'
#' `mtry` is a number of columns. To give a proportion, add `counts = FALSE` in
#' `set_engine()`.
#'
#' With the `auto_arima_xgboost` engine, the ARIMA orders you set are upper
#' limits. `auto.arima()` selects the orders of the model within them.
#'
#' __Options for the ARIMA stage__
#'
#' Arguments in `set_engine()` that the engine does not name go to XGBoost.
#' `lambda` is the Box-Cox parameter of the ARIMA model, so set the L2 penalty of XGBoost
#' with `reg_lambda`.
#' Give options for the ARIMA model in the `arima_args` engine argument, a named list
#' passed to `forecast::auto.arima()` or `forecast::Arima()`, for example
#' `set_engine("arima_xgboost", arima_args = list(method = "ML", optim.control = list(maxit = 500)))`.
#' A value in `arima_args` takes precedence over an engine argument of the same name.
#'
#' `arima_args` cannot set the series (`y`, `x`), the regressors (`xreg`, which go to
#' XGBoost) or the orders that the model specification sets (`order` and `seasonal`
#' for `forecast::Arima()`, `max.p` to `max.Q` for `forecast::auto.arima()`).
#'
#' The `arima_xgboost` engine fits with `method = "CSS-ML"`, the default of
#' `forecast::Arima()`. The `arima` engine of [arima_reg()] uses `"ML"`; to match it, use
#' `arima_args = list(method = "ML")`.
#'
#' __Engine functions__
#'
#' ```{r echo = FALSE}
#' str(forecast::auto.arima)
#' ```
#'
#' ```{r echo = FALSE}
#' str(xgboost::xgb.train)
#' ```
#'
#' fcflow puts the XGBoost parameters you give in `set_engine()` into the
#' `params` list of `xgb.train()`.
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
#' XGBoost uses the regressors; the ARIMA stage does not. Add them as predictors
#' next to the date. Without regressors, the engine fits the ARIMA model alone.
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
#' @examplesIf rlang::is_installed("xgboost")
#' \donttest{
#' library(dplyr)
#' library(lubridate)
#' library(parsnip)
#' library(rsample)
#' library(timetk)
#'
#' # Data
#' m750 <- m4_monthly %>% filter(id == "M750")
#'
#' # Split the data 90/10
#' splits <- initial_time_split(m750, prop = 0.9)
#'
#' # Model specification
#'
#' # Set the ARIMA orders, boosting parameters and engine
#' model_spec <- arima_boost(
#'
#'     # ARIMA arguments
#'     seasonal_period = 12,
#'     non_seasonal_ar = 0,
#'     non_seasonal_differences = 1,
#'     non_seasonal_ma = 1,
#'     seasonal_ar     = 0,
#'     seasonal_differences = 1,
#'     seasonal_ma     = 1,
#'
#'     # XGBoost arguments
#'     tree_depth = 6,
#'     learn_rate = 0.1
#' ) %>%
#'     set_engine(engine = "arima_xgboost")
#'
#' # Fit
#'
#' # The numeric date and the month are the regressors for XGBoost
#' model_fit_boosted <- model_spec %>%
#'     fit(value ~ date + as.numeric(date) + month(date, label = TRUE),
#'         data = training(splits))
#' model_fit_boosted
#' }
#'
#' @export
arima_boost <- function(mode = "regression", seasonal_period = NULL,
                        non_seasonal_ar = NULL, non_seasonal_differences = NULL, non_seasonal_ma = NULL,
                        seasonal_ar = NULL, seasonal_differences = NULL, seasonal_ma = NULL,
                        mtry = NULL, trees = NULL, min_n = NULL,
                        tree_depth = NULL, learn_rate = NULL,
                        loss_reduction = NULL,
                        sample_size = NULL, stop_iter = NULL
                        ) {

    args <- list(

        # ARIMA
        seasonal_period           = rlang::enquo(seasonal_period),
        non_seasonal_ar           = rlang::enquo(non_seasonal_ar),
        non_seasonal_differences  = rlang::enquo(non_seasonal_differences),
        non_seasonal_ma           = rlang::enquo(non_seasonal_ma),
        seasonal_ar               = rlang::enquo(seasonal_ar),
        seasonal_differences      = rlang::enquo(seasonal_differences),
        seasonal_ma               = rlang::enquo(seasonal_ma),

        # XGBoost
        mtry                      = rlang::enquo(mtry),
        trees                     = rlang::enquo(trees),
        min_n                     = rlang::enquo(min_n),
        tree_depth                = rlang::enquo(tree_depth),
        learn_rate                = rlang::enquo(learn_rate),
        loss_reduction            = rlang::enquo(loss_reduction),
        sample_size               = rlang::enquo(sample_size),
        stop_iter                 = rlang::enquo(stop_iter)
    )

    parsnip::new_model_spec(
        "arima_boost",
        args     = args,
        eng_args = NULL,
        mode     = mode,
        method   = NULL,
        engine   = "auto_arima_xgboost"
    )

}

#' @export
print.arima_boost <- function(x, ...) {
    cat("Time Series Model w/ XGBoost Error Specification (", x$mode, ")\n\n", sep = "")
    parsnip::model_printer(x, ...)

    if(!is.null(x$method$fit$args)) {
        cat("Model fit template:\n")
        print(parsnip::show_call(x))
    }

    invisible(x)
}

#' @export
#' @importFrom stats update
update.arima_boost <- function(object,
                               parameters = NULL, seasonal_period = NULL,
                               non_seasonal_ar = NULL, non_seasonal_differences = NULL, non_seasonal_ma = NULL,
                               seasonal_ar = NULL, seasonal_differences = NULL, seasonal_ma = NULL,
                               mtry = NULL, trees = NULL, min_n = NULL,
                               tree_depth = NULL, learn_rate = NULL,
                               loss_reduction = NULL,
                               sample_size = NULL, stop_iter = NULL,
                               fresh = FALSE, ...) {

    eng_args <- parsnip::update_engine_parameters(object$eng_args, fresh, ...)

    if (!is.null(parameters)) {
        parameters <- parsnip::check_final_param(parameters)
    }

    args <- list(

        # ARIMA
        seasonal_period           = rlang::enquo(seasonal_period),
        non_seasonal_ar           = rlang::enquo(non_seasonal_ar),
        non_seasonal_differences  = rlang::enquo(non_seasonal_differences),
        non_seasonal_ma           = rlang::enquo(non_seasonal_ma),
        seasonal_ar               = rlang::enquo(seasonal_ar),
        seasonal_differences      = rlang::enquo(seasonal_differences),
        seasonal_ma               = rlang::enquo(seasonal_ma),

        # XGBoost
        mtry                      = rlang::enquo(mtry),
        trees                     = rlang::enquo(trees),
        min_n                     = rlang::enquo(min_n),
        tree_depth                = rlang::enquo(tree_depth),
        learn_rate                = rlang::enquo(learn_rate),
        loss_reduction            = rlang::enquo(loss_reduction),
        sample_size               = rlang::enquo(sample_size),
        stop_iter                 = rlang::enquo(stop_iter)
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
        "arima_boost",
        args     = object$args,
        eng_args = object$eng_args,
        mode     = object$mode,
        method   = NULL,
        engine   = object$engine
    )
}


#' @export
#' @importFrom parsnip translate
translate.arima_boost <- function(x, engine = x$engine, ...) {
    if (is.null(engine)) {
        message("Used `engine = 'auto_arima_xgboost'` for translation.")
        engine <- "auto_arima_xgboost"
    }
    x <- parsnip::translate.default(pin_spec_args(x), engine, ...)

    x
}



# FIT BRIDGE - AUTO ARIMA ----

#' Fit an auto ARIMA model with XGBoost errors
#'
#' @inheritParams forecast::auto.arima
#' @inheritParams parsnip::xgb_train
#' @param x A data frame of predictors: a date or date-time column and any regressors,
#'  which go to XGBoost
#' @param y A numeric vector of values to fit
#' @param period The seasonal period: `"auto"`, a number of rows, or a
#'  time-based phrase such as `"2 weeks"`.
#' @param max.p The maximum order of the non-seasonal auto-regressive (AR) terms.
#' @param max.d The maximum order of non-seasonal differencing.
#' @param max.q The maximum order of the non-seasonal moving average (MA) terms.
#' @param max.P The maximum order of the seasonal auto-regressive (SAR) terms.
#' @param max.D The maximum order of seasonal differencing.
#' @param max.Q The maximum order of the seasonal moving average (SMA) terms.
#' @param max_depth The maximum depth of each tree.
#' @param nrounds The number of boosting iterations.
#' @param eta The learning rate, between 0 and 1.
#' @param colsample_bytree The number of columns sampled for each tree, or a
#'  proportion with `counts = FALSE`. `NULL` uses all columns.
#' @param min_child_weight The minimum sum of instance weights a child node
#'  needs for a split.
#' @param gamma The minimum loss reduction needed to split a leaf node.
#' @param subsample The proportion of rows sampled for each iteration.
#' @param validation The proportion of rows, at least 0 and below 1, held out at
#'  random to assess performance for early stopping.
#' @param early_stop `NULL`, or the number of iterations without improvement
#'  before training stops (at least 2). Performance comes from the validation
#'  set, or from the training set when `validation` is 0.
#' @param arima_args A named list of other arguments for `forecast::auto.arima()`.
#'  They take precedence over the arguments above of the same name.
#' @param weights `NULL`, or a numeric vector with one XGBoost case weight per row of
#'  `x`, in the order of the rows of `x`.
#' @param ... Additional arguments passed to `xgboost::xgb.train()`
#'
#' @return An object of class `auto_arima_xgboost_fit_impl`, made with [new_fc_bridge()].
#'
#' @keywords internal
#' @export
#' @importFrom stats frequency
auto_arima_xgboost_fit_impl <- function(x, y, period = "auto",
                                        max.p = 5, max.d = 2, max.q = 5,
                                        max.P = 2, max.D = 1, max.Q = 2,

                                        max.order = 5, d = NA, D = NA,
                                        start.p = 2,
                                        start.q = 2,
                                        start.P = 1,
                                        start.Q = 1,
                                        stationary = FALSE,
                                        seasonal = TRUE,
                                        ic = c("aicc", "aic", "bic"),
                                        stepwise = TRUE,
                                        nmodels = 94,
                                        trace = FALSE,
                                        approximation = NULL,
                                        method = NULL,
                                        truncate = NULL,
                                        test = c("kpss", "adf", "pp"),
                                        test.args = list(),
                                        seasonal.test = c("seas", "ocsb", "hegy", "ch"),
                                        seasonal.test.args = list(),
                                        allowdrift = TRUE,
                                        allowmean = TRUE,
                                        lambda = NULL,
                                        biasadj = FALSE,
                                        arima_args = list(),
                                        # stats::arima
                                        # SSinit = c("Gardner1980", "Rossignol2011"),
                                        # optim.method = "BFGS",
                                        # optim.control = list(), kappa = 1e6,

                                        # xgboost params
                                        max_depth = 6,
                                        nrounds = 15,
                                        eta  = 0.3,
                                        colsample_bytree = NULL,
                                        colsample_bynode = NULL,
                                        min_child_weight = 1,
                                        gamma = 0,
                                        subsample = 1,
                                        validation = 0,
                                        early_stop = NULL,
                                        weights = NULL,
                                        ...) {

    # The engine takes the rows as consecutive periods
    row_order <- training_date_order(x)
    if (!is.null(row_order)) {
        x <- x[row_order, , drop = FALSE]
        y <- y[row_order]
        weights <- reorder_weights(weights, row_order)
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
    xreg_recipe <- create_xreg_recipe(predictor, prepare = TRUE, one_hot = FALSE)
    xreg_tbl    <- juice_xreg_recipe(xreg_recipe, format = "tbl")
    xreg_recipe <- drop_recipe_training_data(xreg_recipe)

    # FIT
    outcome <- stats::ts(outcome, frequency = period)

    # Options for auto.arima(): those it already gets below replace the
    # engine's values, the others are added to the call
    arima_args <- check_arima_args(
        arima_args,
        reserved = c("y", "x", "xreg", "max.p", "max.d", "max.q", "max.P", "max.D", "max.Q"),
        fn       = "forecast::auto.arima"
    )
    named_args <- intersect(names(arima_args), auto_arima_call_args)
    for (nm in named_args) assign(nm, arima_args[[nm]])
    arima_args <- arima_args[setdiff(names(arima_args), named_args)]

    # Default matches forecast::auto.arima(), evaluated on the outcome series
    # (not the predictor data frame `x`)
    if (is.null(approximation)) {
        approximation <- (length(outcome) > 150 | stats::frequency(outcome) > 12)
    }

    # auto.arima
    fit_arima   <- rlang::inject(forecast::auto.arima(outcome,
                                        max.p = max.p, max.d = max.d, max.q = max.q,
                                        max.P = max.P, max.D = max.D, max.Q = max.Q,
                                        max.order = max.order, d = d, D = D,
                                        start.p = start.p, start.q = start.q,
                                        start.P = start.P, start.Q = start.Q,
                                        stationary = stationary, seasonal = seasonal,
                                        ic = ic, stepwise = stepwise,
                                        nmodels = nmodels, trace = trace,
                                        approximation = approximation,
                                        method = method, truncate = truncate,
                                        test = test, test.args = test.args,
                                        seasonal.test = seasonal.test, seasonal.test.args = seasonal.test.args,
                                        allowdrift = allowdrift, allowmean = allowmean,
                                        lambda = lambda, biasadj = biasadj,
                                        !!!arima_args
                                        ))

    # auto.arima() stores its call with `y = outcome`, the name of the local
    # series. Drop it, so a stored call that is evaluated again never reads
    # an object named `outcome` from the caller's workspace.
    fit_arima$call$y <- NULL

    # With a Box-Cox lambda, fit_arima$residuals are on the transformed scale
    # while fitted values and forecasts are on the data scale. XGBoost must
    # learn data-scale errors, because its predictions are added to those.
    # auto.arima() drops missing values at the start of the series.
    arima_fitted    <- pad_front(fit_arima$fitted, length(outcome))
    arima_residuals <- as.numeric(outcome) - arima_fitted

    # xgboost
    if (!is.null(xreg_tbl)) {
        fit_xgboost <- xgboost_impl(
            x = xreg_tbl,
            y = arima_residuals,
            max_depth = max_depth,
            nrounds = nrounds,
            eta  = eta,
            colsample_bytree = colsample_bytree,
            colsample_bynode = colsample_bynode,
            min_child_weight = min_child_weight,
            gamma = gamma,
            subsample = subsample,
            validation = validation,
            early_stop = early_stop,
            weights = weights,
            ...
        )
        xgboost_fitted    <- xgboost_predict(fit_xgboost, newdata = xreg_tbl)
    } else {
        fit_xgboost       <- NULL
        xgboost_fitted    <- rep(0, length(arima_residuals))
    }

    # RETURN A NEW FCFLOW BRIDGE

    # Class - Add a class for the model
    class <- "auto_arima_xgboost_fit_impl"

    # Models - Insert model_1 and model_2 into a list
    models <- list(
        model_1 = fit_arima,
        model_2 = fit_xgboost
    )

    # Data - Start with index tbl and add .actual, .fitted, and .residuals columns
    data <- index_tbl %>%
        dplyr::mutate(
            .actual    =  .env$y,
            .fitted    =  .env$arima_fitted + .env$xgboost_fitted,
            .residuals = .actual - .fitted
        )

    # Extras - Pass on transformation recipe
    extras <- list(
        xreg_recipe = xreg_recipe
    )

    # Model Description - Gets printed to describe the high-level model structure
    desc <- paste0(get_arima_description(fit_arima),
                   ifelse(is.null(fit_xgboost), "", " w/ XGBoost Errors"))

    # Create new model
    new_fc_bridge(
        class  = class,
        models = models,
        data   = restore_row_order(data, row_order),
        extras = extras,
        desc   = desc
    )
}

#' @export
print.auto_arima_xgboost_fit_impl <- function(x, ...) {

    if (!is.null(x$desc)) cat(paste0(x$desc,"\n"))
    cat("---\n")
    cat("Model 1: Auto ARIMA\n")
    print(x$models$model_1)
    cat("\n---\n")
    cat("Model 2: XGBoost Errors\n\n")
    print_xgboost_call(x$models$model_2)
    invisible(x)
}


# The `weights` engine argument for training rows that were sorted by date.
# With another length it is unclear which row a weight belongs to.
reorder_weights <- function(weights, row_order, call = rlang::caller_env()) {
    if (is.null(weights)) return(NULL)
    if (length(weights) != length(row_order)) {
        cli::cli_abort(
            "{.arg weights} must have one value per training row ({length(row_order)}), not {length(weights)}.",
            call = call
        )
    }
    weights[row_order]
}

# ARIMA OPTIONS ----

# The arguments of forecast::auto.arima() that auto_arima_xgboost_fit_impl()
# names in its call
auto_arima_call_args <- c(
    "max.order", "d", "D", "start.p", "start.q", "start.P", "start.Q",
    "stationary", "seasonal", "ic", "stepwise", "nmodels", "trace", "approximation",
    "method", "truncate", "test", "test.args", "seasonal.test", "seasonal.test.args",
    "allowdrift", "allowmean", "lambda", "biasadj"
)

# The `arima_args` engine argument: a named list of arguments for `fn`,
# without the ones the engine sets itself (`reserved`)
check_arima_args <- function(arima_args, reserved, fn, call = rlang::caller_env()) {

    if (is.null(arima_args)) return(list())

    nms <- names(arima_args)
    named <- is.list(arima_args) &&
        (length(arima_args) == 0 || (!is.null(nms) && all(!is.na(nms) & nzchar(nms))))
    if (!named) {
        cli::cli_abort(
            "{.arg arima_args} must be a named list of arguments for {.fn {fn}}.",
            call = call
        )
    }

    bad <- intersect(nms, reserved)
    if (length(bad) > 0) {
        cli::cli_abort(
            c(
                "{.arg arima_args} cannot set {.arg {bad}}.",
                i = paste(
                    "The engine passes the series, the regressors go to XGBoost, and the",
                    "model specification sets the orders."
                )
            ),
            call = call
        )
    }

    arima_args
}


# The call of the XGBoost model of a boosted fit, or "None" when the fit had
# no regressors and so no XGBoost model
print_xgboost_call <- function(model) {
    if (is.null(model)) {
        cat("None (no external regressors)\n")
        return(invisible(NULL))
    }
    # xgboost before 2.0 keeps the call in the booster list, later versions
    # in an attribute
    xgb_call <- if (is.list(model)) model[["call", exact = TRUE]] else NULL
    print(xgb_call %||% attr(model, "call"))
    invisible(NULL)
}


# FIT BRIDGE - STANDARD ARIMA ----

#' Fit an ARIMA model with XGBoost errors
#'
#' @inheritParams forecast::Arima
#' @inheritParams parsnip::xgb_train
#' @param x A data frame of predictors: a date or date-time column and any regressors,
#'  which go to XGBoost
#' @param y A numeric vector of values to fit
#' @param period The seasonal period: `"auto"`, a number of rows, or a
#'  time-based phrase such as `"2 weeks"`.
#' @param p The order of the non-seasonal auto-regressive (AR) terms.
#' @param d The order of non-seasonal differencing.
#' @param q The order of the non-seasonal moving average (MA) terms.
#' @param P The order of the seasonal auto-regressive (SAR) terms.
#' @param D The order of seasonal differencing.
#' @param Q The order of the seasonal moving average (SMA) terms.
#' @param max_depth The maximum depth of each tree.
#' @param nrounds The number of boosting iterations.
#' @param eta The learning rate, between 0 and 1.
#' @param colsample_bytree The number of columns sampled for each tree, or a
#'  proportion with `counts = FALSE`. `NULL` uses all columns.
#' @param min_child_weight The minimum sum of instance weights a child node
#'  needs for a split.
#' @param gamma The minimum loss reduction needed to split a leaf node.
#' @param subsample The proportion of rows sampled for each iteration.
#' @param validation The proportion of rows, at least 0 and below 1, held out at
#'  random to assess performance for early stopping.
#' @param early_stop `NULL`, or the number of iterations without improvement
#'  before training stops (at least 2). Performance comes from the validation
#'  set, or from the training set when `validation` is 0.
#' @param arima_args A named list of other arguments for `forecast::Arima()`.
#'  They take precedence over the arguments above of the same name.
#' @param weights `NULL`, or a numeric vector with one XGBoost case weight per row of
#'  `x`, in the order of the rows of `x`.
#' @param ... Additional arguments passed to `xgboost::xgb.train()`
#'
#' @return An object of class `arima_xgboost_fit_impl`, made with [new_fc_bridge()].
#'
#' @keywords internal
#' @export
#' @importFrom stats frequency
arima_xgboost_fit_impl <- function(x, y, period = "auto",
                                   p = 0, d = 0, q = 0,
                                   P = 0, D = 0, Q = 0,
                                   include.mean = TRUE,
                                   include.drift = FALSE,
                                   include.constant = NULL,
                                   lambda = model$lambda,
                                   biasadj = FALSE,
                                   method = c("CSS-ML", "ML", "CSS"),
                                   model = NULL,
                                   arima_args = list(),

                                   # xgboost params
                                   # xgboost params
                                   max_depth = 6,
                                   nrounds = 15,
                                   eta  = 0.3,
                                   colsample_bytree = NULL,
                                   colsample_bynode = NULL,
                                   min_child_weight = 1,
                                   gamma = 0,
                                   subsample = 1,
                                   validation = 0,
                                   early_stop = NULL,
                                   weights = NULL,
                                   ...) {

    # The engine takes the rows as consecutive periods
    row_order <- training_date_order(x)
    if (!is.null(row_order)) {
        x <- x[row_order, , drop = FALSE]
        y <- y[row_order]
        weights <- reorder_weights(weights, row_order)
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
    xreg_tbl    <- juice_xreg_recipe(xreg_recipe, format = "tbl")
    xreg_recipe <- drop_recipe_training_data(xreg_recipe)

    # FIT
    outcome <- stats::ts(outcome, frequency = period)

    # auto.arima
    if (!is.null(method)) {
        method <- match.arg(method)
    }

    engine_args <- list(
        order = c(p, d, q),
        seasonal = c(P, D, Q),
        include.mean = include.mean,
        include.drift = include.drift,
        lambda = lambda,
        biasadj = biasadj,
        method = method,
        model = model
    )

    if (!is.null(include.constant)) {
        engine_args$include.constant <- include.constant
    }

    # Options for Arima() replace the engine's values of the same name
    user_args <- check_arima_args(
        arima_args,
        reserved = c("y", "x", "xreg", "order", "seasonal"),
        fn       = "forecast::Arima"
    )
    engine_args[names(user_args)] <- user_args

    # Call Arima by name with the series as the symbol `outcome`. Arima()
    # stores its call and the deparsed series name: do.call() with the
    # function and the series would store the function itself in the call
    # and every observation in the series name, which print() shows.
    fit_arima <- eval(rlang::call2("Arima", quote(outcome), !!!engine_args, .ns = "forecast"))

    # The stored call then refers to the local `outcome`. Put the training
    # series (fit_arima$x, before any Box-Cox transform) in its place, so
    # update() on the extracted model refits on the training series and
    # never reads an object named `outcome` from the caller's workspace.
    fit_arima$call$y <- fit_arima$x

    # With a Box-Cox lambda, fit_arima$residuals are on the transformed scale
    # while fitted values and forecasts are on the data scale. XGBoost must
    # learn data-scale errors, because its predictions are added to those.
    arima_fitted    <- as.numeric(fit_arima$fitted)
    arima_residuals <- as.numeric(outcome) - arima_fitted

    # xgboost
    if (!is.null(xreg_tbl)) {
        fit_xgboost <- xgboost_impl(
            x = xreg_tbl,
            y = arima_residuals,
            max_depth = max_depth,
            nrounds = nrounds,
            eta  = eta,
            colsample_bytree = colsample_bytree,
            colsample_bynode = colsample_bynode,
            min_child_weight = min_child_weight,
            gamma = gamma,
            subsample = subsample,
            validation = validation,
            early_stop = early_stop,
            weights = weights,
            ...
        )
        xgboost_fitted    <- xgboost_predict(fit_xgboost, newdata = xreg_tbl)
    } else {
        fit_xgboost       <- NULL
        xgboost_fitted    <- rep(0, length(arima_residuals))
    }

    # RETURN A NEW FCFLOW BRIDGE

    # Class - Add a class for the model
    class <- "arima_xgboost_fit_impl"

    # Models - Insert model_1 and model_2 into a list
    models <- list(
        model_1 = fit_arima,
        model_2 = fit_xgboost
    )

    # Data - Start with index tbl and add .actual, .fitted, and .residuals columns
    data <- index_tbl %>%
        dplyr::mutate(
            .actual    =  .env$y,
            .fitted    =  .env$arima_fitted + .env$xgboost_fitted,
            .residuals = .actual - .fitted
        )

    # Extras - Pass on transformation recipe
    extras <- list(
        xreg_recipe = xreg_recipe
    )

    # Model Description - Gets printed to describe the high-level model structure
    desc <- paste0(get_arima_description(fit_arima),
                   ifelse(is.null(fit_xgboost), "", " w/ XGBoost Errors"))

    # Create new model
    new_fc_bridge(
        class  = class,
        models = models,
        data   = restore_row_order(data, row_order),
        extras = extras,
        desc   = desc
    )

}

#' @export
print.arima_xgboost_fit_impl <- function(x, ...) {

    if (!is.null(x$desc)) cat(paste0(x$desc,"\n"))
    cat("---\n")
    cat("Model 1: Standard ARIMA\n")
    print(x$models$model_1)
    cat("\n---\n")
    cat("Model 2: XGBoost Errors\n\n")
    print_xgboost_call(x$models$model_2)
    invisible(x)
}

# PREDICT BRIDGE ----

#' @export
predict.auto_arima_xgboost_fit_impl <- function(object, new_data, ...) {
    arima_xgboost_predict_impl(object, new_data, ...)
}

#' @export
predict.arima_xgboost_fit_impl <- function(object, new_data, ...) {
    arima_xgboost_predict_impl(object, new_data, ...)
}



#' Predict from a boosted ARIMA model
#'
#' @inheritParams parsnip::predict.model_fit
#' @param ... Additional arguments passed to the `predict()` method of the XGBoost model
#'
#' @return A numeric vector with one prediction per row of `new_data`.
#'
#' @keywords internal
#' @export
arima_xgboost_predict_impl <- function(object, new_data, ...) {

    if (nrow(new_data) == 0) return(numeric())

    # PREPARE INPUTS
    arima_model   <- object$models$model_1
    xgboost_model <- object$models$model_2
    idx_train     <- object$data %>% timetk::tk_index()
    xreg_recipe   <- object$extras$xreg_recipe
    h_horizon     <- nrow(new_data)

    # XREG
    xreg_tbl    <- bake_xreg_recipe(xreg_recipe, new_data, format = "tbl")

    # PREDICTIONS

    # arima
    preds_arima <- as.numeric(forecast::forecast(arima_model, h = h_horizon)$mean)

    # xgboost
    if (!is.null(xreg_tbl)) {
        preds_xgboost <- xgboost_predict(xgboost_model, newdata = xreg_tbl, ...)
    } else {
        preds_xgboost <- rep(0, h_horizon)
    }

    # Return predictions as numeric vector
    preds <- preds_arima + preds_xgboost

    return(preds)

}
