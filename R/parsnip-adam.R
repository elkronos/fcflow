#' General Interface for ADAM Regression Models
#'
#' `adam_reg()` is a way to generate a _specification_ of an ADAM model
#'  before fitting and allows the model to be created using
#'  different packages. Currently the only package is `smooth`.
#'
#' @param mode A single character string for the type of model.
#'  The only possible value for this model is "regression".
#' @param seasonal_period A seasonal frequency. Uses "auto" by default.
#'  A character phrase of "auto" or time-based phrase of "2 weeks"
#'  can be used if a date or date-time variable is provided.
#'  See Fit Details below.
#' @param non_seasonal_ar The order of the non-seasonal auto-regressive (AR) terms. Often denoted "p" in pdq-notation.
#' @param non_seasonal_differences The order of integration for non-seasonal differencing. Often denoted "d" in pdq-notation.
#' @param non_seasonal_ma The order of the non-seasonal moving average (MA) terms. Often denoted "q" in pdq-notation.
#' @param seasonal_ar The order of the seasonal auto-regressive (SAR) terms. Often denoted "P" in PDQ-notation.
#' @param seasonal_differences The order of integration for seasonal differencing. Often denoted "D" in PDQ-notation.
#' @param seasonal_ma The order of the seasonal moving average (SMA) terms. Often denoted "Q" in PDQ-notation.
#' @param ets_model The type of ETS model. The first letter stands for the type of the error term ("A" or "M"),
#' the second (and sometimes the third as well) is for the trend ("N", "A", "Ad", "M" or "Md"), and the last one is
#' for the type of seasonality ("N", "A" or "M").
#' @param use_constant Logical, determining, whether the constant is needed in the model or not. This is mainly needed for
#' ARIMA part of the model, but can be used for ETS as well.
#' @param regressors_treatment 	The variable defines what to do with the provided explanatory variables: "use" means that all
#' of the data should be used, while "select" means that a selection using ic should be done, "adapt" will trigger the
#' mechanism of time varying parameters for the explanatory variables.
#' @param outliers_treatment Defines what to do with outliers: "ignore", so just returning the model, "use" to detect outliers based
#' on specified level and include dummies for them in the model, or detect and "select" those of them that reduce ic value.
#' @param outliers_ci What confidence level to use for detection of outliers. Default is 99%.
#' @param probability_model The type of model used in probability estimation. Can be "none" - none, "fixed" - constant
#' probability, "general" - the general Beta model with two parameters, "odds-ratio" - the Odds-ratio model with b=1 in
#' Beta distribution, "inverse-odds-ratio" - the model with a=1 in Beta distribution, "direct" - the TSB-like
#' (Teunter et al., 2011) probability update mechanism a+b=1, "auto" - the automatically selected type of occurrence model.
#' @param distribution what density function to assume for the error term. The full name of the distribution should be
#' provided, starting with the letter "d" - "density". The "auto_adam" engine accepts several and selects among them.
#' @param loss The type of Loss Function used in optimization.
#' @param information_criteria The information criterion to use in the model selection / combination procedure.
#' @param select_order If `TRUE`, then the function will select the most appropriate order. The values list(ar=...,i=...,ma=...)
#' specify the maximum orders to check in this case. When this is not set, the "auto_adam" engine selects orders
#' if no ARIMA order is set and fixes the orders otherwise; the "adam" engine selects them only when this is `TRUE`.
#'
#'
#'
#' @details
#' The data given to the function are not saved and are only used
#'  to determine the _mode_ of the model. For `adam_reg()`, the
#'  mode will always be "regression".
#'
#' The model can be created using the `fit()` function using the
#'  following _engines_:
#'
#'  - "auto_adam" - Connects to [smooth::auto.adam()]
#'  - "adam" - Connects to [smooth::adam()]
#'
#' __Main Arguments__
#'
#' The main arguments (tuning parameters) for the model are:
#'
#'  - `seasonal_period`: The periodic nature of the seasonality. Uses "auto" by default.
#'  - `non_seasonal_ar`: The order of the non-seasonal auto-regressive (AR) terms.
#'  - `non_seasonal_differences`: The order of integration for non-seasonal differencing.
#'  - `non_seasonal_ma`: The order of the non-seasonal moving average (MA) terms.
#'  - `seasonal_ar`: The order of the seasonal auto-regressive (SAR) terms.
#'  - `seasonal_differences`: The order of integration for seasonal differencing.
#'  - `seasonal_ma`: The order of the seasonal moving average (SMA) terms.
#'  - `ets_model`: The type of ETS model.
#'  - `use_constant`: Logical, determining, whether the constant is needed in the model or not.
#'  - `regressors_treatment`: The variable defines what to do with the provided explanatory variables.
#'  - `outliers_treatment`: Defines what to do with outliers.
#'  - `probability_model`: The type of model used in probability estimation.
#'  - `distribution`: what density function to assume for the error term.
#'  - `loss`: The type of Loss Function used in optimization.
#'  - `information_criteria`: The information criterion to use in the model selection / combination procedure.
#'
#' These arguments are converted to their specific names at the
#'  time that the model is fit.
#'
#' Other options and argument can be
#'  set using `set_engine()` (See Engine Details below).
#'
#'  If parameters need to be modified, `update()` can be used
#'  in lieu of recreating the object from scratch.
#'
#'
#' __auto_adam__
#'
#' The engine uses [smooth::auto.adam()].
#'
#' Function Parameters:
#' ```{r echo = FALSE, eval = rlang::is_installed("smooth")}
#' str(smooth::auto.adam)
#' ```
#' The nonseasonal ARIMA orders (p, d, q) and seasonal ARIMA orders
#' (P, D, Q) are provided to `smooth::auto.adam()` as
#' `orders = list(ar, i, ma, select)` via `adam_reg()` parameters.
#' Other options and argument can be set using `set_engine()`.
#'
#' Parameter Notes:
#' - ARIMA orders - When no order is set, `smooth::auto.adam()` selects the
#'  orders up to its own maximums (`ar = c(3, 3)`, `i = c(2, 1)`,
#'  `ma = c(3, 3)` in current versions). When any order is set, the orders
#'  are fixed, and orders that are not set are 0.
#' - `select_order` - `TRUE` selects the orders even when some are set: the
#'  orders that are set become maximums, and orders that are not set use the
#'  maximums of `smooth::auto.adam()`. `FALSE` fixes the orders, so with no
#'  order set the model has no ARIMA terms.
#' - `distribution` - Defaults to `"default"`, which `smooth` resolves to the
#'  normal distribution for additive errors and, in current versions, the gamma
#'  distribution for multiplicative errors. A vector of distributions is passed on in full,
#'  and `smooth::auto.adam()` selects among them.
#' - `use_constant` - Ignored, with a warning, while orders are selected,
#'  because `smooth::auto.adam()` chooses the constant itself. Set the
#'  orders or `select_order = FALSE` to use it.
#' - `xreg` - This is supplied via the parsnip / fcflow `fit()` interface
#'  (so don't provide this manually). See Fit Details (below).
#'
#' The default fit uses one distribution because `smooth::auto.adam()`
#' repeats the model search for each distribution. To search all the
#' distributions that `smooth::auto.adam()` uses on its own, pass them and
#' leave the orders unset, for example
#' `adam_reg(distribution = c("dnorm", "dlaplace", "ds", "dgnorm", "dlnorm", "dinvgauss", "dgamma"))`.
#' This full search takes several times as long as the default fit.
#'
#' __adam__
#'
#' The engine uses [smooth::adam()].
#'
#' Function Parameters:
#' ```{r echo = FALSE, eval = rlang::is_installed("smooth")}
#' str(smooth::adam)
#' ```
#'
#' The nonseasonal ARIMA terms (`orders`) and seasonal ARIMA terms (`orders`)
#' are provided to [smooth::adam()] via `adam_reg()` parameters.
#' Other options and argument can be set using `set_engine()`.
#'
#' Parameter Notes:
#' - `xreg` - This is supplied via the parsnip / fcflow `fit()` interface
#'  (so don't provide this manually). See Fit Details (below).
#'
#'
#' @section Fit Details:
#'
#' __Date and Date-Time Variable__
#'
#' It's a requirement to have a date or date-time variable as a predictor.
#' The `fit()` interface accepts date and date-time features and handles them internally.
#'
#' - `fit(y ~ date)`
#'
#' _Seasonal Period Specification_
#'
#' The period can be non-seasonal (`seasonal_period = 1 or "none"`) or
#' yearly seasonal (e.g. For monthly time stamps, `seasonal_period = 12`, `seasonal_period = "12 months"`, or `seasonal_period = "yearly"`).
#' There are 3 ways to specify:
#'
#' 1. `seasonal_period = "auto"`: A seasonal period is selected based on the periodicity of the data (e.g. 12 if monthly)
#' 2. `seasonal_period = 12`: A numeric frequency. For example, 12 is common for monthly data
#' 3. `seasonal_period = "1 year"`: A time-based phrase. For example, "1 year" would convert to 12 for monthly data.
#'
#'
#' __Univariate (No xregs, Exogenous Regressors):__
#'
#' For univariate analysis, you must include a date or date-time feature. Simply use:
#'
#'  - Formula Interface (recommended): `fit(y ~ date)` will ignore xreg's.
#'
#' __Multivariate (xregs, Exogenous Regressors)__
#'
#'  The `xreg` parameter is populated using the `fit()` function:
#'
#'  - Only `factor`, `ordered factor`, and `numeric` data will be used as xregs.
#'  - Date and Date-time variables are not used as xregs
#'  - `character` data should be converted to factor.
#'
#'  _Xreg Example:_ Suppose you have 3 features:
#'
#'  1. `y` (target)
#'  2. `date` (time stamp),
#'  3. `month.lbl` (labeled month as a ordered factor).
#'
#'  The `month.lbl` is an exogenous regressor that can be passed to the `arima_reg()` using
#'  `fit()`:
#'
#'  - `fit(y ~ date + month.lbl)` will pass `month.lbl` on as an exogenous regressor.
#'
#'  Note that date or date-time class values are excluded from `xreg`.
#'
#' @seealso `fit.model_spec()`, `set_engine()`
#'
#' @examplesIf rlang::is_installed("smooth")
#'
#' \donttest{
#' library(dplyr)
#' library(parsnip)
#' library(rsample)
#' library(timetk)
#' library(smooth)
#'
#' # Data
#' m750 <- m4_monthly %>% filter(id == "M750")
#' m750
#'
#' # Split Data 80/20
#' splits <- initial_time_split(m750, prop = 0.8)
#'
#' # ---- AUTO ADAM ----
#'
#' # Model Spec
#' model_spec <- adam_reg() %>%
#'     set_engine("auto_adam")
#'
#' # Fit Spec
#' model_fit <- model_spec %>%
#'     fit(log(value) ~ date, data = training(splits))
#' model_fit
#'
#'
#' # ---- STANDARD ADAM ----
#'
#' # Model Spec
#' model_spec <- adam_reg(
#'         seasonal_period          = 12,
#'         non_seasonal_ar          = 3,
#'         non_seasonal_differences = 1,
#'         non_seasonal_ma          = 3,
#'         seasonal_ar              = 1,
#'         seasonal_differences     = 0,
#'         seasonal_ma              = 1
#'     ) %>%
#'     set_engine("adam")
#'
#' # Fit Spec
#' model_fit <- model_spec %>%
#'     fit(log(value) ~ date, data = training(splits))
#' model_fit
#' }
#'
#' @export
adam_reg <- function(mode = "regression", ets_model = NULL,
                     non_seasonal_ar = NULL, non_seasonal_differences = NULL, non_seasonal_ma = NULL,
                     seasonal_ar = NULL, seasonal_differences = NULL, seasonal_ma = NULL, use_constant = NULL,
                     regressors_treatment = NULL, outliers_treatment = NULL, outliers_ci = NULL,
                     probability_model = NULL, distribution = NULL, loss = NULL, information_criteria = NULL,
                     seasonal_period = NULL, select_order = NULL) {

    args <- list(
        ets_model                 = rlang::enquo(ets_model),
        non_seasonal_ar           = rlang::enquo(non_seasonal_ar),
        non_seasonal_differences  = rlang::enquo(non_seasonal_differences),
        non_seasonal_ma           = rlang::enquo(non_seasonal_ma),
        seasonal_ar               = rlang::enquo(seasonal_ar),
        seasonal_differences      = rlang::enquo(seasonal_differences),
        seasonal_ma               = rlang::enquo(seasonal_ma),
        use_constant              = rlang::enquo(use_constant),
        regressors_treatment      = rlang::enquo(regressors_treatment),
        outliers_treatment        = rlang::enquo(outliers_treatment),
        outliers_ci               = rlang::enquo(outliers_ci),
        probability_model         = rlang::enquo(probability_model),
        distribution              = rlang::enquo(distribution),
        loss                      = rlang::enquo(loss),
        information_criteria      = rlang::enquo(information_criteria),
        seasonal_period           = rlang::enquo(seasonal_period),
        select_order              = rlang::enquo(select_order)
    )

    parsnip::new_model_spec(
        "adam_reg",
        args     = args,
        eng_args = NULL,
        mode     = mode,
        method   = NULL,
        engine   = NULL
    )

}

#' @export
print.adam_reg <- function(x, ...) {
    cat("ADAM Regression Model Specification (", x$mode, ")\n\n", sep = "")
    parsnip::model_printer(x, ...)

    if(!is.null(x$method$fit$args)) {
        cat("Model fit template:\n")
        print(parsnip::show_call(x))
    }

    invisible(x)
}

#' @export
#' @importFrom stats update
update.adam_reg <- function(object, parameters = NULL,
                             ets_model = NULL,
                             non_seasonal_ar = NULL, non_seasonal_differences = NULL, non_seasonal_ma = NULL,
                             seasonal_ar = NULL, seasonal_differences = NULL, seasonal_ma = NULL, use_constant = NULL,
                             regressors_treatment = NULL, outliers_treatment = NULL, outliers_ci = NULL,
                             probability_model = NULL, distribution = NULL, loss = NULL, information_criteria = NULL,
                             seasonal_period = NULL, select_order = NULL,
                             fresh = FALSE, ...) {

    eng_args <- parsnip::update_engine_parameters(object$eng_args, fresh, ...)

    if (!is.null(parameters)) {
        parameters <- parsnip::check_final_param(parameters)
    }

    args <- list(
        ets_model                 = rlang::enquo(ets_model),
        non_seasonal_ar           = rlang::enquo(non_seasonal_ar),
        non_seasonal_differences  = rlang::enquo(non_seasonal_differences),
        non_seasonal_ma           = rlang::enquo(non_seasonal_ma),
        seasonal_ar               = rlang::enquo(seasonal_ar),
        seasonal_differences      = rlang::enquo(seasonal_differences),
        seasonal_ma               = rlang::enquo(seasonal_ma),
        use_constant              = rlang::enquo(use_constant),
        regressors_treatment      = rlang::enquo(regressors_treatment),
        outliers_treatment        = rlang::enquo(outliers_treatment),
        outliers_ci               = rlang::enquo(outliers_ci),
        probability_model         = rlang::enquo(probability_model),
        distribution              = rlang::enquo(distribution),
        loss                      = rlang::enquo(loss),
        information_criteria      = rlang::enquo(information_criteria),
        seasonal_period           = rlang::enquo(seasonal_period),
        select_order              = rlang::enquo(select_order)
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
        "adam_reg",
        args     = object$args,
        eng_args = object$eng_args,
        mode     = object$mode,
        method   = NULL,
        engine   = object$engine
    )
}


#' @export
#' @importFrom parsnip translate
translate.adam_reg <- function(x, engine = x$engine, ...) {
    if (is.null(engine)) {
        message("Used `engine = 'adam'` for translation.")
        engine <- "adam"
    }
    x <- parsnip::translate.default(x, engine, ...)

    x
}


# FIT - ADAM -----

#' Low-Level ADAM function for translating fcflow to forecast
#'
#' @param x A data.frame of predictors
#' @param y A vector with outcome
#' @param period A seasonal frequency. Uses "auto" by default. A character phrase
#'  of "auto" or time-based phrase of "2 weeks" can be used if a date or date-time variable is provided.
#' @param p The order of the non-seasonal auto-regressive (AR) terms. Often denoted "p" in pdq-notation.
#' @param d The order of integration for non-seasonal differencing. Often denoted "d" in pdq-notation.
#' @param q The order of the non-seasonal moving average (MA) terms. Often denoted "q" in pdq-notation.
#' @param P The order of the seasonal auto-regressive (SAR) terms. Often denoted "P" in PDQ-notation.
#' @param D The order of integration for seasonal differencing. Often denoted "D" in PDQ-notation.
#' @param Q The order of the seasonal moving average (SMA) terms. Often denoted "Q" in PDQ-notation.
#' @param model The type of ETS model.
#' @param constant 	Logical, determining, whether the constant is needed in the model or not.
#' @param regressors The variable defines what to do with the provided explanatory variables.
#' @param outliers Defines what to do with outliers.
#' @param level What confidence level to use for detection of outliers.
#' @param occurrence The type of model used in probability estimation.
#' @param distribution what density function to assume for the error term.
#' @param loss The type of Loss Function used in optimization.
#' @param ic The information criterion to use in the model selection / combination procedure.
#' @param select_order If TRUE, then the function will select the most appropriate order using a
#' mechanism similar to auto.msarima(), but implemented in auto.adam(). The orders are then the maximums
#' to check, and orders that are not set use the maximums of `auto.adam()`.
#' @param ... Additional arguments passed to `smooth::adam`
#'
#' @keywords internal
#' @export
adam_fit_impl <- function(x, y, period = "auto", p = 0, d = 0, q = 0, P = 0, D = 0, Q = 0,
                          model = "ZXZ", constant = FALSE,
                          regressors =  c("use", "select", "adapt"),
                          outliers = c("ignore", "use", "select"), level = 0.99,
                          occurrence = c("none", "auto", "fixed", "general", "odds-ratio",
                                         "inverse-odds-ratio", "direct"),
                          distribution = c("default", "dnorm", "dlaplace", "ds", "dgnorm",
                                           "dlnorm", "dinvgauss", "dgamma"),
                          loss = c("likelihood", "MSE", "MAE", "HAM", "LASSO", "RIDGE", "MSEh",
                                   "TMSE", "GTMSE", "MSCE"),
                          ic   = c("AICc", "AIC", "BIC", "BICc"),
                          select_order = FALSE,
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

    args <- list(...)

    if (!any(names(args) == "orders")){
        # smooth reads the orders as maximums while it selects, so orders of
        # zero would leave nothing to select from
        if (isTRUE(select_order)) {
            max_orders <- auto_adam_default_orders()
            if (missing(p)) p <- max_orders$ar[1]
            if (missing(d)) d <- max_orders$i[1]
            if (missing(q)) q <- max_orders$ma[1]
            if (missing(P)) P <- max_orders$ar[2]
            if (missing(D)) D <- max_orders$i[2]
            if (missing(Q)) Q <- max_orders$ma[2]
        }
        args[["orders"]] <- list(ar = c(p, P), i = c(d, D), ma = c(q, Q), select = select_order)
    }

    if (!any(names(args) == "model")){
        args[["model"]] <- model
    }

    if (!any(names(args) == "constant")){
        args[["constant"]] <- constant
    }

    if (!any(names(args) == "regressors")){
        args[["regressors"]] <- regressors[1]
    }

    if (!any(names(args) == "outliers")){
        args[["outliers"]] <- outliers[1]
    }

    if (!any(names(args) == "level")){
        args[["level"]] <- level
    }

    if (!any(names(args) == "occurrence")){
        args[["occurrence"]] <- occurrence[1]
    }

    if (!any(names(args) == "distribution")){
        args[["distribution"]] <- distribution[1]
    }

    if (!any(names(args) == "loss")){
        args[["loss"]] <- loss[1]
    }

    if (!any(names(args) == "ic")){
        args[["ic"]] <- ic[1]
    }


    # INDEX & PERIOD
    # Determine Period, Index Col, and Index
    index_tbl <- parse_index_from_data(predictor)
    period    <- parse_period_from_index(index_tbl, period)
    idx_col   <- names(index_tbl)
    idx       <- timetk::tk_index(index_tbl)
    warn_skipped_periods(idx, period)

    # smooth defaults to lags = frequency(data), which is 1 for the data.frame
    # passed below, so the seasonal period and seasonal orders were ignored.
    # smooth needs whole-number lags; timetk can return 51.5 or 52.18 for weekly data.
    if (!any(names(args) == "lags")) {
        period_lag <- round(period)
        args[["lags"]] <- if (period_lag > 1) c(1, period_lag) else 1
    }

    # # XREGS
    # # Clean names, get xreg recipe, process predictors

    xreg_recipe <- create_xreg_recipe(predictor, prepare = TRUE)
    xreg_tbl    <- juice_xreg_recipe(xreg_recipe, format = "tbl")
    xreg_recipe <- drop_recipe_training_data(xreg_recipe)

    # Combine Xregs and data
    args[["data"]] <- dplyr::bind_cols(
        tibble::tibble(..y = y),
        xreg_tbl
    ) %>%
        as.data.frame()

    fit_call <- parsnip::make_call(fun  = "adam",
                                   ns   = "smooth",
                                   args = args)

    fit_adam <- rlang::eval_tidy(fit_call)


    # RETURN
    new_fc_bridge(
        class = "Adam_fit_impl",

        # Models
        models = list(
            model_1 = fit_adam
        ),

        # Data - Date column (matches original), .actual, .fitted, and .residuals columns
        data = restore_row_order(tibble::tibble(
            !! idx_col  := idx,
            .actual      =  as.numeric(fit_adam$data[,1]),
            .fitted      =  as.numeric(fit_adam$fitted),
            .residuals   =  as.numeric(fit_adam$residuals)
        ), row_order),

        # Preprocessing Recipe (prepped) - Used in predict method
        extras = list(
            xreg_recipe = xreg_recipe
        ),

        # Description - Convert ADAM model parameters to short description
        desc = "ADAM Model"
    )

}

#' @export
print.Adam_fit_impl <- function(x, ...) {
    print(x$models$model_1)
    invisible(x)
}


# PREDICT ----

#' @export
predict.Adam_fit_impl <- function(object, new_data, ...) {
    Adam_predict_impl(object, new_data, ...)
}

# smooth 4.5 and later keep a C++ object (adamCpp) in an ADAM fit and
# forecast with it. Its pointer does not survive saveRDS() and readRDS(), so
# a reloaded fit could not forecast. Rebuild the object from the fitted
# model: smooth::adam() with a fitted model as `model` reuses its parameters
# without estimating them again. Fits from older smooth versions have no
# such object and are returned as they are.
#
# A combined model has such an object in each of its models, and a model with
# an occurrence part has one there ("general" has two, in modelA and modelB).
# An occurrence part keeps only the outcome, so it takes `data`, with the
# regressors, from the model it belongs to.
refresh_adam_cpp <- function(model, data = NULL) {

    if (!is.list(model)) return(model)

    if (is.list(model[["models", exact = TRUE]])) {
        model$models[] <- lapply(model$models, refresh_adam_cpp)
    }
    for (part in c("occurrence", "modelA", "modelB")) {
        if (is.list(model[[part, exact = TRUE]])) {
            model[[part]] <- refresh_adam_cpp(model[[part]], data = data %||% model[["data", exact = TRUE]])
        }
    }

    if (!is_stale_adam_cpp(model[["adamCpp", exact = TRUE]]) || is.null(model[["data", exact = TRUE]])) {
        return(model)
    }

    if (inherits(model, "om")) {
        model$adamCpp <- smooth::om(data %||% model$data, model = model)$adamCpp
        return(model)
    }

    # The object depends on the components of the model, not on its occurrence
    # part or loss. The multistep losses would need the horizon of the fit.
    bare            <- model
    bare$occurrence <- NULL
    one_step        <- c("likelihood", "MSE", "MAE", "HAM", "LASSO", "RIDGE", "custom")
    if (is.character(bare$loss) && !bare$loss[1] %in% one_step) bare$loss <- "MSE"
    model$adamCpp <- smooth::adam(bare$data, model = bare)$adamCpp
    model
}

is_stale_adam_cpp <- function(cpp) {
    if (is.null(cpp) || !isS4(cpp)) return(FALSE)
    pointer <- tryCatch(get(".pointer", envir = cpp@.xData), error = function(e) NULL)
    inherits(pointer, "externalptr") && identical(pointer, methods::new("externalptr"))
}

# With outliers = "use" or "select", smooth adds one dummy regressor for each
# outlier (outlier1, outlier2, ...). Without them in newdata, its forecast
# takes the last training rows, so an outlier near the end returns in the
# forecast. No future row is a training outlier: the dummies are zero.
add_outlier_columns <- function(newdata, model, h) {

    # With regressors and outliers = "use" the formula is `y ~ .`
    model_vars <- tryCatch(all.vars(stats::formula(model))[-1], error = function(e) character())
    model_vars <- union(model_vars, colnames(model$data)[-1])
    is_dummy   <- grepl("^outlier[0-9]+(Lead[0-9]*|Lag[0-9]*)?$", model_vars)
    missing    <- setdiff(model_vars[is_dummy], colnames(newdata))
    if (length(missing) == 0) return(newdata)

    zeros <- matrix(0, nrow = h, ncol = length(missing), dimnames = list(NULL, missing))
    if (is.null(newdata))   return(as.data.frame(zeros))
    if (is.matrix(newdata)) return(cbind(newdata, zeros))
    tibble::as_tibble(cbind(as.data.frame(newdata), zeros))
}

#' Bridge prediction function for ADAM models
#'
#' @inheritParams parsnip::predict.model_fit
#' @param ... Additional arguments passed to `smooth::adam()`
#'
#' @keywords internal
#' @export
Adam_predict_impl <- function(object, new_data, ...) {

    if (nrow(new_data) == 0) return(numeric())

    # PREPARE INPUTS
    model       <- refresh_adam_cpp(object$models$model_1)
    xreg_recipe <- object$extras$xreg_recipe
    h_horizon   <- nrow(new_data)

    # XREG
    xreg_tbl <- bake_xreg_recipe(xreg_recipe, new_data, format = "tbl")
    xreg_tbl <- add_outlier_columns(xreg_tbl, model, h_horizon)

    # PREDICTIONS
    if (!is.null(xreg_tbl)) {
        preds_forecast <- greybox::forecast(model, h = h_horizon, newdata = xreg_tbl, ...)$mean %>% as.vector()
    } else {
        preds_forecast <- greybox::forecast(model, h = h_horizon, ...)$mean %>% as.vector()
    }

    # Return predictions as numeric vector
    #preds <- tibble::as_tibble(preds_forecast)

    return(preds_forecast)

}





# FIT - AUTO ADAM -----

#' Low-Level ADAM function for translating fcflow to forecast
#'
#' @param x A data.frame of predictors
#' @param y A vector with outcome
#' @param period A seasonal frequency. Uses "auto" by default. A character phrase
#'  of "auto" or time-based phrase of "2 weeks" can be used if a date or date-time variable is provided.
#' @param p The order of the non-seasonal auto-regressive (AR) terms. Often denoted "p" in pdq-notation.
#' @param d The order of integration for non-seasonal differencing. Often denoted "d" in pdq-notation.
#' @param q The order of the non-seasonal moving average (MA) terms. Often denoted "q" in pdq-notation.
#' @param P The order of the seasonal auto-regressive (SAR) terms. Often denoted "P" in PDQ-notation.
#' @param D The order of integration for seasonal differencing. Often denoted "D" in PDQ-notation.
#' @param Q The order of the seasonal moving average (SMA) terms. Often denoted "Q" in PDQ-notation.
#' @param model The type of ETS model.
#' @param constant 	Logical, determining, whether the constant is needed in the model or not.
#'  `NULL` (default) leaves the choice to smooth. Ignored, with a warning, while orders are selected.
#' @param regressors The variable defines what to do with the provided explanatory variables.
#' @param outliers Defines what to do with outliers.
#' @param level What confidence level to use for detection of outliers.
#' @param occurrence The type of model used in probability estimation.
#' @param distribution One or more density functions to consider for the error term.
#'  `"default"` (default) fits one model with smooth's default distribution for the error type.
#'  Several distributions make `auto.adam()` select among them.
#' @param loss The type of Loss Function used in optimization.
#' @param ic The information criterion to use in the model selection / combination procedure.
#' @param select_order If TRUE, then the function will select the most appropriate order using
#' a mechanism similar to auto.msarima(), but implemented in auto.adam(). The values list(ar=...,i=...,ma=...)
#' specify the maximum orders to check in this case, and orders that are not set use the
#' maximums of `auto.adam()`. If FALSE, the orders are fixed and orders that are not set are 0.
#' `NULL` (default) selects the orders when none of `p`, `d`, `q`, `P`, `D` and `Q` is set,
#' and fixes them otherwise.
#' @param ... Additional arguments passed to `smooth::auto.adam`
#'
#' @keywords internal
#' @export
auto_adam_fit_impl <- function(
      x, y, period = "auto",
      p = NULL, d = NULL, q = NULL, P = NULL, D = NULL, Q = NULL,
      model = "ZXZ",
      constant = NULL,
      regressors =  c("use", "select", "adapt"),
      outliers = c("ignore", "use", "select"), level = 0.99,
      occurrence = c("none", "auto", "fixed", "general", "odds-ratio",
                     "inverse-odds-ratio", "direct"),
      distribution = "default",
      loss = c("likelihood", "MSE", "MAE", "HAM", "LASSO", "RIDGE", "MSEh",
               "TMSE", "GTMSE", "MSCE"),
      ic   = c("AICc", "AIC", "BIC", "BICc"),
      select_order = NULL,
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

    args <- list(...)

    # With no order set, auto.adam() selects the orders up to its own
    # maximums. Orders the user sets are fixed, and unset ones are 0, unless
    # select_order = TRUE makes them maximums (unset ones then take
    # auto.adam()'s maximums). select_order = FALSE always fixes the orders.
    if (!any(names(args) == "orders")){
        orders_set <- !all(vapply(list(p, d, q, P, D, Q), is.null, logical(1)))
        if (is.null(select_order)) select_order <- !orders_set
        if (isTRUE(select_order)) {
            max_orders <- auto_adam_default_orders()
        } else {
            max_orders <- list(ar = c(0, 0), i = c(0, 0), ma = c(0, 0))
        }
        args[["orders"]] <- list(
            ar     = c(p %||% max_orders$ar[1], P %||% max_orders$ar[2]),
            i      = c(d %||% max_orders$i[1],  D %||% max_orders$i[2]),
            ma     = c(q %||% max_orders$ma[1], Q %||% max_orders$ma[2]),
            select = select_order
        )
    }

    if (!any(names(args) == "model")){
        args[["model"]] <- model
    }

    # While selecting orders, auto.adam() also chooses the constant and
    # errors if one is passed on
    selecting <- is.list(args[["orders"]]) && isTRUE(args[["orders"]][["select"]])
    if (selecting && !is.null(constant %||% args[["constant"]])) {
        cli::cli_warn(c(
            "{.arg use_constant} is ignored by the auto_adam engine while it selects orders.",
            i = "{.fn smooth::auto.adam} chooses the constant itself. Set the ARIMA orders or {.code select_order = FALSE} to fix the orders and use it."
        ))
        args[["constant"]] <- NULL
    } else if (!any(names(args) == "constant") && !is.null(constant)) {
        args[["constant"]] <- constant
    }

    if (!any(names(args) == "regressors")){
        args[["regressors"]] <- regressors[1]
    }

    if (!any(names(args) == "outliers")){
        args[["outliers"]] <- outliers[1]
    }

    if (!any(names(args) == "level")){
        args[["level"]] <- level
    }

    if (!any(names(args) == "occurrence")){
        args[["occurrence"]] <- occurrence[1]
    }

    # One distribution unless the user passes several: auto.adam() repeats
    # the model search for each distribution, so its own default set of
    # seven takes several times as long. "default" lets smooth choose by
    # error type (dnorm for additive errors, dgamma for multiplicative ones).
    if (!any(names(args) == "distribution")){
        args[["distribution"]] <- distribution %||% "default"
    }

    if (!any(names(args) == "loss")){
        args[["loss"]] <- loss[1]
    }

    if (!any(names(args) == "ic")){
        args[["ic"]] <- ic[1]
    }


    # INDEX & PERIOD
    # Determine Period, Index Col, and Index
    index_tbl <- parse_index_from_data(predictor)
    period    <- parse_period_from_index(index_tbl, period)
    idx_col   <- names(index_tbl)
    idx       <- timetk::tk_index(index_tbl)
    warn_skipped_periods(idx, period)

    # smooth defaults to lags = frequency(data), which is 1 for the data.frame
    # passed below, so the seasonal period and seasonal orders were ignored.
    # smooth needs whole-number lags; timetk can return 51.5 or 52.18 for weekly data.
    if (!any(names(args) == "lags")) {
        period_lag <- round(period)
        args[["lags"]] <- if (period_lag > 1) c(1, period_lag) else 1
    }

    # # XREGS
    # # Clean names, get xreg recipe, process predictors
    xreg_recipe <- create_xreg_recipe(predictor, prepare = TRUE)
    xreg_tbl    <- juice_xreg_recipe(xreg_recipe, format = "tbl")
    xreg_recipe <- drop_recipe_training_data(xreg_recipe)

    args[["data"]] <- dplyr::bind_cols(
        tibble::tibble(..y = y),
        xreg_tbl
    ) %>%
        as.data.frame()

    fit_call <- parsnip::make_call(fun  = "auto.adam",
                                   ns   = "smooth",
                                   args = args)

    fit_adam <- rlang::eval_tidy(fit_call)

    # RETURN
    new_fc_bridge(
        class = "Auto_adam_fit_impl",

        # Models
        models = list(
            model_1 = fit_adam
        ),

        # Data - Date column (matches original), .actual, .fitted, and .residuals columns
        data = restore_row_order(tibble::tibble(
            !! idx_col  := idx,
            .actual      =  as.numeric(fit_adam$data[,1]),
            .fitted      =  as.numeric(fit_adam$fitted),
            .residuals   =  as.numeric(fit_adam$residuals)
        ), row_order),

        # Preprocessing Recipe (prepped) - Used in predict method
        extras = list(
            xreg_recipe = xreg_recipe
        ),

        # Description - Convert ADAM model parameters to short description
        desc = "AUTO ADAM Model"
    )

}

# Maximum ARIMA orders that smooth::auto.adam() searches by default
auto_adam_default_orders <- function() {
    orders <- tryCatch(
        eval(formals(smooth::auto.adam)$orders),
        error = function(e) NULL
    )
    ok <- is.list(orders) && all(c("ar", "i", "ma") %in% names(orders))
    if (!ok) {
        orders <- list(ar = c(3, 3), i = c(2, 1), ma = c(3, 3))
    }
    orders[c("ar", "i", "ma")] <- lapply(orders[c("ar", "i", "ma")], rep_len, length.out = 2)
    orders
}

#' @export
print.Auto_adam_fit_impl <- function(x, ...) {
    print(x$models$model_1)
    invisible(x)
}


# PREDICT AUTO ADAM----

#' @export
predict.Auto_adam_fit_impl <- function(object, new_data, ...) {
    Auto_adam_predict_impl(object, new_data, ...)
}

#' Bridge prediction function for AUTO ADAM models
#'
#' @inheritParams parsnip::predict.model_fit
#' @param ... Additional arguments passed to `smooth::auto.adam()`
#'
#' @keywords internal
#' @export
Auto_adam_predict_impl <- function(object, new_data, ...) {

    if (nrow(new_data) == 0) return(numeric())

    # PREPARE INPUTS
    model       <- refresh_adam_cpp(object$models$model_1)
    xreg_recipe <- object$extras$xreg_recipe
    h_horizon   <- nrow(new_data)

    # XREG
    xreg_tbl <- bake_xreg_recipe(xreg_recipe, new_data, format = "tbl")
    xreg_tbl <- add_outlier_columns(xreg_tbl, model, h_horizon)

    # PREDICTIONS
    if (!is.null(xreg_tbl)) {
        preds_forecast <- greybox::forecast(model, h = h_horizon, newdata = xreg_tbl, ...)$mean %>% as.vector()
    } else {
        preds_forecast <- greybox::forecast(model, h = h_horizon, ...)$mean %>% as.vector()
    }

    # Return predictions as numeric vector
    #preds <- tibble::as_tibble(preds_forecast)

    return(preds_forecast)

}


