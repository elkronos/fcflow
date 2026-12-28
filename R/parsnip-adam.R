#' General interface for ADAM regression models
#'
#' `adam_reg()` creates a _specification_ of an ADAM model, which combines ETS and
#'  ARIMA components. Its engines require the `smooth` package.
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
#' @param ets_model The type of ETS model, `"ZXZ"` by default. The first letter is the error
#'  ("A" or "M"), the next one or two the trend ("N", "A", "Ad", "M" or "Md"), and the
#'  last the seasonality ("N", "A" or "M"). For the letters that select components, such
#'  as "Z" and "X", see [ets_model()].
#' @param use_constant `TRUE` to include a constant. Meant for the ARIMA part of the
#'  model, but also works for ETS.
#' @param regressors_treatment How to use the regressors: "use" (default) keeps them all,
#'  "select" selects by information criterion, and "adapt" gives them
#'  time-varying parameters.
#' @param outliers_treatment How to treat outliers: "ignore" (default), "use" to add a dummy
#'  variable for each outlier found at the level `outliers_ci`, or "select" to keep
#'  the dummies that reduce the information criterion.
#' @param outliers_ci The confidence level for detecting outliers. The default is 0.99.
#' @param probability_model The model for the probability of occurrence (`occurrence` in
#'  smooth): "none" (default), "fixed" for a constant probability, "general" for the Beta
#'  model with two parameters, "odds-ratio" (b = 1), "inverse-odds-ratio" (a = 1),
#'  "direct" for the TSB-like update with a + b = 1 (Teunter et al., 2011), or "auto"
#'  to select one.
#' @param distribution The density function of the error term, with its leading "d", for
#'  example "dnorm". The "auto_adam" engine accepts several and selects among them; the
#'  "adam" engine uses the first.
#' @param loss The loss function to optimize. The default is "likelihood". See [loss()].
#' @param information_criteria The information criterion for selecting or combining models:
#'  "AICc" (default), "AIC", "BIC" or "BICc".
#' @param select_order `TRUE` selects the ARIMA orders, with the order arguments as maximums.
#'  `FALSE` fixes them. If you do not set it, "auto_adam" selects the orders when you
#'  set none of them and fixes them otherwise, and "adam" fixes them.
#'
#' @return A parsnip model specification of class `adam_reg`.
#'
#' @details
#' Choose an engine with `set_engine()`. Without it, the engine is "adam":
#'
#'  - "auto_adam": [smooth::auto.adam()] selects the ARIMA orders
#'  - "adam": [smooth::adam()] fits the orders you give
#'
#' Set other arguments of these functions with `set_engine()`. It does not take the ones
#' that `adam_reg()` sets: for `model`, use `ets_model`.
#' To change the arguments of an existing specification, use `update()`.
#'
#' __auto_adam__
#'
#' The engine uses [smooth::auto.adam()].
#'
#' Function parameters:
#' ```{r echo = FALSE, eval = rlang::is_installed("smooth")}
#' str(smooth::auto.adam)
#' ```
#' fcflow passes the ARIMA orders to `smooth::auto.adam()` as
#' `orders = list(ar, i, ma, select)`.
#'
#' Parameter notes:
#' - ARIMA orders: If you set none, `smooth::auto.adam()` selects them up to its own
#'  maximums (`ar = c(3, 3)`, `i = c(2, 1)`, `ma = c(3, 3)` in current versions). If you
#'  set any, fcflow fixes the orders and uses 0 for the rest.
#' - `select_order`: `TRUE` selects the orders even if you set some. Those become
#'  maximums, and the rest use the maximums of `smooth::auto.adam()`. `FALSE` fixes
#'  the orders, so the model has no ARIMA terms if you set none.
#' - `distribution`: The default, `"default"`, gives the normal distribution
#'  for additive errors and, in current versions of smooth, the gamma distribution for
#'  multiplicative errors.
#' - `use_constant`: While the engine selects orders, it chooses the constant and ignores
#'  this argument with a warning. To use it, set the orders or `select_order = FALSE`.
#'  - `xreg`: Comes from the predictors in `fit()`. Do not set it yourself.
#'
#' `smooth::auto.adam()` repeats the model search for each distribution, so fcflow
#' passes one by default. To search all the distributions that `smooth::auto.adam()`
#' uses on its own, which takes several times as long, leave the orders unset and use
#' `adam_reg(distribution = c("dnorm", "dlaplace", "ds", "dgnorm", "dlnorm", "dinvgauss", "dgamma"))`.
#'
#' __adam__
#'
#' The engine uses [smooth::adam()].
#'
#' Function parameters:
#' ```{r echo = FALSE, eval = rlang::is_installed("smooth")}
#' str(smooth::adam)
#' ```
#'
#' fcflow passes the ARIMA orders to `smooth::adam()` as
#' `orders = list(ar, i, ma, select)`. Orders that you do not set are 0, or, with
#' `select_order = TRUE`, the maximums of `smooth::auto.adam()`.
#'
#' Parameter notes:
#'  - `xreg`: Comes from the predictors in `fit()`. Do not set it yourself.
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
#' ADAM needs a whole number, so fcflow rounds the period.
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
#' The engine leaves out training rows with a missing regressor, with a warning. Their
#' fitted values are `NA`. Rows between other rows still count as periods. When a
#' regressor is missing at the same position of every season, such as each weekend, the
#' outcome of these rows still sets the season. `fit()` with a formula drops the rows,
#' and with them the periods.
#'
#' smooth finds its states and parameters by name. A regressor that has one of those
#' names, such as `trend`, `level` or `seasonal`, gets the prefix `xreg_` in the fitted
#' smooth model. Your data and the `formula` engine argument keep the original name.
#'
#' @seealso [parsnip::fit.model_spec()], [parsnip::set_engine()]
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
#' # Split data 80/20
#' splits <- initial_time_split(m750, prop = 0.8)
#'
#' # Automatic ADAM
#'
#' # Model spec
#' model_spec <- adam_reg() %>%
#'     set_engine("auto_adam")
#'
#' # Fit
#' model_fit <- model_spec %>%
#'     fit(log(value) ~ date, data = training(splits))
#' model_fit
#'
#' # ADAM with fixed orders
#'
#' # Model spec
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
#' # Fit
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
        engine   = "adam"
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
    x <- parsnip::translate.default(pin_spec_args(x), engine, ...)

    x
}


# FIT - ADAM -----

#' Low-level ADAM fit function
#'
#' @param x A data frame of predictors, including a date or date-time column.
#' @param y A numeric vector of values to fit.
#' @param period The seasonal period: `"auto"`, a number of rows, or a
#'  time-based phrase such as `"2 weeks"`.
#' @param p The order of the non-seasonal auto-regressive (AR) terms ("p").
#' @param d The order of non-seasonal differencing ("d").
#' @param q The order of the non-seasonal moving average (MA) terms ("q").
#' @param P The order of the seasonal auto-regressive (SAR) terms ("P").
#' @param D The order of seasonal differencing ("D").
#' @param Q The order of the seasonal moving average (SMA) terms ("Q").
#' @param model The type of ETS model.
#' @param constant `TRUE` to include a constant.
#' @param regressors How to use the regressors: "use", "select" or "adapt".
#' @param outliers How to treat outliers: "ignore", "use" or "select".
#' @param level The confidence level for detecting outliers.
#' @param occurrence The model for the probability of occurrence.
#' @param distribution The density function of the error term.
#' @param loss The loss function to optimize.
#' @param ic The information criterion for selecting or combining models.
#' @param select_order `TRUE` to select the ARIMA orders. The orders are then maximums,
#'  and orders that you do not set use the maximums of `smooth::auto.adam()`.
#' @param ... Additional arguments passed to `smooth::adam()`.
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
    check_no_holdout(args)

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

    training    <- smooth_training_data(predictor, y, format = "tbl")
    xreg_tbl    <- training$xregs
    xreg_recipe <- training$xreg_recipe
    xreg_names  <- safe_smooth_names(colnames(xreg_tbl), outliers = args[["outliers"]])
    args[["formula"]] <- rename_formula_vars(args[["formula"]], colnames(xreg_tbl), xreg_names)
    xreg_tbl    <- set_xreg_names(xreg_tbl, xreg_names)

    # Combine Xregs and data
    args[["data"]] <- dplyr::bind_cols(
        tibble::tibble(..y = fill_missing_outcome(training, xreg_tbl, args)),
        xreg_tbl,
        # The default repair cuts a name such as "x...1"
        .name_repair = "minimal"
    ) %>%
        as.data.frame()

    warn_adam_season_dropped(args)

    fit_call <- parsnip::make_call(fun  = "adam",
                                   ns   = "smooth",
                                   args = args)

    fit_adam <- explain_missing_regressors(rlang::eval_tidy(fit_call), training)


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
            smooth_model_data(fit_adam, y, training)
        ), row_order),

        # Preprocessing Recipe (prepped) - Used in predict method
        extras = list(
            xreg_recipe = xreg_recipe,
            xreg_names  = xreg_names
        ),

        # Description - Convert ADAM model parameters to short description
        desc = "ADAM Model"
    )

}

# smooth has no way to leave out a missing regressor: it stops, returns a model of
# missing values, or takes the first value of the regressor. So the series starts at
# the first row with all regressors, and a later row with a missing regressor
# becomes a period with a missing outcome. The later periods then keep their place
# in the season. smooth needs a value for its missing regressors: these are
# interpolated.
#
# A column can be constant in the rows with all regressors, such as the dummy column of
# a factor level that only occurs in the others. Then nothing tells its effect.
#
# Returns the outcome and the regressors for smooth, the `known` outcome with the
# values that the regressors made missing, the `rows` of the training data that they
# come from, whether each row of the training data is `complete`, the `columns` with
# missing regressors, and the numbers of the regressors with `no_effect` in the
# complete rows.
smooth_training_data <- function(predictor, outcome, format, call = rlang::caller_env()) {

    xreg_recipe <- engine_xreg_recipe(predictor)
    xregs       <- juice_xreg_recipe(xreg_recipe, format = format)
    complete    <- if (is.null(xregs)) rep(TRUE, length(outcome)) else stats::complete.cases(xregs)
    known       <- as.numeric(outcome)
    rows        <- seq_along(outcome)
    columns     <- character()
    no_effect   <- integer()

    if (!all(complete)) {
        columns <- names(predictor)[vapply(predictor, function(x) {
            anyNA(x) && !timetk::is_date_class(x) && length(unique(x[!is.na(x)])) > 1
        }, logical(1))]
        if (!any(complete & !is.na(outcome))) {
            cli::cli_abort(c(
                "Every row of the training data has a missing value.",
                x = "Regressors with missing values: {.var {columns}}.",
                i = "Remove these regressors or impute their missing values."
            ), call = call)
        }
        no_effect <- which(apply(xregs[complete, , drop = FALSE], 2, function(x) {
            length(unique(x)) == 1
        }))
        cli::cli_warn(c(
            "The model leaves out {sum(!complete)} row{?s} with missing regressors: {.var {columns}}.",
            "!" = if (length(no_effect) > 0) {
                "The other rows do not show the effect of {.var {colnames(xregs)[no_effect]}}."
            },
            i = "Impute the missing values to use these rows."
        ), class = "fc_missing_regressors")

        outcome[!complete] <- NA
        rows    <- seq(which(complete)[1], length(outcome))
        outcome <- outcome[rows]
        known   <- known[rows]
        xregs   <- interpolate_columns(xregs[rows, , drop = FALSE])
    }

    list(
        outcome     = outcome,
        known       = known,
        xregs       = xregs,
        xreg_recipe = drop_recipe_training_data(xreg_recipe),
        rows        = rows,
        complete    = complete,
        columns     = columns,
        no_effect   = no_effect
    )
}

# A logical column repeats the value before. It stays logical, because smooth names its
# coefficient by the type.
interpolate_columns <- function(data) {
    interpolate <- function(x) {
        if (!anyNA(x)) return(x)
        method <- if (is.logical(x)) "constant" else "linear"
        filled <- stats::approx(
            which(!is.na(x)), x[!is.na(x)], xout = seq_along(x), method = method, rule = 2
        )$y
        if (is.logical(x)) as.logical(filled) else filled
    }
    data[] <- if (is.matrix(data)) apply(data, 2, interpolate) else lapply(data, interpolate)
    data
}

# smooth can still fail when few or distant rows are left. Its errors do not say why.
explain_missing_regressors <- function(expr, training, call = rlang::caller_env()) {
    force(call)
    if (all(training$complete)) return(expr)
    tryCatch(expr, error = function(e) {
        cli::cli_abort(c(
            "smooth could not fit the model without the rows with missing regressors: {.var {training$columns}}.",
            i = "Remove these regressors or impute their missing values."
        ), parent = e, call = call)
    })
}

# The outcome for the fit. A missing outcome of a row without its regressors is
# replaced by the value that an ETS model with all regressors predicts for it from the
# rows before. Such a value has almost no error, so it hardly changes the states and
# the parameters. smooth can also leave out a missing outcome itself, but then it
# often selects a worse model, and it stops while it selects ARIMA orders,
# regressors or outliers. So these selections get such a value for every missing
# outcome. Other fits leave it to smooth.
#
# A model for the occurrence of demand reads a missing outcome as a period without
# demand. This is right for an outcome that is not known. A known one is only missing
# here because of its regressors: without demand it stays zero, and with demand it is
# replaced by the predicted size of the demand, from the other periods with demand.
#
# A regressor can be missing at the same position of every season, such as a price
# without a value at weekends. Then only the known outcome tells the level of that
# position. The predicted values there are moved by the median difference to the known
# ones, which an outlier hardly changes. This is checked for each
# season: without the weekends, a month still has a value for each of its days, but the
# week has not. A model for the occurrence of demand takes the known outcome itself.
fill_missing_outcome <- function(training, xregs, args) {

    outcome <- training$outcome
    selects <- selects_adam_orders(args) || identical(args[["outliers"]], "select") ||
        (!is.null(xregs) && identical(args[["regressors"]], "select"))
    lags    <- args[["lags"]] %||% unique(c(1, stats::frequency(outcome)))
    # smooth drops a season that is longer than the series
    lags    <- sort(unique(c(1, lags[lags <= length(outcome)])))

    # One column for each season
    positions <- outer(seq_along(outcome), lags, `%%`)
    uncovered <- apply(positions, 2, function(position) {
        !position %in% position[!is.na(outcome)] & !is.na(training$known)
    })

    has_occurrence <- !identical(args[["occurrence"]] %||% "none", "none")
    if (has_occurrence) {
        keeps          <- rowSums(uncovered) > 0 | training$known %in% 0
        outcome[keeps] <- training$known[keeps]
    }

    # The periods whose demand is known, but not their regressors
    has_demand <- has_occurrence & is.na(outcome) & !is.na(training$known)
    fills      <- if (selects || (!all(training$complete) && !has_occurrence)) is.na(outcome) else has_demand
    if (!any(fills)) return(outcome)

    observed <- as.numeric(outcome)
    if (any(has_demand)) observed[observed %in% 0] <- NA
    data <- data.frame(..y = observed)
    if (!is.null(xregs)) {
        # Constant, so that these columns have no effect on the predicted values
        xregs[, training$no_effect] <- 0
        data <- cbind(data, xregs)
    }
    args_fill <- list(
        data  = data,
        model = "XXX",
        lags  = lags
    )
    if (!is.null(args[["formula"]])) {
        args_fill$formula        <- args[["formula"]]
        names(args_fill$data)[1] <- all.vars(args[["formula"]])[1]
    }
    fill_call <- parsnip::make_call(fun = "adam", ns = "smooth", args = args_fill)
    model     <- tryCatch(
        explain_missing_regressors(fit_shorter_seasons(fill_call), training),
        # Too few periods with demand for a model of its size
        error = function(e) if (any(has_demand)) NULL else stop(e)
    )
    if (is.null(model)) {
        outcome[fills] <- training$known[fills]
        return(outcome)
    }

    # smooth has no fitted value there, but the states are those before the
    # period, moved on by one step. The new level includes the trend.
    states    <- utils::tail(as.matrix(model$states), length(outcome))
    effects   <- as.matrix(model$measurement) * states
    predicted <- unname(rowSums(effects[, colnames(states) != "trend", drop = FALSE]))

    for (i in seq_along(lags)) {
        offset    <- stats::ave(
            training$known - predicted, positions[, i],
            FUN = function(x) stats::median(x, na.rm = TRUE)
        )
        predicted <- ifelse(uncovered[, i], predicted + offset, predicted)
    }

    # Some models need a positive outcome
    known  <- if (any(has_demand)) training$known[!training$known %in% 0] else training$known
    lowest <- min(known, na.rm = TRUE)
    if (lowest > 0) predicted <- pmax(predicted, lowest)

    outcome[fills] <- predicted[fills]
    outcome
}

# smooth can stop when a series with missing outcomes has less than two of its longest
# season. Then the shorter seasons have to do.
fit_shorter_seasons <- function(fit_call) {
    lags <- fit_call$lags
    tryCatch(rlang::eval_tidy(fit_call), error = function(e) {
        if (length(lags) < 2) stop(e)
        fit_call$lags <- lags[-length(lags)]
        fit_shorter_seasons(fit_call)
    })
}

# The .actual, .fitted and .residuals columns for all rows of the training data
smooth_model_data <- function(model, outcome, training) {
    fitted <- residuals <- rep(NA_real_, length(outcome))
    fitted[training$rows]    <- smooth_fitted_values(model, training$outcome)
    residuals[training$rows] <- as.numeric(model$residuals)

    # A row without its regressors has no estimate, and a filled outcome no error
    is_missing <- is.na(training$outcome)
    is_filled  <- is_missing & !is.na(as.numeric(greybox::actuals(model)))
    fitted[training$rows[is_filled]]     <- NA_real_
    fitted[!training$complete]           <- NA_real_
    residuals[training$rows[is_missing]] <- NA_real_

    tibble::tibble(.actual = as.numeric(outcome), .fitted = fitted, .residuals = residuals)
}

# smooth fits a missing outcome as a period without demand, with a fitted value of
# 0. That is not an estimate. A model for the occurrence of demand has fitted
# values there, which stay.
smooth_fitted_values <- function(model, outcome) {
    fitted <- as.numeric(model$fitted)
    fitted[is.na(outcome) & fitted %in% 0] <- NA_real_
    fitted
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

# smooth keeps its states, its parameters and the regressors in objects that it
# reads by name. A regressor named "trend" then overwrites the trend of the ETS
# part, and the fit is a different model without a message. Give such regressors
# the prefix "xreg_". With outliers = "use" or "select" smooth also adds columns
# named outlier1, outlier2, and so on. smooth also makes valid R names, and silently
# drops a regressor whose name is then equal to another one ("a-" and "a+").
smooth_reserved_names <- paste0(
    "^(level|trend|seasonal[0-9]*(_[0-9]+)?|ARIMAState[0-9]+|constant|drift|other|",
    "alpha|beta|gamma[0-9]*|phi|delta[0-9]+)$"
)

safe_smooth_names <- function(names, outliers = NULL, also = character()) {
    names    <- make.unique(make.names(names))
    reserved <- grepl(smooth_reserved_names, names) | names %in% also
    if (!identical(outliers %||% "ignore", "ignore")) {
        reserved <- reserved | grepl("^outlier[0-9]+", names)
    }
    # The other names stay as they are, also when one of them is "xreg_trend"
    n_kept <- sum(!reserved)
    unique <- make.unique(c(names[!reserved], paste0("xreg_", names[reserved], recycle0 = TRUE)))
    names[reserved] <- unique[seq_along(unique) > n_kept]
    names
}

# `names` is NULL for a model saved before fcflow renamed regressors
set_xreg_names <- function(xregs, names) {
    if (!is.null(xregs) && !is.null(names)) colnames(xregs) <- names
    xregs
}

# The `formula` engine argument refers to the names of the user's regressors
rename_formula_vars <- function(formula, from, to) {
    renamed <- from != to
    if (!rlang::is_formula(formula) || !any(renamed)) return(formula)
    new <- lapply(to[renamed], as.name)
    names(new) <- from[renamed]
    renamed_formula <- do.call(substitute, list(formula, new))
    stats::as.formula(renamed_formula, env = rlang::f_env(formula))
}

# The mean forecast of an ADAM model with regressors, for the adam, auto_adam and
# smooth_es engines. smooth drops the rows of `newdata` with a missing regressor,
# such as the dummy of a new factor level, or the first rows of a lag in the `formula`
# engine argument. It does so for a regressor without a coefficient as well, such as a
# collinear one or an offset. This moves all later rows up by one and fills the end with
# training regressors. So smooth always gets the evaluated terms, one row for each
# period, and not the data that the formula reads. The future regressors do not change
# the states: the terms of an incomplete row can be zero, and its forecast is NA.
forecast_adam_xreg <- function(model, h, newdata, ...) {

    terms <- adam_terms(model, newdata)
    if (!is.null(terms)) newdata <- terms

    complete <- if (is.null(terms)) rep(TRUE, h) else stats::complete.cases(terms)
    if (!all(complete)) {
        rlang::warn(paste0(
            "Forecasts are NA for ", sum(!complete), " of ", h, " rows, because regressors of the model are missing."
        ), class = "fc_missing_regressors")
        if (!any(complete)) return(rep(NA_real_, h))
        newdata[!complete, ] <- 0
    }

    preds <- as.vector(greybox::forecast(model, h = h, newdata = newdata, ...)$mean)
    preds[!complete] <- NA_real_
    preds
}

# A matrix with the evaluated regressors of the model for each row of `newdata`, named
# as in the model, and missing where they are. A missing value in a regressor that the
# model left out is fine. A combined model has a formula in each of its models. NULL
# when there are no regressors, or when the formula fails without a missing value.
adam_terms <- function(model, newdata) {
    models <- if (is.list(model[["models", exact = TRUE]])) model$models else list(model)
    terms  <- lapply(models, adam_model_terms, newdata = newdata)
    if (any(vapply(terms, is.null, logical(1)))) return(NULL)
    terms <- do.call(cbind, terms)
    if (ncol(terms) > 0) terms
}

adam_model_terms <- function(model, newdata) {

    regressors <- names(model$initial$xreg)
    # smooth reads a matrix with these columns as it is
    if (is.matrix(newdata) && all(regressors %in% colnames(newdata))) {
        return(newdata[, regressors, drop = FALSE])
    }

    data        <- as.data.frame(newdata)
    names(data) <- make.names(names(data))
    # smooth adds this one itself
    if (!"trend" %in% names(data)) data$trend <- stats::nobs(model) + seq_len(nrow(data))

    formula <- tryCatch(stats::formula(model), error = function(e) ..y ~ .)
    formula[[2]] <- NULL
    # As in smooth, which has a column for each level of a factor
    evaluate <- function(data) tryCatch({
        frame     <- suppressWarnings(stats::model.frame(formula, data = data, na.action = stats::na.pass))
        is_factor <- vapply(frame, is.factor, logical(1))
        contrasts <- if (any(is_factor)) lapply(frame[is_factor], stats::contrasts, contrasts = FALSE)
        terms     <- stats::model.matrix(stats::terms(frame), frame, contrasts.arg = contrasts)
        colnames(terms) <- make.names(colnames(terms), unique = TRUE)
        terms[, make.names(regressors, unique = TRUE), drop = FALSE]
    }, error = function(e) NULL)

    terms <- evaluate(data)
    if (!is.null(terms)) return(terms)

    # Some functions, such as the lag greybox::B(), stop on a missing value. The rows
    # after it can depend on it, and so do rows before it that change with the value in
    # its place, as in a lead. B() also fills the first rows of a lag with the average
    # of all values. These rows change much less and keep their forecast.
    used    <- intersect(all.vars(formula), names(data))
    if (length(used) == 0) used <- names(data)
    has_all <- stats::complete.cases(data[used])
    if (all(has_all)) return(NULL)
    terms   <- evaluate(fill_missing_values(data, 0))
    other   <- evaluate(fill_missing_values(data, 1))
    if (is.null(terms) || is.null(other)) {
        return(matrix(NA_real_, nrow(data), length(regressors), dimnames = list(NULL, regressors)))
    }
    change  <- abs(terms - other)
    depends <- apply(change > 0.5 * max(0, change, na.rm = TRUE), 1, any, na.rm = TRUE)
    terms[depends | cumsum(!has_all) > 0, ] <- NA
    terms
}

# The first value of the column plus `offset` for each missing one, or `offset`
fill_missing_values <- function(data, offset) {
    for (i in which(vapply(data, anyNA, logical(1)))) {
        x <- data[[i]]
        value <- c(x[!is.na(x)], 0)[1] + offset
        x[is.na(x)] <- if (is.logical(x)) value == 1 else value
        data[[i]] <- x
    }
    data
}

#' Bridge prediction function for ADAM models
#'
#' @inheritParams parsnip::predict.model_fit
#' @param ... Additional arguments passed to `greybox::forecast()`.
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
    xreg_tbl <- set_xreg_names(xreg_tbl, object$extras$xreg_names)
    xreg_tbl <- add_outlier_columns(xreg_tbl, model, h_horizon)

    # PREDICTIONS
    if (!is.null(xreg_tbl)) {
        preds_forecast <- forecast_adam_xreg(model, h = h_horizon, newdata = xreg_tbl, ...)
    } else {
        preds_forecast <- greybox::forecast(model, h = h_horizon, ...)$mean %>% as.vector()
    }

    # Return predictions as numeric vector
    #preds <- tibble::as_tibble(preds_forecast)

    return(preds_forecast)

}





# FIT - AUTO ADAM -----

#' Low-level AUTO ADAM fit function
#'
#' @param x A data frame of predictors, including a date or date-time column.
#' @param y A numeric vector of values to fit.
#' @param period The seasonal period: `"auto"`, a number of rows, or a
#'  time-based phrase such as `"2 weeks"`.
#' @param p The order of the non-seasonal auto-regressive (AR) terms ("p").
#' @param d The order of non-seasonal differencing ("d").
#' @param q The order of the non-seasonal moving average (MA) terms ("q").
#' @param P The order of the seasonal auto-regressive (SAR) terms ("P").
#' @param D The order of seasonal differencing ("D").
#' @param Q The order of the seasonal moving average (SMA) terms ("Q").
#' @param model The type of ETS model.
#' @param constant `TRUE` to include a constant. `NULL` (default) leaves the choice to
#'  smooth. Ignored with a warning while the function selects orders.
#' @param regressors How to use the regressors: "use", "select" or "adapt".
#' @param outliers How to treat outliers: "ignore", "use" or "select".
#' @param level The confidence level for detecting outliers.
#' @param occurrence The model for the probability of occurrence.
#' @param distribution One or more density functions for the error term. `"default"`
#'  (default) fits one model with smooth's default distribution for the error type. With
#'  several, `smooth::auto.adam()` selects among them.
#' @param loss The loss function to optimize.
#' @param ic The information criterion for selecting or combining models.
#' @param select_order `TRUE` selects the ARIMA orders: the orders you set are maximums,
#'  and the rest use the maximums of `smooth::auto.adam()`. `FALSE` fixes the orders and
#'  uses 0 for the rest. `NULL` (default) selects the orders if you set none of `p`, `d`,
#'  `q`, `P`, `D` and `Q`, and fixes them otherwise.
#' @param ... Additional arguments passed to `smooth::auto.adam()`.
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
    check_no_holdout(args)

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
    training    <- smooth_training_data(predictor, y, format = "tbl")
    xreg_tbl    <- training$xregs
    xreg_recipe <- training$xreg_recipe
    xreg_names  <- safe_smooth_names(colnames(xreg_tbl), outliers = args[["outliers"]])
    args[["formula"]] <- rename_formula_vars(args[["formula"]], colnames(xreg_tbl), xreg_names)
    xreg_tbl    <- set_xreg_names(xreg_tbl, xreg_names)

    args[["data"]] <- dplyr::bind_cols(
        tibble::tibble(..y = fill_missing_outcome(training, xreg_tbl, args)),
        xreg_tbl,
        # The default repair cuts a name such as "x...1"
        .name_repair = "minimal"
    ) %>%
        as.data.frame()

    warn_adam_season_dropped(args)

    if (!selecting && has_only_regular_orders(args)) {
        # auto.adam() drops the seasonal lag when the seasonal ARIMA orders are
        # 0, and with it the season of the ETS part. With fixed orders it only
        # compares the distributions, which adam() can do one at a time.
        fit_adam <- explain_missing_regressors(fit_adam_distributions(args), training)
    } else {
        fit_call <- parsnip::make_call(fun  = "auto.adam",
                                       ns   = "smooth",
                                       args = args)

        fit_adam <- explain_missing_regressors(rlang::eval_tidy(fit_call), training)
    }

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
            smooth_model_data(fit_adam, y, training)
        ), row_order),

        # Preprocessing Recipe (prepped) - Used in predict method
        extras = list(
            xreg_recipe = xreg_recipe,
            xreg_names  = xreg_names
        ),

        # Description - Convert ADAM model parameters to short description
        desc = "AUTO ADAM Model"
    )

}

# ORDERS AND SEASON ----

# smooth keeps the last rows out of the fit with holdout = TRUE. The fitted
# values then have fewer rows than the training data.
check_no_holdout <- function(args, call = rlang::caller_env()) {
    if (isTRUE(args[["holdout"]])) {
        cli::cli_abort(c(
            "{.code holdout = TRUE} is not supported.",
            i = "Split the data before the fit, and measure the accuracy with {.fn fc_calibrate}."
        ), call = call)
    }
}

# The ARIMA orders of `args` for the lag of 1 and for the seasonal lags. smooth
# takes the orders as a list, or as c(p, d, q) for the lag of 1.
split_adam_orders <- function(args) {
    orders <- args[["orders"]]
    if (is.list(orders)) {
        parts <- unname(orders[intersect(c("ar", "i", "ma"), names(orders))])
        return(list(
            regular  = unlist(lapply(parts, function(x) x[1])),
            seasonal = unlist(lapply(parts, function(x) x[-1]))
        ))
    }
    list(regular = orders, seasonal = NULL)
}

# TRUE for orders that make smooth drop the seasonal lags, and with them the
# season of the ETS part: some for the lag of 1, and none for the seasonal ones.
# It does so in auto.adam(), which adam() also calls to select orders or to
# find outliers.
has_only_regular_orders <- function(args) {
    lags <- args[["lags"]]
    if (!is.numeric(lags) || max(lags) <= 1) return(FALSE)
    orders <- split_adam_orders(args)
    is.numeric(orders$regular) && any(orders$regular != 0) && all(orders$seasonal == 0)
}

selects_adam_orders <- function(args) {
    is.list(args[["orders"]]) && isTRUE(args[["orders"]][["select"]])
}

# Warns when the model loses its season. It matters only for a model that can
# have one: "MAN" has none.
warn_adam_season_dropped <- function(args) {

    treats_outliers <- !identical(args[["outliers"]], "ignore")
    model           <- args[["model"]]
    dropped <- (selects_adam_orders(args) || treats_outliers) && has_only_regular_orders(args) &&
        is.character(model) && any(!grepl("N$", model))
    if (!dropped) return(invisible(NULL))

    rlang::warn(c(
        "The model has no season, also not in its ETS part.",
        "x" = paste0(
            "smooth drops the seasonal period when it ",
            if (selects_adam_orders(args)) "selects ARIMA orders" else "looks for outliers",
            " with seasonal orders of 0."
        ),
        "i" = paste0(
            "Allow a seasonal order, such as `seasonal_ar = 1`, or use ",
            if (selects_adam_orders(args)) "`select_order = FALSE`" else "`outliers_treatment = \"ignore\"`", "."
        )
    ), class = "fc_adam_season_dropped")
}

# smooth::adam() for each distribution in `args`, and the fit with the lowest
# information criterion
fit_adam_distributions <- function(args) {

    # As auto.adam() does: these need positive values
    positive_only <- c("dlnorm", "dinvgauss", "dgamma")
    outcome       <- args[["data"]][[1]]
    if (identical(args[["occurrence"]], "none") && any(outcome <= 0, na.rm = TRUE)) {
        invalid <- intersect(args[["distribution"]], positive_only)
        if (length(invalid) > 0) {
            args[["distribution"]] <- setdiff(args[["distribution"]], invalid)
            text <- paste0("The outcome has values of 0 or less, which {.val {invalid}} cannot fit.")
            if (length(args[["distribution"]]) == 0) cli::cli_abort(text)
            cli::cli_warn(text)
        }
    }

    criterion <- switch(
        args[["ic"]], AIC = stats::AIC, BIC = stats::BIC, BICc = greybox::BICc, greybox::AICc
    )
    args[["parallel"]] <- NULL
    best       <- NULL
    best_score <- Inf
    failed     <- character()
    for (distribution in args[["distribution"]]) {
        args_one <- utils::modifyList(args, list(distribution = distribution))
        # adam() cannot fit some models that auto.adam() fits without the season
        fit <- tryCatch(
            rlang::eval_tidy(parsnip::make_call(fun = "adam", ns = "smooth", args = args_one)),
            error = function(e) {
                failed[distribution] <<- conditionMessage(e)
                NULL
            }
        )
        if (is.null(fit)) next
        score <- if (inherits(fit, "adamCombined")) combined_adam_ic(fit) else criterion(fit)
        if (!is.finite(score)) score <- Inf
        if (is.null(best) || score < best_score) {
            best       <- fit
            best_score <- score
        }
    }
    if (is.null(best)) {
        best <- rlang::eval_tidy(parsnip::make_call(fun = "auto.adam", ns = "smooth", args = args))
        rlang::warn(c(
            "The model has no season, also not in its ETS part.",
            "x" = "smooth could not fit these ARIMA orders together with a season.",
            "i" = "Set `ets_model`, or allow a seasonal order, such as `seasonal_ar = 1`."
        ), class = "fc_adam_season_dropped")
    } else if (length(failed) > 0) {
        rlang::warn(c(
            paste0("Left out distributions that could not be fitted: ", paste(names(failed), collapse = ", "), "."),
            stats::setNames(unique(unname(failed)), rep("x", length(unique(failed))))
        ), class = "fc_adam_distribution_failed")
    }
    best
}

# A combined model ("CCC") has no likelihood, and so no information criterion
# of its own. As auto.adam() does, use the weighted mean of its models.
combined_adam_ic <- function(fit) {
    finite <- is.finite(fit$ICs)
    sum(fit$ICs[finite] * fit$ICw[finite])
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
#' @param ... Additional arguments passed to `greybox::forecast()`.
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
    xreg_tbl <- set_xreg_names(xreg_tbl, object$extras$xreg_names)
    xreg_tbl <- add_outlier_columns(xreg_tbl, model, h_horizon)

    # PREDICTIONS
    if (!is.null(xreg_tbl)) {
        preds_forecast <- forecast_adam_xreg(model, h = h_horizon, newdata = xreg_tbl, ...)
    } else {
        preds_forecast <- greybox::forecast(model, h = h_horizon, ...)$mean %>% as.vector()
    }

    # Return predictions as numeric vector
    #preds <- tibble::as_tibble(preds_forecast)

    return(preds_forecast)

}


