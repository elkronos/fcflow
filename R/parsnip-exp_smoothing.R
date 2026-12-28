# EXPONENTIAL SMOOTHING ----

#' Exponential smoothing models
#'
#' @description
#' `exp_smoothing()` specifies an exponential smoothing model: ETS, Croston's
#' method for intermittent demand, or the Theta method. The engines come from the
#' `forecast` and `smooth` packages.
#'
#' @param mode The model mode. The only value is "regression".
#' @param seasonal_period The seasonal period: `"auto"` (the default), a number of
#'  rows such as `12`, or a time-based phrase such as `"1 year"`.
#'  See Fit Details below.
#' @param error The form of the error term: "auto", "additive", or "multiplicative".
#'  A multiplicative error needs data above zero.
#' @param trend The form of the trend term: "auto", "additive", "multiplicative" or "none".
#'  The `smooth_es` engine also takes "additive_damped" and "multiplicative_damped".
#' @param season The form of the seasonal term: "auto", "additive", "multiplicative" or "none".
#' @param damping For the `ets` engine, whether to damp the trend: "auto", "damped", or "none".
#'  For the `smooth_es` engine, a number: the damping parameter "phi".
#' @param smooth_level The smoothing factor for the level, often called "alpha".
#' @param smooth_trend The smoothing factor for the trend, often called "beta".
#' @param smooth_seasonal The smoothing factor for the seasonal component, often called "gamma".
#'
#' @details
#' Choose an engine with `set_engine()`. Without it, the engine is "ets":
#'
#' - "ets": [forecast::ets()]
#' - "croston": [forecast::croston()]
#' - "theta": [forecast::thetaf()]
#' - "smooth_es": [smooth::es()], which needs the `smooth` package
#'
#' To change the arguments of an existing specification, use `update()`.
#'
#' @return A parsnip model specification of class `exp_smoothing`.
#'
#' @section Engine Details:
#'
#' The arguments of `exp_smoothing()` map to these engine arguments
#' (engine defaults in parentheses):
#'
#' ```{r echo = FALSE}
#' # parsnip::convert_args("exp_smoothing")
#' tibble::tribble(
#'    ~ "fcflow", ~ "forecast::ets", ~ "forecast::croston()", ~ "forecast::thetaf()", ~ "smooth::es()",
#'    "seasonal_period()", "ts(frequency)", "NA", "ts(frequency)", "ts(frequency)",
#'    "error(), trend(), season()", "model ('ZZZ')", "NA", "NA", "model('ZZZ')",
#'    "damping()", "damped (NULL)", "NA", "NA", "phi",
#'    "smooth_level()", "alpha (NULL)", "alpha (0.1)", "NA", "persistence(level)",
#'    "smooth_trend()", "beta (NULL)", "NA", "NA", "persistence(trend)",
#'    "smooth_seasonal()", "gamma (NULL)", "NA", "NA", "persistence(seasonal)"
#' ) %>% knitr::kable()
#' ```
#'
#' An engine ignores the arguments marked `NA`. Set other engine arguments in
#' `set_engine()`.
#'
#' __ets__
#'
#' By default, `forecast::ets()` selects the error, trend, season and damping on
#' the training data and estimates the smoothing parameters.
#'
#' - `error`, `trend` and `season` form the `model` argument: "auto" is "Z",
#'    "additive" is "A", "multiplicative" is "M" and "none" is "N".
#' - `damping`: "auto" is `NULL`, "damped" is `TRUE` and "none" is `FALSE`.
#' - `set_engine()` does not take `model` or `damped`. Use the main arguments.
#'
#' ```{r echo = FALSE}
#' str(forecast::ets)
#' ```
#'
#' __croston__
#'
#' The data must not contain negative values. `smooth_level` sets `alpha`.
#'
#' ```{r echo = FALSE}
#' str(forecast::croston)
#' ```
#'
#' __theta__
#'
#' `thetaf()` tests the series for seasonality at `seasonal_period`. When the test
#' is significant, it removes the seasonality before fitting, by default with a
#' multiplicative decomposition.
#'
#' __smooth_es__
#'
#' By default, `smooth::es()` selects the error, trend and season on the training
#' data and estimates the smoothing parameters.
#'
#' - `error`, `trend` and `season` form the `model` argument with the letters of the
#'    `ets` engine. "additive_damped" is "Ad" and "multiplicative_damped" is "Md".
#' - `damping` sets `phi`. Leave it out to estimate it for a damped trend. A value other
#'   than 1 damps `trend = "additive"` and `"multiplicative"` as well.
#' - `smooth_level`, `smooth_trend` and `smooth_seasonal` form `persistence`.
#'    `smooth::es()` estimates those you leave out. They need a fixed model:
#'    while `error`, `trend` or `season` is "auto", the engine ignores them with a warning.
#' - The engine arguments `model`, `persistence` and `phi` replace the values
#'    built from the main arguments.
#' - The engine rounds the seasonal period to a whole number.
#'
#' Pass regressors as predictors in `fit()`. Do not set `xreg` in `set_engine()`.
#'
#' ```{r echo = FALSE, eval = rlang::is_installed("smooth")}
#' str(smooth::es)
#' ```
#'
#' @section Fit Details:
#'
#' __Dates__
#'
#' Include a date or date-time column as a predictor, for example
#' `fit(y ~ date)`. The engine sorts the rows by date and takes them as
#' consecutive periods of one series. It warns when dates repeat or when the
#' series skips periods (the `croston` engine checks only for repeats).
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
#' The `smooth_es` engine accepts regressors. Add them as predictors next to the
#' date. The `ets`, `croston` and `theta` engines ignore them without a message.
#'
#' - Numeric and logical columns enter as they are. The engine converts
#'    factors, ordered factors and character columns to dummy variables.
#' - It leaves out date and date-time columns, and columns that are constant
#'    in the training data.
#' - The data you predict on must have the same regressor columns.
#' - It leaves out training rows with a missing regressor, with a warning. Their
#'    fitted values are `NA`. Rows between other rows still count as periods. When a
#'    regressor is missing at the same position of every season, such as each weekend, the
#'    outcome of these rows still sets the season. `fit()` with a formula drops the rows,
#'    and with them the periods.
#'
#' For example, both of these calls use `month.lbl` as a regressor:
#'
#' - `fit(y ~ date + month.lbl, data = data)`
#' - `fit_xy(data[, c("date", "month.lbl")], y = data$y)`
#'
#' @seealso [parsnip::fit.model_spec()], [parsnip::set_engine()]
#'
#' @examplesIf rlang::is_installed("smooth")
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
#' # Split the data 80/20
#' splits <- initial_time_split(m750, prop = 0.8)
#'
#' # Automatic ETS
#'
#' # Model specification. The engine selects the components you
#' # leave out
#' model_spec <- exp_smoothing() %>%
#'     set_engine("ets")
#'
#' # Fit
#' model_fit <- model_spec %>%
#'     fit(log(value) ~ date, data = training(splits))
#' model_fit
#'
#' # ETS with fixed components
#'
#' # Model specification
#' model_spec <- exp_smoothing(
#'         seasonal_period  = 12,
#'         error            = "multiplicative",
#'         trend            = "additive",
#'         season           = "multiplicative"
#'     ) %>%
#'     set_engine("ets")
#'
#' # Fit
#' model_fit <- model_spec %>%
#'     fit(log(value) ~ date, data = training(splits))
#' model_fit
#'
#' # Croston
#' \donttest{
#' # Model specification
#' model_spec <- exp_smoothing(
#'         smooth_level = 0.2
#'     ) %>%
#'     set_engine("croston")
#'
#' # Fit
#' model_fit <- model_spec %>%
#'     fit(log(value) ~ date, data = training(splits))
#' model_fit
#' }
#'
#' # Theta
#' \donttest{
#' # Model specification
#' model_spec <- exp_smoothing() %>%
#'     set_engine("theta")
#'
#' # Fit
#' model_fit <- model_spec %>%
#'     fit(log(value) ~ date, data = training(splits))
#' model_fit
#' }
#'
#' # ETS with the smooth package
#' \donttest{
#' # Model specification
#' model_spec <- exp_smoothing(
#'                seasonal_period  = 12,
#'                error            = "multiplicative",
#'                trend            = "additive_damped",
#'                season           = "additive"
#'          ) %>%
#'     set_engine("smooth_es")
#'
#' # Fit
#' model_fit <- model_spec %>%
#'     fit(value ~ date, data = training(splits))
#' model_fit
#' }
#'
#' @export
exp_smoothing <- function(mode = "regression", seasonal_period = NULL,
                          error = NULL, trend = NULL, season = NULL, damping = NULL,
                          smooth_level = NULL, smooth_trend = NULL, smooth_seasonal = NULL
                          ) {

    args <- list(
        seasonal_period   = rlang::enquo(seasonal_period),
        error             = rlang::enquo(error),
        trend             = rlang::enquo(trend),
        season            = rlang::enquo(season),
        damping           = rlang::enquo(damping),
        smooth_level      = rlang::enquo(smooth_level),
        smooth_trend      = rlang::enquo(smooth_trend),
        smooth_seasonal   = rlang::enquo(smooth_seasonal)
    )

    parsnip::new_model_spec(
        "exp_smoothing",
        args     = args,
        eng_args = NULL,
        mode     = mode,
        method   = NULL,
        engine   = "ets"
    )

}

#' @export
print.exp_smoothing <- function(x, ...) {
    cat("Exponential Smoothing State Space Model Specification (", x$mode, ")\n\n", sep = "")
    parsnip::model_printer(x, ...)

    if(!is.null(x$method$fit$args)) {
        cat("Model fit template:\n")
        print(parsnip::show_call(x))
    }

    invisible(x)
}

#' @export
#' @importFrom stats update
update.exp_smoothing <- function(object, parameters = NULL,
                                 seasonal_period = NULL,
                                 error = NULL, trend = NULL, season = NULL, damping = NULL,
                                 smooth_level = NULL, smooth_trend = NULL, smooth_seasonal = NULL,
                                 fresh = FALSE, ...) {

    eng_args <- parsnip::update_engine_parameters(object$eng_args, fresh, ...)

    if (!is.null(parameters)) {
        parameters <- parsnip::check_final_param(parameters)
    }

    args <- list(
        seasonal_period   = rlang::enquo(seasonal_period),
        error             = rlang::enquo(error),
        trend             = rlang::enquo(trend),
        season            = rlang::enquo(season),
        damping           = rlang::enquo(damping),
        smooth_level      = rlang::enquo(smooth_level),
        smooth_trend      = rlang::enquo(smooth_trend),
        smooth_seasonal   = rlang::enquo(smooth_seasonal)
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
        "exp_smoothing",
        args     = object$args,
        eng_args = object$eng_args,
        mode     = object$mode,
        method   = NULL,
        engine   = object$engine
    )
}


#' @export
#' @importFrom parsnip translate
translate.exp_smoothing <- function(x, engine = x$engine, ...) {
    if (is.null(engine)) {
        message("Used `engine = 'ets'` for translation.")
        engine <- "ets"
    }
    x <- parsnip::translate.default(pin_spec_args(x), engine, ...)

    x
}


# ETS -----

#' Fit an exponential smoothing model with forecast::ets()
#'
#' @inheritParams exp_smoothing
#' @inheritParams forecast::ets
#' @param x A data frame of predictors: a date or date-time column. The model ignores other columns.
#' @param y A numeric vector of values to fit
#' @param period The seasonal period: `"auto"`, a number of rows, or a
#'  time-based phrase such as `"2 weeks"`.
#' @param ... Additional arguments passed to `forecast::ets()`, except `model` and
#'  `damped`, which are an error
#'
#' @return An object of class `ets_fit_impl`, made with [new_fc_bridge()].
#'
#' @keywords internal
#' @export
ets_fit_impl <- function(x, y, period = "auto",
                         error = "auto", trend = "auto",
                         season = "auto", damping = "auto",
                         alpha = NULL, beta = NULL, gamma = NULL, ...) {

    # forecast::ets() arguments that the main arguments already set
    clash <- intersect(names(list(...)), c("model", "damped"))
    if (length(clash) > 0) {
        cli::cli_abort(c(
            "The ets engine does not take {.arg {clash}} in {.fn set_engine}.",
            i = "Use the {.arg error}, {.arg trend}, {.arg season} and {.arg damping} arguments of {.fn exp_smoothing}."
        ))
    }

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

    outcome   <- stats::ts(outcome, frequency = period)

    error  <- tolower(error)
    trend  <- tolower(trend)
    season <- tolower(season)

    # CHECK PARAMS
    if (!error %in% c("auto", "additive", "multiplicative")) {
        rlang::abort("'error' must be one of 'auto', 'additive', or 'multiplicative'.")
    }
    if (!trend %in% c("auto", "additive", "multiplicative", "none")) {
        rlang::abort("'trend' must be one of 'auto', 'additive', 'multiplicative', or 'none'.")
    }
    if (!season %in% c("auto", "additive", "multiplicative", "none")) {
        rlang::abort("'season' must be one of 'auto', 'additive', 'multiplicative', or 'none'.")
    }
    if (!damping %in% c("auto", "damped", "none")) {
        rlang::abort("'damping' must be one of 'auto', 'damped', or 'none'.")
    }

    # CONVERT PARAMS
    error_ets <- switch(
        error,
        "auto"           = "Z",
        "additive"       = "A",
        "multiplicative" = "M"
    )
    trend_ets <- switch(
        trend,
        "auto"           = "Z",
        "additive"       = "A",
        "multiplicative" = "M",
        "none"           = "N"
    )
    season_ets <- switch(
        season,
        "auto"           = "Z",
        "additive"       = "A",
        "multiplicative" = "M",
        "none"           = "N"
    )
    damping_ets <- switch(
        damping,
        "auto"           = NULL,
        "damped"         = TRUE,
        "none"           = FALSE
    )

    model_ets <- stringr::str_c(error_ets, trend_ets, season_ets)

    # XREGS - NOT USED FOR forecast::ets()

    # FIT
    fit_ets <- forecast::ets(outcome, model = model_ets, damped = damping_ets,
                             alpha = alpha, beta = beta, gamma = gamma, ...)

    # RETURN
    new_fc_bridge(
        class = "ets_fit_impl",

        # Models
        models = list(
            model_1 = fit_ets
        ),

        # Data - Date column (matches original), .actual, .fitted, and .residuals columns
        data = restore_row_order(tibble::tibble(
            !! idx_col  := idx,
            .actual      =  as.numeric(fit_ets$x),
            .fitted      =  as.numeric(fit_ets$fitted),
            .residuals   =  as.numeric(fit_ets$residuals)
        ), row_order),

        # Preprocessing Recipe (prepped) - Used in predict method
        extras = NULL,

        # Description
        desc = fit_ets$method[1]
    )

}

#' @export
print.ets_fit_impl <- function(x, ...) {
    print(x$models$model_1)
    invisible(x)
}



#' @export
predict.ets_fit_impl <- function(object, new_data, ...) {
    ets_predict_impl(object, new_data, ...)
}

#' Predict from an ETS model
#'
#' @inheritParams parsnip::predict.model_fit
#' @param ... Additional arguments passed to `forecast::forecast()`
#'
#' @return A numeric vector with one prediction per row of `new_data`.
#'
#' @keywords internal
#' @export
ets_predict_impl <- function(object, new_data, ...) {

    if (nrow(new_data) == 0) return(numeric())

    # PREPARE INPUTS
    model       <- object$models$model_1
    idx_train   <- object$data %>% timetk::tk_index()
    h_horizon   <- nrow(new_data)

    # XREG
    # - No xregs for forecast::ets()

    # PREDICTIONS
    preds_forecast <- forecast::forecast(model, h = h_horizon, ...)

    # Return predictions as numeric vector
    preds <- as.numeric(preds_forecast$mean)

    return(preds)

}

# SMOOTH -----

#' Fit an exponential smoothing model with smooth::es()
#'
#' @inheritParams exp_smoothing
#' @inheritParams forecast::ets
#' @param x A data frame of predictors: a date or date-time column and any regressors
#' @param y A numeric vector of values to fit
#' @param period The seasonal period: `"auto"`, a number of rows, or a
#'  time-based phrase such as `"2 weeks"`.
#' @param ... Additional arguments passed to `smooth::es()`
#'
#' @return An object of class `smooth_fit_impl`, made with [new_fc_bridge()].
#'
#' @keywords internal
#' @export
smooth_fit_impl <- function(x, y, period = "auto",
                         error = "auto", trend = "auto",
                         season = "auto", damping = NULL,
                         alpha = NULL, beta = NULL, gamma = NULL, ...) {

    args <- list(...)
    check_no_holdout(args)

    # The engine takes the rows as consecutive periods
    row_order <- training_date_order(x)
    if (!is.null(row_order)) {
        x <- x[row_order, , drop = FALSE]
        y <- y[row_order]
    }

    # X & Y
    # Expect outcomes  = vector
    # Expect predictor = data.frame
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
    training    <- smooth_training_data(predictor, y, format = "matrix")
    xreg_matrix <- training$xregs
    xreg_recipe <- training$xreg_recipe

    # smooth needs a whole number of rows per season
    training$outcome <- stats::ts(training$outcome, frequency = max(round(period), 1))

    error  <- tolower(error)
    trend  <- tolower(trend)
    season <- tolower(season)

    # CHECK PARAMS
    if (!error %in% c("auto", "additive", "multiplicative")) {
        rlang::abort("'error' must be one of 'auto', 'additive', or 'multiplicative'.")
    }
    if (!trend %in% c("auto", "additive", "multiplicative", "none", "additive_damped", "multiplicative_damped")) {
        rlang::abort("'trend' must be one of 'auto', 'additive', 'multiplicative', 'none', 'additive_damped' or 'multiplicative_damped'.")
    }
    if (!season %in% c("auto", "additive", "multiplicative", "none")) {
        rlang::abort("'season' must be one of 'auto', 'additive', 'multiplicative', or 'none'.")
    }

    # CONVERT PARAMS
    error_ets <- switch(
        error,
        "auto"           = "Z",
        "additive"       = "A",
        "multiplicative" = "M"
    )
    trend_ets <- switch(
        trend,
        "auto"                  = "Z",
        "additive"              = "A",
        "multiplicative"        = "M",
        "none"                  = "N",
        "additive_damped"       = "Ad",
        "multiplicative_damped" = "Md"
    )
    season_ets <- switch(
        season,
        "auto"           = "Z",
        "additive"       = "A",
        "multiplicative" = "M",
        "none"           = "N"
    )


    if (length(damping) == 1 && is.na(damping)) damping <- NULL

    # The words of the ets engine: only a trend that is set can be damped
    if (is.character(damping) && length(damping) == 1) {
        damping <- tolower(damping)
        if (damping == "damped" && trend_ets %in% c("A", "M")) trend_ets <- paste0(trend_ets, "d")
        if (damping == "damped" && !is.null(args$model)) damping <- NULL
        else if (damping == "damped" && trend_ets %in% c("Z", "N")) {
            cli::cli_warn(c(
                "{.code damping = \"damped\"} has no effect with {.code trend = \"{trend}\"} for the {.val smooth_es} engine.",
                i = "Set {.code trend = \"additive_damped\"} for a damped trend."
            ))
            damping <- NULL
        }
        else if (damping %in% c("auto", "none") || (damping == "damped" && trend_ets %in% c("Ad", "Md"))) damping <- NULL
    }
    if (!is.null(damping) && (!is.numeric(damping) || length(damping) != 1 || is.na(damping))) {
        cli::cli_abort(c(
            "{.arg damping} must be a single number, \"damped\", \"none\" or \"auto\" for the {.val smooth_es} engine.",
            i = "Choose a damped trend with {.code trend = \"additive_damped\"}."
        ))
    }

    model_ets <- stringr::str_c(error_ets, trend_ets, season_ets)

    #If the model is passed through set_engine, we use this option (this is because there are 30 options
    #and not all of them are included in the "standard" options).
    if (any(names(args) == "model")){
        model_ets <- args$model
        args$model <- NULL
    }

    # smooth also damps the trend of "AAA" when it gets a damping parameter. Name
    # the model that is fitted.
    phi <- args$phi %||% damping
    if (is.numeric(phi) && length(phi) == 1 && !is.na(phi) && phi != 1 && length(model_ets) == 1) {
        model_ets <- sub("^([A-Z])([AM])([A-Z])$", "\\1\\2d\\3", model_ets)
    }

    # Name each smoothing parameter so a missing one does not shift the
    # others into its place
    persistence <- purrr::compact(list(level = alpha, trend = beta, seasonal = gamma))
    if (length(persistence) == 0) {
        persistence <- NULL
    }

    # smooth::es() discards fixed smoothing parameters while it selects the
    # model, so say which settings are needed to use them
    selecting <- length(model_ets) > 1 || grepl("[^ANMd]", model_ets[1])
    if (!is.null(persistence) && selecting) {
        cli::cli_warn(c(
            "Smoothing parameters are ignored while {.fn smooth::es} selects the model ({.val {model_ets}}).",
            i = "Set {.arg error}, {.arg trend} and {.arg season} (or the {.arg model} engine argument) to fixed components to use them."
        ))
        persistence <- NULL
    }

    # Engine arguments from set_engine() take precedence over main arguments
    if (!any(names(args) == "persistence")) {
        args$persistence <- persistence
    }
    if (!any(names(args) == "phi")) {
        args$phi <- damping
    }
    # smooth::es() puts the outcome next to the regressors as a column named "y"
    xreg_names <- safe_smooth_names(colnames(xreg_matrix), outliers = args[["outliers"]], also = "y")
    if (!is.null(xreg_matrix)) {
        args$xreg <- set_xreg_names(xreg_matrix, xreg_names)
    }

    # FIT
    fit_call <- parsnip::make_call(
        fun  = "es",
        ns   = "smooth",
        args = c(list(fill_missing_outcome(training, args$xreg, args), model = model_ets), args)
    )
    fit_ets <- explain_missing_regressors(rlang::eval_tidy(fit_call), training)

    # RETURN
    new_fc_bridge(
        class = "smooth_fit_impl",

        # Models
        models = list(
            model_1 = fit_ets
        ),

        # Data - Date column (matches original), .actual, .fitted, and .residuals columns
        data = restore_row_order(tibble::tibble(
            !! idx_col  := idx,
            smooth_model_data(fit_ets, y, training)
        ), row_order),

        # Preprocessing Recipe (prepped) - Used in predict method
        extras = list(xreg_recipe = xreg_recipe, xreg_names = xreg_names),

        # Description
        desc = fit_ets$model

    )

}

#' @export
print.smooth_fit_impl <- function(x, ...) {
    print(x$models$model_1)
    invisible(x)
}


#' @export
predict.smooth_fit_impl <- function(object, new_data, ...) {
    smooth_predict_impl(object, new_data, ...)
}

# Models saved before the fit stored `xreg_names` have only "y" renamed
rename_es_regressors <- function(xreg_matrix) {
    if ("y" %in% colnames(xreg_matrix)) {
        others <- setdiff(colnames(xreg_matrix), "y")
        colnames(xreg_matrix)[colnames(xreg_matrix) == "y"] <- utils::tail(make.unique(c(others, "xreg_y")), 1)
    }
    xreg_matrix
}

#' Predict from a smooth::es() model
#'
#' @inheritParams parsnip::predict.model_fit
#' @param ... Additional arguments passed to `greybox::forecast()`
#'
#' @return A numeric vector with one prediction per row of `new_data`.
#'
#' @keywords internal
#' @export
smooth_predict_impl <- function(object, new_data, ...) {

    if (nrow(new_data) == 0) return(numeric())

    # PREPARE INPUTS
    # smooth::es() returns an adam model, with the same C++ object
    model       <- refresh_adam_cpp(object$models$model_1)
    idx_train   <- object$data %>% timetk::tk_index()
    h_horizon   <- nrow(new_data)
    xreg_recipe <- object$extras$xreg_recipe

    #PREDICTIONS

    xreg_matrix <- bake_xreg_recipe(xreg_recipe, new_data, format = "matrix")

    if (is.null(xreg_matrix)){
        newdata <- add_outlier_columns(NULL, model, h_horizon)
        preds   <- if (is.null(newdata)) {
            as.numeric(greybox::forecast(model, h = h_horizon, ...)$mean)
        } else {
            as.numeric(greybox::forecast(model, h = h_horizon, newdata = newdata, ...)$mean)
        }
    } else {
        xreg_matrix <- if (is.null(object$extras$xreg_names)) {
            rename_es_regressors(xreg_matrix)
        } else {
            set_xreg_names(xreg_matrix, object$extras$xreg_names)
        }

        # smooth::es() names a single xreg column after the subsetting
        # expression it uses internally, so its name no longer matches the
        # recipe output. Match columns to the model's regressors by position.
        # With outliers = "use" the formula is `y ~ .`; the data has the names.
        xreg_names <- setdiff(all.vars(stats::formula(model))[-1], "trend")
        if (identical(xreg_names, ".")) xreg_names <- colnames(model$data)[-1]
        xreg_names <- xreg_names[!grepl("^outlier[0-9]+", xreg_names) | xreg_names %in% colnames(xreg_matrix)]
        if (length(xreg_names) == ncol(xreg_matrix) && !all(xreg_names %in% colnames(xreg_matrix))) {
            colnames(xreg_matrix) <- xreg_names
        }
        xreg_matrix <- add_outlier_columns(xreg_matrix, model, h_horizon)

        preds <- forecast_adam_xreg(model, h = h_horizon, newdata = xreg_matrix, ...)
    }

    return(preds)

}

# CROSTON ----

#' Fit a Croston model with forecast::croston()
#'
#' @inheritParams exp_smoothing
#' @inheritParams forecast::croston
#' @param x A data frame of predictors: a date or date-time column. The model ignores other columns.
#' @param y A numeric vector of values to fit
#' @param h The number of steps to store. `NULL` stores as many as there are training rows.
#'  A longer forecast fits the model again.
#' @param ... Additional arguments passed to `forecast::croston()`
#'
#' @return An object of class `croston_fit_impl`, made with [new_fc_bridge()].
#'
#' @keywords internal
#' @export
croston_fit_impl <- function(x, y, alpha = 0.1, h = NULL, ...){

    others <- list(...)

    # The engine takes the rows as consecutive periods
    row_order <- training_date_order(x)
    if (!is.null(row_order)) {
        x <- x[row_order, , drop = FALSE]
        y <- y[row_order]
    }

    outcome    <- y # Comes in as a vector
    predictors <- x # Comes in as a data.frame (dates and possible xregs)

    fit_croston <- forecast::croston(y = outcome, h = h %||% length(outcome), alpha = alpha, ...)

    # 2. Predictors - Handle Dates
    index_tbl <- fcflow::parse_index_from_data(predictors)
    idx_col   <- names(index_tbl)
    idx       <- timetk::tk_index(index_tbl)

    fcflow::new_fc_bridge(

        class  = "croston_fit_impl",

        models = list(model_1 = fit_croston),

        data   = restore_row_order(tibble::tibble(
            !! idx_col := idx,
            .actual    = as.numeric(fit_croston$x),
            .fitted    = as.numeric(fit_croston$fitted),
            .residuals = as.numeric(fit_croston$residuals)
        ), row_order),

        extras = list(
            outcome = outcome,
            alpha   = alpha,
            others  = others
        ), # Can add xreg preprocessors here
        desc   = stringr::str_c("Croston Method")
    )
}

#' @export
print.croston_fit_impl <- function(x, ...) {
    if (!is.null(x$desc)) cat(paste0(x$desc,"\n"))
    cat("---\n")
    invisible(x)
}

#' @export
predict.croston_fit_impl <- function(object, new_data, ...) {
    croston_predict_impl(object, new_data, ...)
}

#' Predict from a Croston model
#'
#' @inheritParams parsnip::predict.model_fit
#' @param ... Not used
#'
#' @return A numeric vector with one prediction per row of `new_data`.
#'
#' @keywords internal
#' @export
croston_predict_impl <- function(object, new_data, ...) {
    if (nrow(new_data) == 0) return(numeric())

    # PREPARE INPUTS
    model         <- object$models$model_1
    outcome       <- object$extras$outcome
    alpha         <- object$extras$alpha
    others        <- object$extras$others

    h_horizon      <- nrow(new_data)

    # The stored fit forecasts length(outcome) steps. Longer horizons refit
    # with the same engine arguments so the forecast comes from the same model.
    if (h_horizon <= length(model$mean)) {
        pred_forecast <- forecast::forecast(model, h = h_horizon)
    } else {
        others$h <- NULL
        pred_forecast <- rlang::exec(
            forecast::croston, y = outcome, h = h_horizon, alpha = alpha, !!!others
        )
    }

    preds <- as.numeric(pred_forecast$mean)

    return(preds)
}


# THETA ----

#' Fit a Theta model with forecast::thetaf()
#'
#' @param x A data frame of predictors: a date or date-time column. The model ignores other columns.
#' @param y A numeric vector of values to fit
#' @param period The seasonal period: `"auto"`, a number of rows, or a
#'  time-based phrase such as `"2 weeks"`.
#'  `thetaf()` removes the seasonality when a seasonality test on the series is
#'  significant.
#' @param h The number of steps to store. `NULL` stores as many as there are training rows.
#'  A longer forecast fits the model again.
#' @param ... Additional arguments passed to `forecast::thetaf()`
#'
#' @return An object of class `theta_fit_impl`, made with [new_fc_bridge()].
#'
#' @keywords internal
#' @export
theta_fit_impl <- function(x, y, period = "auto", h = NULL, ...){

    others <- list(...)

    # The engine takes the rows as consecutive periods
    row_order <- training_date_order(x)
    if (!is.null(row_order)) {
        x <- x[row_order, , drop = FALSE]
        y <- y[row_order]
    }

    outcome    <- y # Comes in as a vector
    predictors <- x # Comes in as a data.frame (dates and possible xregs)

    # 1. Index and period
    index_tbl <- fcflow::parse_index_from_data(predictors)
    period    <- fcflow::parse_period_from_index(index_tbl, period)
    idx_col   <- names(index_tbl)
    idx       <- timetk::tk_index(index_tbl)
    warn_skipped_periods(idx, period)

    outcome   <- stats::ts(outcome, frequency = period)

    fit_theta <- forecast::thetaf(y = outcome, h = h %||% length(outcome), ...)

    fcflow::new_fc_bridge(

        class  = "theta_fit_impl",

        models = list(model_1 = fit_theta),

        data   = restore_row_order(tibble::tibble(
            !! idx_col := idx,
            .actual    = as.numeric(fit_theta$x),
            .fitted    = as.numeric(fit_theta$fitted),
            # Some forecast versions return residuals on the seasonally
            # adjusted scale, so compute them from the fitted values
            .residuals = .actual - .fitted
        ), row_order),

        extras = list(
            outcome = outcome,
            others  = others
        ), # Can add xreg preprocessors here
        desc   = stringr::str_c("Theta Method")
    )
}

#' @export
print.theta_fit_impl <- function(x, ...) {
    if (!is.null(x$desc)) cat(paste0(x$desc,"\n"))
    cat("---\n")
    # print(tibble::as_tibble(x$models$model_1))
    invisible(x)
}

#' @export
predict.theta_fit_impl <- function(object, new_data, ...) {
    theta_predict_impl(object, new_data, ...)
}

#' Predict from a Theta model
#'
#' @inheritParams parsnip::predict.model_fit
#' @param ... Not used
#'
#' @return A numeric vector with one prediction per row of `new_data`.
#'
#' @keywords internal
#' @export
theta_predict_impl <- function(object, new_data, ...) {
    if (nrow(new_data) == 0) return(numeric())

    # PREPARE INPUTS
    model         <- object$models$model_1
    outcome       <- object$extras$outcome
    others        <- object$extras$others

    h_horizon      <- nrow(new_data)

    # The stored fit forecasts length(outcome) steps. Longer horizons refit
    # with the same engine arguments so the forecast comes from the same model.
    if (h_horizon <= length(model$mean)) {
        pred_forecast <- forecast::forecast(model, h = h_horizon)
    } else {
        others$h <- NULL
        pred_forecast <- rlang::exec(
            forecast::thetaf, y = outcome, h = h_horizon, !!!others
        )
    }

    preds <- as.numeric(pred_forecast$mean)

    return(preds)
}




