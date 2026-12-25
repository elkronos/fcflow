# PROPHET REG ----

#' General interface for PROPHET time series models
#'
#' `prophet_reg()` creates a _specification_ of a PROPHET model. Its engine
#'  requires the `prophet` package.
#'
#' @param mode The model mode. The only value is "regression".
#' @param growth The trend: "linear" (default), "logistic" or "flat" (constant).
#'  "flat" needs prophet 1.0 or later.
#' @param changepoint_num The number of potential changepoints in the trend.
#' @param changepoint_range The proportion of the series, counted from its start, that can
#'  hold changepoints. With 0.80, the last 20% of the data has none.
#' @param seasonality_yearly "auto", `TRUE` or `FALSE`: whether to model yearly seasonality.
#' @param seasonality_weekly "auto", `TRUE` or `FALSE`: whether to model weekly seasonality.
#' @param seasonality_daily "auto", `TRUE` or `FALSE`: whether to model daily seasonality.
#' @param season The form of the seasonality: "additive" (default) or "multiplicative".
#' @param prior_scale_changepoints The flexibility of the trend. Larger values allow
#'  more changepoints, smaller values fewer.
#' @param prior_scale_seasonality The strength of the seasonality. Larger
#'  values allow larger seasonal fluctuations, smaller values dampen them.
#' @param prior_scale_holidays The strength of the holiday effects, unless the
#'  `holidays` data frame overrides it.
#' @param logistic_cap The upper bound of logistic growth, on the scale of the outcome.
#' @param logistic_floor The lower bound of logistic growth, on the scale of the outcome.
#'
#' @return A parsnip model specification of class `prophet_reg`.
#'
#' @details
#' Choose an engine with `set_engine()`. Without it, the engine is "prophet":
#'
#'  - "prophet": [prophet::prophet()]
#'
#' To change the arguments of an existing specification, use `update()`.
#'
#' @section Engine Details:
#'
#' The model arguments map to these engine arguments (engine defaults in
#' parentheses):
#'
#' ```{r echo = FALSE}
#' tibble::tribble(
#'     ~ "fcflow", ~ "prophet",
#'     "growth", "growth ('linear')",
#'     "changepoint_num", "n.changepoints (25)",
#'     "changepoint_range", "changepoint.range (0.8)",
#'     "seasonality_yearly", "yearly.seasonality ('auto')",
#'     "seasonality_weekly", "weekly.seasonality ('auto')",
#'     "seasonality_daily", "daily.seasonality ('auto')",
#'     "season", "seasonality.mode ('additive')",
#'     "prior_scale_changepoints", "changepoint.prior.scale (0.05)",
#'     "prior_scale_seasonality", "seasonality.prior.scale (10)",
#'     "prior_scale_holidays", "holidays.prior.scale (10)",
#'     "logistic_cap", "df$cap (NULL)",
#'     "logistic_floor", "df$floor (NULL)"
#' ) %>% knitr::kable()
#' ```
#'
#' Set other options with `set_engine()`.
#'
#' __prophet__
#'
#' The engine uses [prophet::prophet()].
#'
#' Function parameters:
#' ```{r echo = FALSE}
#' str(prophet::prophet)
#' ```
#'
#' Parameter notes:
#' - `df`: Comes from the outcome and predictors in `fit()`. Do not set it yourself.
#' - `holidays`: Supply a data frame of holidays with `set_engine()`.
#' - Stan settings: `set_engine()` arguments that `prophet::prophet()` does not take, such
#'   as `seed`, `iter`, `algorithm` or `chains`, go to Stan through
#'   `prophet::fit.prophet()`.
#' - `uncertainty.samples`: 0 by default, because fcflow does not use prophet's
#'   uncertainty intervals. Set it with `set_engine()` if you plan to use them.
#'
#' Regressors:
#' - fcflow passes each regressor to `prophet::add_regressor()`.
#' - Control them in `set_engine()` with `regressors.prior.scale`,
#'   `regressors.standardize` and `regressors.mode`.
#' - `regressors.prior.scale` is 1e4 by default. prophet itself defaults to
#'   `holidays.prior.scale`.
#'
#' Logistic growth:
#' - `growth = "logistic"` requires a number for `logistic_cap`; `logistic_floor`
#'   is optional. You do not need "cap" and "floor" columns in your data.
#'
#' Limitations:
#' - You cannot use `prophet::add_seasonality()`. For other seasonalities, add
#'   Fourier terms as regressors, for example with `step_fourier()`.
#'
#' @section Fit Details:
#'
#' __Dates__
#'
#' Include a date or date-time column as a predictor, for example
#' `fit(y ~ date)`.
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
#' @examplesIf rlang::is_installed("prophet")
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
#' # PROPHET
#'
#' # Model spec
#' model_spec <- prophet_reg() %>%
#'     set_engine("prophet")
#'
#' # Fit
#' model_fit <- model_spec %>%
#'     fit(log(value) ~ date, data = training(splits))
#' model_fit
#'
#' @export
prophet_reg <- function(mode = "regression",
                        growth = NULL, changepoint_num = NULL, changepoint_range = NULL,
                        seasonality_yearly = NULL, seasonality_weekly = NULL, seasonality_daily = NULL, season = NULL,
                        prior_scale_changepoints = NULL, prior_scale_seasonality = NULL, prior_scale_holidays = NULL,
                        logistic_cap = NULL, logistic_floor = NULL
                        ) {

    args <- list(
        # Prophet
        growth                    = rlang::enquo(growth),
        changepoint_num           = rlang::enquo(changepoint_num),
        changepoint_range         = rlang::enquo(changepoint_range),
        seasonality_yearly        = rlang::enquo(seasonality_yearly),
        seasonality_weekly        = rlang::enquo(seasonality_weekly),
        seasonality_daily         = rlang::enquo(seasonality_daily),
        season                    = rlang::enquo(season),
        prior_scale_changepoints  = rlang::enquo(prior_scale_changepoints),
        prior_scale_seasonality   = rlang::enquo(prior_scale_seasonality),
        prior_scale_holidays      = rlang::enquo(prior_scale_holidays),
        logistic_cap              = rlang::enquo(logistic_cap),
        logistic_floor            = rlang::enquo(logistic_floor)
    )

    parsnip::new_model_spec(
        "prophet_reg",
        args     = args,
        eng_args = NULL,
        mode     = mode,
        method   = NULL,
        engine   = "prophet"
    )

}

#' @export
print.prophet_reg <- function(x, ...) {
    cat("PROPHET Regression Model Specification (", x$mode, ")\n\n", sep = "")
    parsnip::model_printer(x, ...)

    if(!is.null(x$method$fit$args)) {
        cat("Model fit template:\n")
        print(parsnip::show_call(x))
    }

    invisible(x)
}

#' @export
#' @importFrom stats update
update.prophet_reg <- function(object, parameters = NULL,
                               growth = NULL, changepoint_num = NULL, changepoint_range = NULL,
                               seasonality_yearly = NULL, seasonality_weekly = NULL, seasonality_daily = NULL, season = NULL,
                               prior_scale_changepoints = NULL, prior_scale_seasonality = NULL, prior_scale_holidays = NULL,
                               logistic_cap = NULL, logistic_floor = NULL,
                               fresh = FALSE, ...) {

    eng_args <- parsnip::update_engine_parameters(object$eng_args, fresh, ...)

    if (!is.null(parameters)) {
        parameters <- parsnip::check_final_param(parameters)
    }

    args <- list(
        # Prophet
        growth                    = rlang::enquo(growth),
        changepoint_num           = rlang::enquo(changepoint_num),
        changepoint_range         = rlang::enquo(changepoint_range),
        seasonality_yearly        = rlang::enquo(seasonality_yearly),
        seasonality_weekly        = rlang::enquo(seasonality_weekly),
        seasonality_daily         = rlang::enquo(seasonality_daily),
        season                    = rlang::enquo(season),
        prior_scale_changepoints  = rlang::enquo(prior_scale_changepoints),
        prior_scale_seasonality   = rlang::enquo(prior_scale_seasonality),
        prior_scale_holidays      = rlang::enquo(prior_scale_holidays),
        logistic_cap              = rlang::enquo(logistic_cap),
        logistic_floor            = rlang::enquo(logistic_floor)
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
        "prophet_reg",
        args     = object$args,
        eng_args = object$eng_args,
        mode     = object$mode,
        method   = NULL,
        engine   = object$engine
    )
}


#' @export
#' @importFrom parsnip translate
translate.prophet_reg <- function(x, engine = x$engine, ...) {
    if (is.null(engine)) {
        message("Used `engine = 'prophet'` for translation.")
        engine <- "prophet"
    }
    x <- parsnip::translate.default(pin_spec_args(x), engine, ...)

    x
}


# FIT - prophet -----

#' Low-level PROPHET fit function
#'
#' @inheritParams prophet::prophet
#' @inheritParams prophet_reg
#' @param x A data frame of predictors, including a date or date-time column.
#' @param y A numeric vector of values to fit.
#' @param regressors.prior.scale The scale of the normal prior for regressors. The
#'  default is 10,000. Passed to `prophet::add_regressor(prior.scale)`.
#' @param regressors.standardize Whether to standardize regressors before fitting:
#'  "auto" (default, standardizes those that are not binary), `TRUE` or `FALSE`. Passed
#'  to `prophet::add_regressor(standardize)`.
#' @param regressors.mode "additive" or "multiplicative". `NULL` (default) uses
#'  `seasonality.mode`.
#' @param holidays A data frame with the columns `holiday` (character) and `ds` (date), and
#'  optionally `lower_window` and `upper_window`. See `prophet::prophet()`.
#' @param ... Additional arguments passed to `prophet::prophet()`. Those that it does not
#'  take go to Stan through `prophet::fit.prophet()`.
#'
#' @keywords internal
#' @export
prophet_fit_impl <- function(x, y,
                             growth = "linear",
                             n.changepoints = 25,
                             changepoint.range = 0.8,
                             yearly.seasonality = "auto",
                             weekly.seasonality = "auto",
                             daily.seasonality  = "auto",
                             seasonality.mode = "additive",
                             changepoint.prior.scale = 0.05,
                             seasonality.prior.scale = 10,
                             holidays.prior.scale = 10,
                             regressors.prior.scale = 1e4,
                             regressors.standardize = "auto",
                             regressors.mode = NULL,
                             logistic_cap = NULL,
                             logistic_floor = NULL,
                             holidays = NULL,
                             ...) {

    check_engine_pkg("prophet")

    # X & Y
    # Expect outcomes  = vector
    # Expect predictor = data.frame
    outcome    <- y
    predictor  <- x

    growth <- tolower(growth)

    if (!growth[1] %in% c("linear", "logistic", "flat")) {
        message("growth must be 'linear', 'logistic' or 'flat'. Defaulting to 'linear'.")
        growth <- 'linear'
    }

    # prophet 1.0 added flat growth
    if (growth == "flat") {
        check_engine_pkg("prophet", reason = "for `growth = \"flat\"`.", version = "1.0")
    }

    if (!seasonality.mode[1] %in% c("additive", "multiplicative")) {
        message("seasonality.mode must be 'additive' or 'multiplicative'. Defaulting to 'additive'.")
        seasonality.mode <- 'additive'
    }

    # prophet needs a cap for logistic growth; the floor is optional
    if (growth == "logistic" && is.null(logistic_cap)) {
        cli::cli_abort("{.arg logistic_cap} must be supplied for {.code growth = 'logistic'}. {.arg logistic_floor} is optional.")
    }

    # INDEX & PERIOD
    # Determine Period, Index Col, and Index
    index_tbl <- parse_index_from_data(predictor)
    # period    <- parse_period_from_index(index_tbl, period)
    idx_col   <- names(index_tbl)
    idx       <- timetk::tk_index(index_tbl)

    # XREGS
    # Clean names, get xreg recipe, process predictors
    xreg_recipe <- engine_xreg_recipe(predictor)
    xreg_tbl    <- juice_xreg_recipe(xreg_recipe, format = "tbl")
    xreg_recipe <- drop_recipe_training_data(xreg_recipe)
    if (!is.null(xreg_tbl)) names(xreg_tbl) <- prophet_xreg_names(names(xreg_tbl))

    # FIT

    # Construct Data Frame
    df <- tibble::tibble(
        y  = outcome,
        ds = idx
    ) %>%
        # The default repair cuts a name such as "x...1"
        dplyr::bind_cols(xreg_tbl, .name_repair = "minimal")

    # Engine arguments that prophet() does not take (chains, seed, iter,
    # algorithm, ...) go to fit.prophet(), which passes them to Stan.
    # prophet() is called without data, so it would drop them.
    dots          <- list(...)
    is_model_arg  <- names(dots) %in% names(formals(prophet::prophet))
    model_dots    <- dots[is_model_arg]
    stan_dots     <- dots[!is_model_arg]

    # Construct model
    m <- rlang::inject(prophet::prophet(
        growth = growth,
        n.changepoints = n.changepoints,
        changepoint.range = changepoint.range,
        yearly.seasonality = yearly.seasonality,
        weekly.seasonality = weekly.seasonality,
        daily.seasonality = daily.seasonality,
        seasonality.mode = seasonality.mode,
        changepoint.prior.scale = changepoint.prior.scale,
        seasonality.prior.scale = seasonality.prior.scale,
        holidays.prior.scale = holidays.prior.scale,
        holidays = holidays,
        !!!model_dots
    ))

    # Add regressors
    xreg_nms <- names(xreg_tbl)
    if (length(xreg_nms) > 0) {
        for (nm in xreg_nms) {
            m <- prophet::add_regressor(m, name = nm,
                                        prior.scale = regressors.prior.scale,
                                        standardize = regressors.standardize,
                                        mode        = regressors.mode
                                        )
        }
    }

    # Add seasonalities ??
    # TODO

    # Add logistic cap / floor
    if (growth == "logistic") {
        df$cap   <- logistic_cap
        df$floor <- logistic_floor
    }

    # Fit model
    m_fit <- rlang::inject(prophet::fit.prophet(m, df, !!!stan_dots))

    # In-sample Predictions
    fitted <- prophet_predict_yhat(m_fit, df)

    # Description
    desc <- "PROPHET"
    if (length(xreg_nms) > 0) {
        desc <- stringr::str_c(desc, " w/ Regressors")
    }

    # RETURN
    new_fc_bridge(
        class = "prophet_fit_impl",

        # Models
        models = list(
            model_1 = m_fit
        ),

        # Data - Date column (matches original), .actual, .fitted, and .residuals columns
        data = tibble::tibble(
            !! idx_col  := idx,
            .actual      =  as.numeric(outcome),
            .fitted      =  fitted,
        ) %>%
            dplyr::mutate(
                .residuals = .actual - .fitted
            ),

        # Preprocessing Recipe (prepped) - Used in predict method
        extras = list(
            xreg_recipe = xreg_recipe,
            logistic_params = list(
                growth         = growth,
                logistic_cap   = logistic_cap,
                logistic_floor = logistic_floor
            )
        ),

        # Description - Convert arima model parameters to short description
        desc = desc
    )

}

#' @export
print.prophet_fit_impl <- function(x, ...) {

    n_xregs <- length(x$models$model_1$extra_regressors)

    prophet_model <- x$models$model_1

    logistic_params <- x$extras$logistic_params
    if (is.null(logistic_params$logistic_cap)) {
        cap <- "NULL"
    } else {
        cap <- logistic_params$logistic_cap
    }
    if (is.null(logistic_params$logistic_floor)) {
        floor <- "NULL"
    } else {
        floor <- logistic_params$logistic_floor
    }

    msg <- stringr::str_glue(
        "{x$desc} Model
         - growth: '{prophet_model$growth}'
         - n.changepoints: {prophet_model$n.changepoints}
         - changepoint.range: {prophet_model$changepoint.range}
         - yearly.seasonality: '{prophet_model$yearly.seasonality}'
         - weekly.seasonality: '{prophet_model$weekly.seasonality}'
         - daily.seasonality: '{prophet_model$daily.seasonality}'
         - seasonality.mode: '{prophet_model$seasonality.mode}'
         - changepoint.prior.scale: {prophet_model$changepoint.prior.scale}
         - seasonality.prior.scale: {prophet_model$seasonality.prior.scale}
         - holidays.prior.scale: {prophet_model$holidays.prior.scale}
         - logistic_cap: {cap}
         - logistic_floor: {floor}
         - extra_regressors: {n_xregs}
         ")

    print(msg)
    invisible(x)
}


# PREDICT ----

# predict.prophet() sorts its input by date and returns yhat in date order.
# Predict on date-sorted rows and put each value back on its own row, so
# panel data or unsorted new_data keeps its row order. prophet reads the
# clock time of `ds` as GMT and sorts by that, which differs from the order in
# time during the hour that repeats when daylight saving time ends.
prophet_predict_yhat <- function(model, df) {
    ord  <- order(prophet_clock_time(df$ds), method = "radix")
    yhat <- numeric(nrow(df))
    yhat[ord] <- stats::predict(model, df[ord, , drop = FALSE])$yhat
    yhat
}

# prophet keeps its own values in columns of the data. It overwrites a regressor
# named `t` with the scaled time, without a message, and stops on the others. It
# also stops on names that are not valid in R, which the columns of a matrix can
# have.
prophet_xreg_names <- function(nms) {
    nms      <- make.names(nms)
    reserved <- c(
        "t", "trend", "additive_terms", "daily", "weekly", "yearly", "holidays",
        "zeros", "extra_regressors_additive", "multiplicative_terms",
        "extra_regressors_multiplicative", "yhat", "ds", "y", "cap", "floor",
        "y_scaled", "cap_scaled"
    )
    reserved <- c(reserved, paste0(reserved, "_lower"), paste0(reserved, "_upper"))
    is_reserved      <- nms %in% reserved
    nms[is_reserved] <- paste0("xreg_", nms[is_reserved])
    make.unique(nms, sep = "_")
}

prophet_clock_time <- function(ds) {
    if (!inherits(ds, "POSIXct")) return(ds)
    offset <- as.POSIXlt(ds)$gmtoff
    if (is.null(offset)) return(ds)
    offset[is.na(offset)] <- 0
    as.numeric(ds) + offset
}

#' @export
predict.prophet_fit_impl <- function(object, new_data, ...) {
    prophet_predict_impl(object, new_data, ...)
}

#' Bridge prediction function for PROPHET models
#'
#' @inheritParams parsnip::predict.model_fit
#' @param ... Not used.
#'
#' @keywords internal
#' @export
prophet_predict_impl <- function(object, new_data, ...) {

    if (nrow(new_data) == 0) return(numeric())

    # Loading prophet registers its predict() method. parsnip's predict() loads
    # it too (load_libs()), so this matters for direct calls of this function
    check_engine_pkg("prophet")

    # PREPARE INPUTS
    model           <- object$models$model_1
    idx_future      <- new_data %>% timetk::tk_index()
    xreg_recipe     <- object$extras$xreg_recipe
    logistic_params <- object$extras$logistic_params

    # XREG
    n_xregs  <- length(object$models$model_1$extra_regressors)
    xreg_tbl <- bake_xreg_recipe(xreg_recipe, new_data, format = "tbl")
    if (n_xregs > 0) {
        # Fits from before regressors were renamed keep their names
        xreg_nms <- prophet_xreg_names(names(xreg_tbl))
        if (all(xreg_nms %in% names(model$extra_regressors))) names(xreg_tbl) <- xreg_nms
    }

    # Construct Future Frame
    df <- tibble::tibble(
        ds = idx_future
    )
    if (n_xregs > 0) {
        df <- df %>%
            dplyr::bind_cols(xreg_tbl, .name_repair = "minimal")
    }
    if (logistic_params$growth == "logistic") {
        df$cap   <- logistic_params$logistic_cap
        df$floor <- logistic_params$logistic_floor
    }


    # PREDICTIONS
    preds <- prophet_predict_yhat(model, df)

    return(preds)

}
