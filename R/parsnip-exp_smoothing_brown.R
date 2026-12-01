# BROWN ----
#
# Brown's double exponential smoothing (the "brown" engine of exp_smoothing()).
# One weight alpha smooths the series twice:
#   S1[t] = alpha * y[t] + (1 - alpha) * S1[t - 1]
#   S2[t] = alpha * S1[t] + (1 - alpha) * S2[t - 1]
# and the two smoothed series give the level and slope at t:
#   level[t] = 2 * S1[t] - S2[t]
#   slope[t] = alpha / (1 - alpha) * (S1[t] - S2[t])
# The forecast h steps after t is level[t] + h * slope[t]. This is Holt's
# linear method with level weight alpha * (2 - alpha) and trend weight
# alpha / (2 - alpha). The fit computes the states in Holt's error-correction
# form, which keeps its precision for any alpha in (0, 1); the alpha search
# runs the two smoothed series, whose grid stays within [0.001, 0.999]. Both
# run on the series minus its first value, so a large level costs no
# precision.

#' Low-Level Brown double exponential smoothing function
#'
#' Fits Brown's double exponential smoothing for the "brown" engine of
#' [exp_smoothing()]: one weight `alpha` smooths the series twice, and the two
#' smoothed series give a level and a linear trend. Forecasts continue the
#' last level and slope.
#'
#' The state at the first observation is a level and a slope, set by `init`:
#' - "regression" (default): the least-squares line through the first
#'   `init_k` observations (all of them when there are fewer); the level is
#'   the line's value at the first observation and the slope is its slope.
#' - "first": the level is the first observation and the slope is the
#'   difference of the first two.
#'
#' The smoothing then updates the state with each later observation.
#'
#' When `alpha` is `NULL` it is searched: the value of the grid 0.001, 0.002,
#' ..., 0.999 with the smallest sum of squared `lead`-step-ahead in-sample
#' errors (the smallest such value on ties). When no scored error depends on
#' alpha, because the series is too short (fewer than `lead + 2`
#' observations, or `lead + 3` when the first two observations set the start:
#' `init = "first"` or a line through two points), alpha is 0.5.
#'
#' @param x A data frame of predictors. Only its date or date-time column is
#'  used; every row needs a date, and the dates must increase from row to row,
#'  without repeats. Other columns (external regressors) are ignored.
#' @param y A numeric vector of values to fit, in date order, without missing
#'  values.
#' @param period Seasonal period used only to tell calendars whose gaps recur
#'  in every season (business days, intraday sessions) from missing periods.
#'  "auto" (default) uses the frequency that [timetk::tk_get_frequency()]
#'  finds.
#' @param alpha The smoothing weight, a single number strictly between 0 and 1,
#'  or `NULL` to search it.
#' @param init How to set the level and slope at the first observation:
#'  "regression" or "first" (see Details).
#' @param init_k The number of first observations the "regression" start uses,
#'  a whole number of at least 2 (and at most `.Machine$integer.max`).
#' @param lead The forecast horizon, in steps, of the in-sample errors that the
#'  search of `alpha` minimises, a whole number of at least 1 (and at most
#'  `.Machine$integer.max`). The stored fitted values are one step ahead
#'  whatever `lead` is.
#' @param ... Not used. Any argument here, such as a misspelled engine
#'  argument, gives a warning.
#'
#' @return A `brown_fit_impl` bridge (see [new_fc_bridge()]). Its model holds
#'  `alpha`, whether it was fixed, the final level, slope and smoothed series,
#'  the start settings and state, `lead`, the sum of squared `lead`-step
#'  in-sample errors (`sse`) and the number of observations. Its data hold the
#'  one-step fitted values (`NA` for the first observation).
#'
#' @references Brown, R. G. (1963). Smoothing, Forecasting and Prediction of
#'  Discrete Time Series. Prentice-Hall.
#'
#' @keywords internal
#' @export
brown_fit_impl <- function(x, y, period = "auto", alpha = NULL,
                           init = c("regression", "first"), init_k = 10L, lead = 1L, ...) {

    call <- rlang::current_env()

    # ARGUMENTS
    init   <- brown_check_init(init, call = call)
    alpha  <- brown_check_alpha(alpha, call = call)
    init_k <- brown_check_count(init_k, "init_k", min = 2L, call = call)
    lead   <- brown_check_count(lead, "lead", min = 1L, call = call)
    engine_dots(
        rlang::enquos(...), fn = "brown_fit_impl", engine = "brown", model = "exp_smoothing",
        takes = "which takes {.arg period}, {.arg init}, {.arg init_k} and {.arg lead}.",
        call = call
    )

    # INDEX
    index_tbl <- parse_index_from_data(x)
    idx_col   <- names(index_tbl)
    idx       <- timetk::tk_index(index_tbl)

    # OUTCOME AND DATES
    y <- as.numeric(y)
    brown_check_outcome(y, call = call)
    brown_check_order(idx, call = call)
    brown_check_periods(idx, period, call = call)

    # FIT
    # External regressors are not used: the model sees the outcome only.
    model  <- brown_fit(y, alpha = alpha, init = init, init_k = init_k, lead = lead)
    fitted <- model$fitted
    model$fitted <- NULL

    new_fc_bridge(
        class  = "brown_fit_impl",
        models = list(model_1 = model),
        data   = tibble::tibble(
            !! idx_col := idx,
            .actual     = y,
            .fitted     = fitted,
            .residuals  = y - fitted
        ),
        extras = NULL,
        # The weight in brackets, as SNAIVE and WINDOW FUNC show their period
        desc   = sprintf("BROWN [%s]", brown_format_alpha(model$alpha))
    )
}

#' @export
print.brown_fit_impl <- function(x, ...) {
    model <- x$models$model_1
    start <- if (model$n == 1) {
        "the only observation, no slope"
    } else if (model$init == "regression") {
        sprintf("line through the first %d observations", min(model$init_k, model$n))
    } else {
        "first two observations"
    }
    cat(x$desc, "\n", sep = "")
    cat("---\n")
    cat("alpha: ", format(model$alpha, digits = 15),
        if (model$alpha_fixed) " (fixed)" else " (searched)", "\n", sep = "")
    cat("start: ", start, "\n", sep = "")
    cat("level: ", format(model$level, digits = 6), ", slope: ", format(model$slope, digits = 6), "\n", sep = "")
    cat("observations: ", model$n, ", SSE of ", model$lead, "-step errors: ",
        format(model$sse, digits = 6), "\n", sep = "")
    invisible(x)
}

#' @export
predict.brown_fit_impl <- function(object, new_data, ...) {
    brown_predict_impl(object, new_data, ...)
}

#' Bridge prediction function for Brown double exponential smoothing models
#'
#' Forecasts `nrow(new_data)` steps after the last training observation: the
#' last level plus the number of steps times the last slope.
#'
#' @param object A `brown_fit_impl` bridge, the `fit` element of a fitted
#'  model.
#' @param new_data A data frame with one row per forecast step.
#' @param ... Not used.
#'
#' @keywords internal
#' @export
brown_predict_impl <- function(object, new_data, ...) {
    model <- object$models$model_1
    model$level + model$slope * seq_len(nrow(new_data))
}


# FIT ----

# Grid of the alpha search
brown_alpha_grid <- seq_len(999) / 1000

# The weight as the model description shows it: 3 decimals, or more (up to
# 16) when 3 would round a valid alpha to 0 or 1, then significant digits.
brown_format_alpha <- function(alpha) {
    for (d in 3:16) {
        r <- round(alpha, d)
        if (r > 0 && r < 1) {
            return(sprintf("%.*f", d, r))
        }
    }
    format(alpha, digits = 3)
}

# Fit Brown's method to a series without missing values. Returns the model
# list stored in the bridge, plus the one-step fitted values.
brown_fit <- function(y, alpha, init, init_k, lead) {
    # Adding a constant to y adds it to the level (and to S1 and S2) and
    # changes no slope or error. Fit the series minus its first value, so that
    # the errors and the search do not lose digits to a large level (a
    # cumulative counter, a large total that changes in small units), and add
    # the shift back to the stored level, smoothed series and fitted values.
    shift <- y[1]
    y     <- y - shift
    n     <- length(y)
    start <- brown_start(y, init = init, init_k = init_k)
    fixed <- !is.null(alpha)

    if (!fixed) {
        # The state at the first observation does not depend on alpha. When the
        # first two observations set it, neither does the state at the second.
        two_point <- n >= 2 && (init == "first" || min(init_k, n) == 2L)
        first_free <- if (two_point) 3L else 2L
        alpha <- if (n - lead >= first_free) {
            brown_search_alpha(y, start, lead)
        } else {
            0.5
        }
    }

    st <- brown_states(y, alpha, start)

    # Sum of squared lead-step in-sample errors (forecast origins 1 to n - lead)
    origin <- seq_len(max(n - lead, 0L))
    sse <- if (length(origin) > 0) {
        sum((y[origin + lead] - (st$level[origin] + lead * st$slope[origin]))^2)
    } else {
        NA_real_
    }

    list(
        alpha       = alpha,
        alpha_fixed = fixed,
        level       = st$level[n] + shift,
        slope       = st$slope[n],
        s1          = st$s1[n] + shift,
        s2          = st$s2[n] + shift,
        init        = init,
        init_k      = init_k,
        init_level  = start[["level"]] + shift,
        init_slope  = start[["slope"]],
        lead        = lead,
        sse         = sse,
        n           = n,
        fitted      = c(NA_real_, st$level[-n] + st$slope[-n] + shift)
    )
}

# Level and slope at the first observation
brown_start <- function(y, init, init_k) {
    n <- length(y)
    if (n == 1L) {
        return(c(level = y[1], slope = 0))
    }
    if (init == "first") {
        return(c(level = y[1], slope = y[2] - y[1]))
    }
    # Least-squares line through the first k observations at times 1 to k.
    # Its value at time 1 (not its intercept at time 0) is the level at the
    # first observation.
    k     <- min(init_k, n)
    t     <- seq_len(k)
    yk    <- y[t]
    tbar  <- mean(t)
    ybar  <- mean(yk)
    slope <- sum((t - tbar) * (yk - ybar)) / sum((t - tbar)^2)
    intercept <- ybar - slope * tbar
    c(level = intercept + slope, slope = slope)
}

# Level, slope and smoothed series at every observation, from the start level
# and slope at the first. The recursion runs in Holt's error-correction form,
# which is the same model: recovering the slope as alpha / (1 - alpha) times
# S1 - S2 loses precision when alpha is close to 1 (a difference of nearly
# equal numbers) or close to 0 (S1 and S2 far from the level). The smoothed
# series are derived from the level and slope.
brown_states <- function(y, alpha, start) {
    n       <- length(y)
    w       <- (1 - alpha) / alpha
    a_level <- alpha * (2 - alpha)
    a_slope <- alpha * alpha
    level   <- numeric(n)
    slope   <- numeric(n)
    level[1] <- start[["level"]]
    slope[1] <- start[["slope"]]
    for (t in seq_len(n)[-1]) {
        e        <- y[t] - (level[t - 1] + slope[t - 1])
        level[t] <- level[t - 1] + slope[t - 1] + a_level * e
        slope[t] <- slope[t - 1] + a_slope * e
    }
    list(
        level = level,
        slope = slope,
        s1    = level - w * slope,
        s2    = level - 2 * w * slope
    )
}

# The grid value of alpha with the smallest sum of squared lead-step in-sample
# errors. Runs the recursion of the two smoothed series for every grid value
# at once; on this grid the forecasts they give agree with those of the
# error-correction form in brown_states() to about 1e-12 (relative).
brown_search_alpha <- function(y, start, lead) {
    a   <- brown_alpha_grid
    w   <- (1 - a) / a
    s1  <- start[["level"]] - w * start[["slope"]]
    s2  <- start[["level"]] - 2 * w * start[["slope"]]
    b   <- a / (1 - a)
    one_minus <- 1 - a
    sse <- numeric(length(a))
    for (t in seq_len(length(y) - lead)) {
        if (t > 1L) {
            s1 <- a * y[t] + one_minus * s1
            s2 <- a * s1 + one_minus * s2
        }
        e   <- y[t + lead] - ((2 * s1 - s2) + lead * (b * (s1 - s2)))
        sse <- sse + e * e
    }
    a[which.min(sse)]
}


# CHECKS ----

brown_check_init <- function(init, call = rlang::caller_env()) {
    choices <- c("regression", "first")
    if (identical(init, choices)) {
        return("regression")
    }
    if (!(is.character(init) && length(init) == 1 && init %in% choices)) {
        cli::cli_abort(
            c(
                "The {.val brown} engine argument {.arg init} must be {.val regression} or {.val first}.",
                x = "It is {.code {deparse1(init)}}."
            ),
            class = "fc_brown_args",
            call  = call
        )
    }
    init
}

brown_check_alpha <- function(alpha, call = rlang::caller_env()) {
    if (is.null(alpha)) {
        return(NULL)
    }
    valid <- is.numeric(alpha) && length(alpha) == 1 && !is.na(alpha) && alpha > 0 && alpha < 1
    if (!valid) {
        cli::cli_abort(
            c(
                "{.arg smooth_level} (alpha) of the {.val brown} engine must be a single number strictly between 0 and 1, or {.code NULL} to search it.",
                x = "It is {.code {deparse1(alpha)}}."
            ),
            class = "fc_brown_args",
            call  = call
        )
    }
    as.numeric(alpha)
}

brown_check_count <- function(value, arg, min, call = rlang::caller_env()) {
    max   <- .Machine$integer.max
    valid <- is.numeric(value) && length(value) == 1 && is.finite(value) &&
        value == round(value) && value >= min && value <= max
    if (!valid) {
        cli::cli_abort(
            c(
                "The {.val brown} engine argument {.arg {arg}} must be a whole number from {min} to {max}.",
                x = "It is {.code {deparse1(value)}}."
            ),
            class = "fc_brown_args",
            call  = call
        )
    }
    as.integer(value)
}

brown_check_outcome <- function(y, call = rlang::caller_env()) {
    n <- length(y)
    if (n == 0) {
        cli::cli_abort("The {.val brown} engine needs at least one observation.", class = "fc_brown_data", call = call)
    }
    n_na  <- sum(is.na(y))
    n_inf <- sum(is.infinite(y))
    if (n_na > 0) {
        cli::cli_abort(
            c(
                "The {.val brown} engine needs an outcome without missing values, but {n_na} of {n} value{?s} {cli::qty(n_na)}{?is/are} missing.",
                i = "Impute them before fitting, for example with {.fn timetk::ts_impute_vec}."
            ),
            class = c("fc_brown_missing_values", "fc_brown_data"),
            call  = call
        )
    }
    if (n_inf > 0) {
        cli::cli_abort(
            "The {.val brown} engine needs finite outcome values, but {n_inf} of {n} value{?s} {cli::qty(n_inf)}{?is/are} infinite.",
            class = "fc_brown_data",
            call  = call
        )
    }
    invisible(NULL)
}

# The recursion runs in row order, so every row needs a date and the dates
# must increase from row to row. Abort rather than drop or sort: a row without
# a date (a total row of a spreadsheet, a date that failed to parse) would
# still enter the recursion, repeated dates (a panel stacked without an id, a
# duplicated row) have no correct order, and in-sample calibration joins the
# stored fitted values by date.
brown_check_order <- function(idx, call = rlang::caller_env()) {
    n    <- length(idx)
    n_na <- sum(is.na(idx))
    if (n_na > 0) {
        cli::cli_abort(
            c(
                "The {.val brown} engine needs a date for every row, but {n_na} of {n} date{?s} {cli::qty(n_na)}{?is/are} missing.",
                i = "Remove the rows that have no date, or fill in their dates."
            ),
            class = c("fc_brown_dates", "fc_brown_data"),
            call  = call
        )
    }
    dates    <- idx
    repeated <- anyDuplicated(dates)
    back     <- which(diff(as.numeric(dates)) < 0)[1]
    if (repeated == 0 && is.na(back)) {
        return(invisible(NULL))
    }
    problems <- c(
        if (repeated > 0) c(x = "The dates repeat, the first at {.val {format(dates[repeated])}}."),
        if (!is.na(back)) c(x = "The rows are not in date order: {.val {format(dates[back + 1])}} comes after {.val {format(dates[back])}}.")
    )
    cli::cli_abort(
        c(
            "The {.val brown} engine needs one row per period, in date order.",
            problems,
            i = "Sort the rows by date, and fit one model per series (for example with {.fn fc_nested_fit})."
        ),
        class = c("fc_brown_dates", "fc_brown_data"),
        call  = call
    )
}

# Brown's method assumes one observation per period. Count the periods that
# the dates skip with the shared time step. Calendars that are regular in rows
# but not in calendar time (business days, 6-day weeks, intraday sessions,
# semi-monthly and dekadal data) follow row order, so their gaps are not
# missing periods (and missing rows cannot be told apart there).
brown_check_periods <- function(idx, period = "auto", call = rlang::caller_env()) {
    dates <- sort(unique(idx[!is.na(idx)]))
    if (length(dates) < 3 || !inherits(dates, c("Date", "POSIXct"))) {
        return(invisible(NULL))
    }
    if (!is.numeric(period)) {
        period <- tryCatch(
            timetk::tk_get_frequency(dates, period = period, message = FALSE),
            error = function(e) NULL
        )
    }
    step <- baseline_time_step(dates, period = period)
    if (identical(step$unit, "rows")) {
        return(invisible(NULL))
    }
    pos  <- time_horizon_index(dates, step)
    jump <- diff(pos)
    n_missing <- sum(jump[jump > 1] - 1)
    if (n_missing > 0) {
        after <- dates[which(jump > 1)[1]]
        cli::cli_abort(
            c(
                "The {.val brown} engine needs one observation per period, but the dates skip {n_missing} period{?s}.",
                x = "{n_missing} missing period{?s}, the first after {.val {format(after)}}.",
                i = "The formula interface of {.fn fit} drops rows with missing values, which also leaves gaps.",
                i = "Fill the gaps and impute their values first, for example with {.fn timetk::pad_by_time} and {.fn timetk::ts_impute_vec}."
            ),
            class = c("fc_brown_missing_periods", "fc_brown_data"),
            call  = call
        )
    }
    invisible(NULL)
}

# Arguments of exp_smoothing() that contradict Brown's model: a season,
# multiplicative components, damping or a separate trend weight. Unset values
# and "auto" pass, and so do the values that describe Brown's model.
brown_check_spec <- function(object, call = rlang::caller_env()) {
    args <- lapply(object$args, rlang::eval_tidy)

    is_text <- function(v, ...) is.character(v) && length(v) == 1 && tolower(v) %in% c(...)
    is_one  <- function(v) is.numeric(v) && length(v) == 1 && isTRUE(v == 1)
    fits_brown <- list(
        seasonal_period = function(v) is_text(v, "none") || is_one(v),
        error           = function(v) is_text(v, "additive"),
        trend           = function(v) is_text(v, "additive"),
        season          = function(v) is_text(v, "none"),
        damping         = function(v) is_text(v, "none") || is_one(v),
        smooth_trend    = function(v) FALSE,
        smooth_seasonal = function(v) FALSE
    )

    bad <- character()
    for (nm in intersect(names(fits_brown), names(args))) {
        v <- args[[nm]]
        # Unset, automatic, or a tuning placeholder that parsnip reports itself
        if (is.null(v) || is_text(v, "auto") || is.language(v)) next
        if (!fits_brown[[nm]](v)) {
            bad <- c(bad, paste0("`", nm, " = ", deparse1(v), "`"))
        }
    }

    if (length(bad) > 0) {
        rlang::abort(
            c(
                paste(
                    "The \"brown\" engine fits Brown's double exponential smoothing: additive errors,",
                    "a linear trend smoothed with the one weight `smooth_level`, no season and no damping."
                ),
                rlang::set_names(paste(bad, "contradicts this model."), rep("x", length(bad))),
                i = "Leave these arguments unset (or \"auto\"), or use the \"ets\" engine."
            ),
            class = "fc_brown_args",
            call  = call
        )
    }
    invisible(object)
}
