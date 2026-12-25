# FCFLOW RESIDUALS TESTS ----

#' Apply Statistical Tests to Residuals
#'
#' This is a convenience function to calculate some statistical tests on the residuals models. Currently, the
#' following statistics are calculated: the shapiro.test to check the normality of the residuals, the box-pierce
#' and ljung-box tests and the durbin watson test to check the autocorrelation of the residuals. The
#' Shapiro-Wilk, Box-Pierce and Ljung-Box columns are p-values. The Durbin-Watson column is the test
#' statistic, not a p-value.
#'
#'
#' @param object A `tibble` extracted from fcflow::fc_residuals().
#' @param new_data A `tibble` to predict and calculate residuals on.
#'  If provided, overrides any calibration data.
#' @param lag The statistic will be based on lag autocorrelation coefficients. Default: 1
#'   (Applies to Box-Pierce, Ljung-Box, and Durbin-Watson Tests)
#' @param fitdf Number of degrees of freedom to be subtracted. Default: 0
#'   (Applies Box-Pierce and Ljung-Box Tests)
#' @param ... Passed to [fc_calibrate()] when `object` is a Model Table
#'  and `new_data` is provided: only `id` and `quiet`. Other arguments are
#'  ignored with a warning, and so are `id` and `quiet` when nothing is
#'  calibrated.
#'
#' @details
#'
#' __Shapiro-Wilk Test__
#'
#' The Shapiro-Wilk tests the Normality of the residuals.
#' The Null Hypothesis is that the residuals are normally distributed.
#' A low P-Value below a given significance level indicates the values are NOT Normally Distributed.
#'
#' If the __p-value > 0.05 (good)__, this implies that the distribution
#' of the data are not significantly different from normal distribution.
#' In other words, we can assume the normality.
#'
#' __Box-Pierce and Ljung-Box Tests Tests__
#'
#' The Ljung-Box and Box-Pierce tests are methods that test for the absense
#' of autocorrelation in residuals. A low p-value below a given significance level
#' indicates the values are autocorrelated.
#'
#' If the __p-value > 0.05 (good)__, this implies that the residuals
#' of the data are are independent.
#' In other words, we can assume the residuals are not autocorrelated.
#'
#' For more information about the parameters associated with the Box Pierce and Ljung Box tests check
#' ?Box.Test
#'
#' __Durbin-Watson Test__
#'
#' The Durbin-Watson test is a method that tests for the absense of autocorrelation in residuals.
#' The Durbin Watson test reports a test statistic, with a value from 0 to 4, where:
#'
#'  * __2 is no autocorrelation (good)__
#'  * From 0 to <2 is positive autocorrelation (common in time series data)
#'  * From >2 to 4 is negative autocorrelation (less common in time series data)
#'
#' The residuals are centered at their mean first, so a constant forecast bias
#' does not lower the statistic.
#'
#' __Several Time Series__
#'
#' When the residuals have an id column (from `fc_calibrate(id = ...)`),
#' each series is tested on its own and the result has one row per model and id.
#' The id column is the one that [fc_residuals()] records, so columns
#' added to the residuals afterwards do not split the series. For residuals
#' built another way, or when the recorded id column was renamed or removed,
#' character or factor columns that vary within a model are taken as ids.
#' A numeric id, such as a store number, is found only under its recorded name.
#' When it was renamed, the warning about pooled series names the missing column.
#' The record is an attribute of the residuals. `dplyr::group_by()` and ungrouped
#' dplyr verbs keep it, but verbs on grouped residuals, such as `mutate()`,
#' `filter()` or `arrange()`, and `ungroup()` drop it. A numeric id is then not
#' found, and its series are pooled.
#' Within each model and series the residuals are put in `.index` order.
#' Repeated timestamps within a model, or within a model and id, show that the
#' residuals come from several series. They are then tested as one sequence in
#' their row order, so that each series stays in one piece, and a warning says so.
#'
#' @seealso
#' [stats::shapiro.test()], [stats::Box.test()]
#'
#' @return A tibble with one row per model, or per model and id when the residuals
#'  have an id column. `shapiro_wilk`, `box_pierce` and `ljung_box` are p-values;
#'  `durbin_watson` is the Durbin-Watson statistic.
#'
#' @examples
#' library(dplyr)
#' library(timetk)
#' library(parsnip)
#' library(rsample)
#'
#' # Data
#' m750 <- m4_monthly %>% filter(id == "M750")
#'
#' # Split Data 90/10
#' splits <- initial_time_split(m750, prop = 0.9)
#'
#' # --- MODELS ---
#'
#' # Model 1: auto_arima ----
#' model_fit_arima <- arima_reg() %>%
#'     set_engine(engine = "auto_arima") %>%
#'     fit(value ~ date, data = training(splits))
#'
#'
#' # ---- MODEL TABLE ----
#'
#' models_tbl <- fc_table(
#'     model_fit_arima
#' )
#'
#' # ---- RESIDUALS ----
#'
#' # In-Sample
#' models_tbl %>%
#'     fc_calibrate(new_data = training(splits)) %>%
#'     fc_residuals() %>%
#'     fc_residuals_test()
#'
#' # Out-of-Sample
#' models_tbl %>%
#'     fc_calibrate(new_data = testing(splits)) %>%
#'     fc_residuals() %>%
#'     fc_residuals_test()
#'
#'
#' @name fc_residuals_test
NULL

#' @export
#' @rdname fc_residuals_test
fc_residuals_test <- function(object,
                                      new_data = NULL,
                                      lag = 1,
                                      fitdf = 0,
                                      ...) {

    if (!is_residuals(object)) {
        if (is.null(new_data)) {
            rlang::abort("Object must be extracted from fc_residuals() or include 'new_data'.")
        }
    }

    whole <- function(x, min) {
        is.numeric(x) && length(x) == 1 && is.finite(x) && x >= min && x == trunc(x)
    }
    if (!whole(lag, 1)) rlang::abort("`lag` must be one whole number of 1 or more.")
    if (!whole(fitdf, 0)) rlang::abort("`fitdf` must be one whole number of 0 or more.")
    if (fitdf >= lag) {
        rlang::abort(c(
            paste0("`lag` (", lag, ") must be larger than `fitdf` (", fitdf, ")."),
            i = "The Box-Pierce and Ljung-Box tests have `lag - fitdf` degrees of freedom."
        ))
    }

    UseMethod("fc_residuals_test")
}

#' @export
fc_residuals_test.default <- function(object,
                                              new_data = NULL,
                                              lag = 1,
                                              fitdf = 0,
                                              ...) {
    rlang::abort(stringr::str_glue("Received an object of class: {class(object)[1]}. Expected an object of class:\n 1. 'tbl_df' - A tibble extracted from fc_residuals()."))
}


#' @export
fc_residuals_test.tbl_df <- function(object,
                                             new_data = NULL,
                                             lag = 1,
                                             fitdf = 0,
                                             ...) {

    if (is_residuals(object) & !is.null(new_data)) {

        message(stringr::str_glue('Using {ifelse(deparse(substitute(object)) == ".", "lhs tibble", deparse(substitute(object)))} to calculate p-values. Cannot calibrate new_data based on residuals tibble.'))

    }

    data <- object

    # A Model Table with new_data is calibrated, and fc_calibrate() takes
    # `id` and `quiet` from ...; a warning names the other arguments
    calibrates     <- !is.null(new_data) && !is_residuals(object)
    calibrate_args <- calibrate_dots(
        rlang::enquos(...),
        fn         = "fc_residuals_test",
        calibrates = calibrates,
        used       = c("id", "quiet"),
        when       = "With a Model Table and {.arg new_data}"
    )

    # Handle New Data ----
    if (calibrates) {

        data <- rlang::eval_tidy(rlang::quo(
            fc_calibrate(data, new_data = new_data, !!!calibrate_args)
        )) %>%
            fc_residuals()
    }

    # Description Storage ----

    .model_desc <- data %>%
                   dplyr::group_by(.model_id) %>%
                   dplyr::summarise(.model_desc = dplyr::first(.model_desc)) %>%
                   dplyr::ungroup()


    # Series ----

    # With an id column (calibration with `id`), each series is tested on its
    # own. Residuals are put in time order within each series. The warning
    # reads the attribute that records the id columns. The sort drops that
    # attribute, so the warning runs first.
    id_cols <- residuals_id_cols(data)
    warn_pooled_residuals(data, id_cols, "fc_residuals_test()")
    data    <- arrange_residuals_by_index(data, id_cols)

    # Residuals  Tests Extraction ----

    # Each test returns NA instead of stopping the whole table when a model's
    # residuals are unusable (failed model, too few or too many values).
    ret <- data %>%
        dplyr::select(.model_id, dplyr::all_of(id_cols), .residuals) %>%
        dplyr::group_by(.model_id, dplyr::across(dplyr::all_of(id_cols))) %>%
        tidyr::nest(..residual_rows = .residuals) %>%
        dplyr::ungroup()

    # Computed outside of mutate(), where an id column named like a local
    # variable or a test would replace it
    values   <- purrr::map(ret$..residual_rows, ".residuals")
    n_finite <- purrr::map_int(values, ~sum(is.finite(.x)))
    tests    <- list(
        shapiro_wilk  = purrr::map_dbl(values, ~shapiro_p_value(.x)),
        box_pierce    = purrr::map_dbl(values, ~box_p_value(.x, lag = lag, fitdf = fitdf, type = "Box-Pierce")),
        ljung_box     = purrr::map_dbl(values, ~box_p_value(.x, lag = lag, fitdf = fitdf, type = "Ljung-Box")),
        durbin_watson = purrr::map_dbl(values, ~durbin_watson_test(.x, lag = lag))
    )

    clash <- intersect(id_cols, names(tests))
    if (length(clash) > 0) {
        cli::cli_abort("The id column {.field {clash}} has the name of a test in the result of {.fn fc_residuals_test}. Rename it before calibrating.")
    }

    ret <- dplyr::select(ret, -"..residual_rows")
    ret[names(tests)] <- tests

    no_shapiro <- n_finite < 3 | n_finite > 5000
    if (any(no_shapiro)) {
        rlang::inform(paste0(
            "shapiro_wilk is NA for model(s) ", paste(unique(ret$.model_id[no_shapiro]), collapse = ", "),
            ": shapiro.test() accepts 3 to 5000 residuals."
        ))
    }

    # Recombine Description ----

    ret <- ret %>%
           dplyr::inner_join(.model_desc, by = '.model_id') %>%
           dplyr::relocate(.model_desc, .after = '.model_id')


    return(ret)
}


# SAFE TEST P-VALUES ----

shapiro_p_value <- function(x) {
    x <- as.numeric(x)
    x <- x[is.finite(x)]
    if (length(x) < 3 || length(x) > 5000) return(NA_real_)
    tryCatch(stats::shapiro.test(x)$p.value, error = function(e) NA_real_)
}

box_p_value <- function(x, lag, fitdf, type) {
    x <- as.numeric(x)
    x[!is.finite(x)] <- NA
    if (sum(!is.na(x)) <= lag) return(NA_real_)
    tryCatch(
        stats::Box.test(x, lag = lag, type = type, fitdf = fitdf)$p.value,
        error = function(e) NA_real_
    )
}


# DURBIN-WATSON ----

# Residuals are centered first, so a constant forecast bias does not read as
# autocorrelation.
durbin_watson_test <- function(x, lag = 1) {

    x <- as.numeric(x)
    x[!is.finite(x)] <- NA
    if (sum(!is.na(x)) <= lag) return(NA_real_)

    # Missing residuals at the ends, such as the first season of a seasonal
    # model, are not part of the series
    x <- x[min(which(!is.na(x))):max(which(!is.na(x)))]

    x <- x - mean(x, na.rm = TRUE)

    # Means instead of sums: a missing residual inside the series removes one term from the
    # denominator, but up to two from the numerator. Without missing values
    # this is the usual ratio of sums.
    n      <- length(x)
    sq_dif <- (x - timetk::lag_vec(x, lag = lag))^2
    if (all(is.na(sq_dif))) return(NA_real_)
    (mean(sq_dif, na.rm = TRUE) * (n - lag)) / (mean(x^2, na.rm = TRUE) * n)

}


# SERIES IN RESIDUALS ----

# Id columns of a residuals tibble: columns added by calibration with `id`.
# fc_residuals() records them in the "fc_id_cols" attribute.
# group_by() and ungrouped dplyr verbs keep it. Verbs on grouped data, such as
# mutate(), filter() or arrange(), and ungroup() drop it. For a residuals
# tibble built another way, without the attribute, or when a recorded id
# column was renamed or removed, the ids are character or factor columns that
# vary within a model. Numeric columns added for inspection and
# table-level extras such as a list column of resampling results are not ids.
residuals_id_cols <- function(data) {

    ids <- attr(data, "fc_id_cols", exact = TRUE)
    if (!is.null(ids) && all(ids %in% names(data))) return(ids)

    known <- c(".model_id", ".model", ".model_desc", ".type", ".index",
               ".actual", ".prediction", ".residuals")
    extra <- setdiff(names(data), known)

    model_key <- if (".model_id" %in% names(data)) data$.model_id else rep(1L, nrow(data))

    is_id <- purrr::map_lgl(extra, function(col) {
        x <- data[[col]]
        if (!(is.character(x) || is.factor(x)) || length(x) == 0) return(FALSE)
        any(tapply(as.character(x), model_key, function(v) length(unique(v)) > 1))
    })

    extra[is_id]
}

# Sorts residuals by .index within each model and series. The sort is stable.
# A group with repeated timestamps holds several series (no id, or an id that
# does not identify single series). Sorting it by .index would interleave
# those series, so it keeps its row order.
arrange_residuals_by_index <- function(data, id_cols = character()) {
    if (!".index" %in% names(data) || nrow(data) == 0) return(data)

    key_cols <- intersect(c(".model_id", ".model_desc", id_cols), names(data))
    pooled   <- residual_rows_pooled(data, key_cols)

    sort_key <- xtfrm(data$.index)
    sort_key[pooled] <- which(pooled)

    data %>%
        dplyr::group_by(dplyr::across(dplyr::all_of(key_cols))) %>%
        dplyr::arrange(!!sort_key, .by_group = TRUE) %>%
        dplyr::ungroup()
}

# For each row, whether its group (rows with the same values in key_cols) has
# repeated timestamps
residual_rows_pooled <- function(data, key_cols) {
    group_id <- data %>%
        dplyr::group_by(dplyr::across(dplyr::all_of(key_cols))) %>%
        dplyr::group_indices()
    repeated <- duplicated(data.frame(group_id = group_id, index = data$.index))
    group_id %in% group_id[repeated]
}

# Repeated timestamps within a model, or within a model and id, mean that
# several series were pooled into one residual sequence.
warn_pooled_residuals <- function(data, id_cols, fn_name) {

    if (!".index" %in% names(data) || nrow(data) == 0) return(invisible(FALSE))

    key_cols <- intersect(c(".model_id", id_cols), names(data))
    pooled   <- residual_rows_pooled(data, key_cols)

    if (!any(pooled)) return(invisible(FALSE))

    groups <- if (length(key_cols) > 0) {
        unique(do.call(paste, c(
            lapply(key_cols, function(col) as.character(data[[col]][pooled])),
            sep = " / "
        )))
    } else {
        "1"
    }
    key_label <- paste(c(if (".model_id" %in% key_cols || length(key_cols) == 0) "model", id_cols), collapse = " / ")

    # An id column recorded by fc_residuals() that is no longer in the
    # data (renamed, or suffixed by a join) and that the fallback in
    # residuals_id_cols() did not replace, for example a numeric id
    recorded <- attr(data, "fc_id_cols", exact = TRUE)
    lost_ids <- setdiff(recorded, names(data))

    hint <- if (length(lost_ids) > 0 && length(id_cols) < length(recorded)) {
        paste0(
            "The id column ", paste0("`", lost_ids, "`", collapse = ", "),
            " recorded by `fc_residuals()` is no longer in the residuals. ",
            "Keep its name, or use a character or factor id column, to get results for each series."
        )
    } else if (length(id_cols) > 0) {
        "The id does not identify single time series. Calibrate with an `id` that does to get results for each series."
    } else {
        "Calibrate with `fc_calibrate(id = ...)` to get results for each series."
    }

    rlang::warn(c(
        paste0(
            fn_name, ": Residuals of ", key_label, " ", paste(groups, collapse = ", "),
            " have repeated timestamps, so several time series are treated as one sequence in their row order."
        ),
        "i" = hint
    ))

    invisible(TRUE)
}
