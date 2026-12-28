# NESTED TEST ACCURACY / TEST FORECAST / ERROR REPORTING ----

#' Extract results from a Nested Model Table
#'
#' @description
#' Get the results that [fc_nested_fit()], [fc_nested_select_best()] and
#' [fc_nested_refit()] log in a Nested Model Table, or the models and data of one
#' time series.
#'
#' @param object A Nested Model Table. `extract_nested_error_report()` and
#'  `extract_nested_warning_report()` also take a result of [fc_nested_forecast()].
#'  The two split functions also take data from [split_nested_timeseries()].
#' @param .include_actual `TRUE` (default) includes the actual data in the
#'  forecast. `FALSE` returns the predictions only.
#' @param .id_subset A vector of ids to return forecasts for. `NULL` (default)
#'  returns all ids.
#' @param .row_id The row number of the time series in the nested data. Default: 1.
#'
#' @return
#' A tibble, or `NULL` when the step that logs the result has not run:
#'
#' - `extract_nested_test_accuracy()` and `extract_nested_test_forecast()`: the accuracy
#'   and forecast on the test splits, from the fit.
#' - `extract_nested_best_model_report()`: the best model per id with its accuracy.
#' - `extract_nested_future_forecast()`: the forecast of `.future_data`, from the refit.
#' - `extract_nested_error_report()` and `extract_nested_warning_report()`: the errors
#'   and warnings of the last fit or refit.
#' - `extract_nested_fc_table()`: the Model Table of one time series, with its id.
#' - `extract_nested_train_split()` and `extract_nested_test_split()`: the training
#'   and testing rows of one time series.
#'
#' @details
#' `extract_nested_error_report()` returns one row per failed model and stage, with
#' the id column, `.model_id`, `.model_desc`, `.stage` and `.error_desc`.
#' The stage is `"fit"`, `"calibration"`, `"accuracy"` or `"test_forecast"` after
#' [fc_nested_fit()], `"fit"` or `"future_forecast"` after [fc_nested_refit()], and
#' `"forecast"` for a result of [fc_nested_forecast()].
#'
#' `extract_nested_warning_report()` returns one row per warning, with the text in
#' `.warning_desc`. `.model_id` is `NA` for a warning of a step that runs all models of
#' an id together.
#'
#' The logs cover the series in the table: after `dplyr::filter()`, they leave out the others.
#'
#' @name log_extractors

#' @export
#' @rdname log_extractors
extract_nested_test_accuracy <- function(object) {
    ret <- logged_rows(object, "accuracy_tbl")
    if (is.null(ret)) return(NULL)
    record_numeric_ids(ret, attr(object, "id"))
}

#' @export
#' @rdname log_extractors
extract_nested_test_forecast <- function(object, .include_actual = TRUE, .id_subset = NULL) {

    ret <- logged_rows(object, "test_forecast_tbl")
    if (!is.null(ret) && !is.null(.id_subset)) {
        warn_unknown_ids(.id_subset, object[[attr(object, "id")]], ".id_subset")
    }

    fit_col       <- attr(object, 'fit_column')
    time_elapsed  <- attr(object, 'time_elapsed')
    error_tbl     <- attr(object, 'error_tbl')
    conf_interval <- attr(object, 'conf_interval')
    conf_method   <- attr(object, 'conf_method')
    if (is.null(conf_method)) {conf_method <- "conformal_default"}


    if (!is.null(ret)) {
        ret <- fcast_extract(
            fcast_tbl       = ret,
            .include_actual = .include_actual,
            .id_subset      = .id_subset,
            .id_text        = attr(object, "id")
        )

        # STRUCTURE

        class(ret) <- c("fc_nested_forecast_tbl", class(ret))

        attr(ret, "fit_column")       <- fit_col
        attr(ret, "conf_interval")    <- conf_interval
        attr(ret, "conf_method")      <- conf_method
        attr(ret, "error_tbl")        <- error_tbl
        attr(ret, "time_elapsed")     <- time_elapsed
    }

    return(ret)

}

#' @export
#' @rdname log_extractors
extract_nested_error_report <- function(object) {
    logged_rows(object, "error_tbl")
}

#' @export
#' @rdname log_extractors
extract_nested_warning_report <- function(object) {
    ret <- logged_rows(object, "warning_tbl")
    if (is.null(ret)) return(NULL)
    dplyr::select(ret, -dplyr::any_of(".class"))
}

#' @export
#' @rdname log_extractors
extract_nested_best_model_report <- function(object) {
    ret <- logged_rows(object, "best_selection_tbl")
    if (is.null(ret)) return(NULL)
    record_numeric_ids(ret, attr(object, "id"))
}

#' @export
#' @rdname log_extractors
extract_nested_future_forecast <- function(object, .include_actual = TRUE, .id_subset = NULL) {

    ret <- logged_rows(object, "future_forecast_tbl")
    if (!is.null(ret) && !is.null(.id_subset)) {
        warn_unknown_ids(.id_subset, object[[attr(object, "id")]], ".id_subset")
    }

    fit_col       <- attr(object, 'fit_column')
    time_elapsed  <- attr(object, 'time_elapsed')
    error_tbl     <- attr(object, 'error_tbl')
    conf_interval <- attr(object, 'conf_interval')
    conf_method   <- attr(object, 'conf_method')
    if (is.null(conf_method)) {conf_method <- "conformal_default"}

    if (!is.null(ret)) {
        ret <- fcast_extract(
            fcast_tbl       = ret,
            .include_actual = .include_actual,
            .id_subset      = .id_subset,
            .id_text        = attr(object, "id")
        )

        # STRUCTURE

        class(ret) <- c("fc_nested_forecast_tbl", class(ret))

        attr(ret, "fit_column")       <- fit_col
        attr(ret, "conf_interval")    <- conf_interval
        attr(ret, "conf_method")      <- conf_method
        attr(ret, "error_tbl")        <- error_tbl
        attr(ret, "time_elapsed")     <- time_elapsed
    }

    return(ret)
}

#' @export
#' @rdname log_extractors
extract_nested_fc_table <- function(object, .row_id = 1) {
    id_text <- nested_id_text(object)
    object %>%
        dplyr::slice(.env$.row_id) %>%
        dplyr::select(dplyr::all_of(c(id_text, ".model_tables"))) %>%
        tidyr::unnest(.model_tables)
}


#' @export
#' @rdname log_extractors
extract_nested_train_split <- function(object, .row_id = 1) {

    actual_data <- object$.actual_data[[.row_id]]
    split_list  <- object$.splits[[.row_id]]

    actual_data %>% dplyr::slice(.env$split_list$idx_train)
}

#' @export
#' @rdname log_extractors
extract_nested_test_split <- function(object, .row_id = 1) {

    actual_data <- object$.actual_data[[.row_id]]
    split_list  <- object$.splits[[.row_id]]

    actual_data %>% dplyr::slice(.env$split_list$idx_test)
}


# HELPERS ----

# A log of a Nested Model Table, for the series that are still in the table. The
# logs are attributes, so dplyr::filter() leaves them as they were. A result of
# fc_nested_forecast() has no rows for a series that failed, so its logs are
# returned whole.
logged_rows <- function(object, name) {
    ret     <- attr(object, name)
    id_text <- attr(object, "id")
    if (!is.data.frame(ret) || !".model_tables" %in% names(object) || is.null(id_text) ||
        !id_text %in% names(object) || !id_text %in% names(ret)) return(ret)
    keep <- ret[[id_text]] %in% object[[id_text]]
    if (all(keep)) ret else dplyr::filter(ret, .env$keep)
}

# Warns about ids in `id_subset` that a nested table does not have
warn_unknown_ids <- function(id_subset, ids, arg) {
    unknown <- setdiff(refit_key_string(id_subset), refit_key_string(ids))
    if (length(unknown) > 0) {
        rlang::warn(paste0(
            "`", arg, "` has ids that are not in the table: ",
            paste(utils::head(unknown, 5), collapse = ", "), if (length(unknown) > 5) ", ...", "."
        ), class = "fc_unknown_ids")
    }
    invisible(NULL)
}

fcast_extract <- function(fcast_tbl, .include_actual = TRUE, .id_subset = NULL, .id_text = NULL) {

    ret <- fcast_tbl

    if (all(c(".key", .id_text) %in% names(ret))) {

        actual_tbl <- NULL
        if (!.include_actual) {
            ret <- ret %>%
                dplyr::filter(.key != "actual")
        }

        if (!is.null(.id_subset)) {
            ret <- ret %>%
                dplyr::filter(!! rlang::sym(.id_text) %in% .env$.id_subset)
        }

    }

    return(ret)
}
