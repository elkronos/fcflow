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
#' @name log_extractors

#' @export
#' @rdname log_extractors
extract_nested_test_accuracy <- function(object) {
    attr(object, "accuracy_tbl")
}

#' @export
#' @rdname log_extractors
extract_nested_test_forecast <- function(object, .include_actual = TRUE, .id_subset = NULL) {

    ret <- attr(object, "test_forecast_tbl")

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
    attr(object, "error_tbl")
}

#' @export
#' @rdname log_extractors
extract_nested_warning_report <- function(object) {
    ret <- attr(object, "warning_tbl")
    if (is.null(ret)) return(NULL)
    dplyr::select(ret, -dplyr::any_of(".class"))
}

#' @export
#' @rdname log_extractors
extract_nested_best_model_report <- function(object) {
    attr(object, "best_selection_tbl")
}

#' @export
#' @rdname log_extractors
extract_nested_future_forecast <- function(object, .include_actual = TRUE, .id_subset = NULL) {

    ret <- attr(object, "future_forecast_tbl")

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
