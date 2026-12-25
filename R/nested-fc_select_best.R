

# NESTED SELECT BEST ----

#' Select the best model for each time series
#'
#' @description
#' Keeps the model with the best test accuracy for each time series in a Nested Model
#' Table. Get the selection with [extract_nested_best_model_report()].
#'
#' @param object A Nested Model Table from [fc_nested_fit()]. A table you already
#'  selected from can lack the best model for the new metric, which is an error.
#' @param metric The metric to compare the models by: a metric column of
#'  [extract_nested_test_accuracy()]. With the default metric set of
#'  [fc_nested_fit()] you can use:
#'
#' - "rmse" (default)
#' - "mae"
#' - "mape"
#' - "mase"
#' - "smape"
#' - "rsq"
#'
#' @param minimize `NULL` (default) takes the direction from the metric set logged by
#'  [fc_nested_fit()]: it maximizes `"rsq"` and minimizes the error metrics. For a
#'  metric whose best value is zero, it selects the value closest to zero. Set
#'  `TRUE` to select the smallest value or `FALSE` to select the largest. A setting that
#'  contradicts the metric's direction gives a warning.
#' @param filter_test_forecasts `TRUE` (default) keeps only the forecasts of the best
#'  models in the test forecast log, and in the future forecast log if there is one. See
#'  [extract_nested_test_forecast()].
#'
#' @return The Nested Model Table with one model per time series. When models tie, it
#'  keeps the one with the lowest `.model_id`. A time series without a value for `metric`
#'  gets no model, and you get a warning.
#'
#' @export
fc_nested_select_best <- function(object, metric = "rmse", minimize = NULL,
                                         filter_test_forecasts = TRUE) {

    # CHECKS ----

    if (!inherits(object, "fc_nested_tbl")) rlang::abort("object must be a Nested Model Table. Try using `fc_nested_fit()`.")

    acc_tbl <- object %>%
        extract_nested_test_accuracy()

    if (is.null(acc_tbl)) {
        rlang::abort("Accuracy table is not found. Try using `fc_nested_fit()`.")
    }

    if (!metric[[1]] %in% names(acc_tbl)) {
        rlang::abort(stringr::str_glue("metric: {metric[[1]]} is not detected. Please review the accuracy table with `extract_nested_test_accuracy()`."))
    }

    if (!is.null(minimize) && !rlang::is_bool(minimize)) {
        rlang::abort("`minimize` must be `TRUE`, `FALSE` or `NULL`.")
    }

    # Handle inputs ----
    id_text <- attr(object, "id")
    id_expr <- rlang::sym(id_text)

    metric_expr <- rlang::sym(metric[[1]])

    # Lower scores are better
    direction <- if (is.null(minimize)) {
        metric_direction(attr(object, "metric_set"), metric[[1]])
    } else {
        suppressWarnings(
            metric_direction(attr(object, "metric_set"), metric[[1]]),
            classes = "fc_metric_direction_unknown"
        )
    }

    if (is.null(minimize)) {
        score_fun <- switch(
            direction,
            maximize = function(x) -x,
            zero     = function(x) abs(x),
            function(x) x
        )
    } else {
        if (direction %in% c("minimize", "maximize") && minimize != (direction == "minimize")) {
            rlang::warn(stringr::str_glue(
                "`minimize = {minimize}` contradicts metric `{metric[[1]]}`, ",
                "which is best when it is {if (direction == 'minimize') 'small' else 'large'}. ",
                "Using `minimize = {minimize}`. Omit `minimize` to use the metric's direction."
            ))
        }
        score_fun <- if (minimize) function(x) x else function(x) -x
    }

    best_score <- function(x) suppressWarnings(min(score_fun(x), na.rm = TRUE))

    # Select best from accuracy ----
    best_model_by_id_tbl <- acc_tbl %>%
        dplyr::group_by(!! id_expr) %>%

        dplyr::filter( score_fun(!! metric_expr) == best_score(!! metric_expr) ) %>%

        dplyr::slice(1) %>%
        dplyr::ungroup()

    # One row per id, as a plain tibble: a selection from `object` would keep
    # its class and every log in its attributes, and the report would store
    # them a second time
    best_model_by_id_tbl <- tibble::tibble(!! id_text := object[[id_text]]) %>%
        dplyr::left_join(
            best_model_by_id_tbl,
            by = c(id_text)
        )

    # Check for NA's
    any_missing <- any(is.na(best_model_by_id_tbl$.model_id))

    if (any_missing) {

        # Warn if any missing
        rlang::warn(
            stringr::str_glue("Best Model Selection: Some time series did not have a best local model. Review with `extract_nested_best_model_report()`.")
        )

        # if Model ID provided, fill missing with models
        # if (!is.null(fill_model_id)) {
        #
        #     fill_model_id
        #
        #     best_model_by_id_tbl <- best_model_by_id_tbl %>%
        #         replace_na(replace = list(
        #             .model_id   = fill_model_id[1],
        #             .model_desc = "NULL"
        #         ))
        # }

    }



    # # Use best overall ----
    #
    # if (any_missing && use_best_overall_on_error) {
    #
    #     best_overall_tbl <- best_model_by_id_tbl %>%
    #         dplyr::count(.model_id, .model_desc, sort = TRUE) %>%
    #         dplyr::slice(1)
    #
    #     model_id_best_overall <- best_overall_tbl %>%
    #         dplyr::pull(.model_id)
    #
    #     model_desc_best_overall <- best_overall_tbl %>%
    #         dplyr::pull(.model_desc)
    #
    #     if (!is.na(model_id_best_overall)) {
    #         best_model_by_id_tbl <- best_model_by_id_tbl %>%
    #             replace_na(replace = list(
    #                 .model_id   = model_id_best_overall,
    #                 .model_desc = model_desc_best_overall
    #             ))
    #     }
    #
    # }

    # An earlier selection leaves one model per id in the tables, while the
    # accuracy log still lists all of them
    available <- purrr::map(object$.model_tables, ".model_id")
    chosen    <- best_model_by_id_tbl$.model_id
    dropped   <- !is.na(chosen) & !purrr::map2_lgl(chosen, available, function(id, ids) id %in% ids)
    if (any(dropped)) {
        rlang::abort(c(
            "The best models are not in the model tables, for example because `fc_nested_select_best()` was already used on `object`.",
            i = "Select again from the result of `fc_nested_fit()`, which holds every model."
        ))
    }

    # Log best selections ----

    attr(object, "best_selection_tbl")  <- best_model_by_id_tbl

    best_model_by_id_tbl <- best_model_by_id_tbl %>%
        dplyr::select(!! id_expr, .model_id)


    # Update Model Tables ----
    fc_tables_tbl <- object %>%

        dplyr::select(!! id_expr, .model_tables) %>%
        tidyr::unnest(.model_tables) %>%
        dplyr::right_join(best_model_by_id_tbl, by = c(id_text, ".model_id")) %>%

        tidyr::nest(.model_tables = -(!! id_expr) ) %>%
        dplyr::mutate(.model_tables = purrr::map(.model_tables, function(x) {
            class(x) <- c("fc_tbl", class(x))
            x
        }))

    # Assign by id. right_join() moves ids without a best model to the end,
    # so assigning by position gave later ids their neighbour's model.
    object$.model_tables <- fc_tables_tbl$.model_tables[
        match(object[[id_text]], fc_tables_tbl[[id_text]])
    ]

    # Ids without a best model must not match the NA .model_id of ACTUAL rows
    best_model_by_id_tbl <- best_model_by_id_tbl %>%
        dplyr::filter(!is.na(.model_id))


    # Filter Forecasts ----

    if (filter_test_forecasts) {

        # Updated Test Forecast
        test_forecast_tbl <- object %>%
            extract_nested_test_forecast()

        if (!is.null(test_forecast_tbl)) {

            test_actual <- test_forecast_tbl %>%
                dplyr::filter(.model_desc == "ACTUAL")

            test_forecast <- test_forecast_tbl %>%
                dplyr::inner_join(best_model_by_id_tbl, by = c(id_text, ".model_id"))

            test_forecast_tbl <- dplyr::bind_rows(
                test_actual,
                test_forecast
            )

            attr(object, "test_forecast_tbl")  <- test_forecast_tbl

        }

        # Updated Test Forecast
        future_forecast_tbl <- object %>%
            extract_nested_future_forecast()

        if (!is.null(future_forecast_tbl)) {

            future_actual <- future_forecast_tbl %>%
                dplyr::filter(.model_desc == "ACTUAL")

            future_forecast <- future_forecast_tbl %>%
                dplyr::inner_join(best_model_by_id_tbl, by = c(id_text, ".model_id"))

            future_forecast_tbl <- dplyr::bind_rows(
                future_actual,
                future_forecast
            )

            attr(object, "future_forecast_tbl")  <- future_forecast_tbl

        }

    }




    return(object)

}

# "minimize", "maximize" or "zero" from the yardstick metric set; "minimize"
# when the metric set or the metric's direction is unknown.
#
# `metric` is a column of the accuracy table, so it is the name that the metric
# reports. The names in the metric set can differ: a metric made with
# metric_tweak("ccc_b", ccc) is `my_ccc` in metric_set(my_ccc).
metric_direction <- function(metric_set, metric) {
    metrics   <- attr(metric_set, "metrics")
    truth     <- 10 + seq_len(50) / 5 + sin(seq_len(50))
    probe     <- tibble::tibble(truth = truth, estimate = truth + cos(seq_len(50)) / 2)
    reported  <- purrr::map_chr(metrics, function(fn) {
        name <- tryCatch(
            suppressWarnings(suppressMessages(fn(probe, truth = "truth", estimate = "estimate")$.metric)),
            error = function(e) NULL
        )
        if (rlang::is_string(name)) name else NA_character_
    })
    # accuracy tables number repeated names: rmse, rmse_1
    known            <- !is.na(reported)
    reported[known]  <- make.unique(reported[known], sep = "_")
    pos <- match(metric, reported)
    if (is.na(pos)) pos <- match(metric, names(metrics))
    if (is.na(pos) && length(metrics) > 0) {
        rlang::warn(c(
            paste0("The metric set does not tell whether a small or a large `", metric, "` is best."),
            "i" = "The smallest value is selected. Set `minimize` to choose."
        ), class = "fc_metric_direction_unknown")
    }
    direction <- if (!is.na(pos)) attr(metrics[[pos]], "direction")
    if (is.null(direction) || !direction %in% c("minimize", "maximize", "zero")) {
        direction <- "minimize"
    }
    direction
}
