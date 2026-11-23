#' Interactive Residuals Visualization
#'
#' This is a wrapper for examining residuals using:
#' - Time Plot: `timetk::plot_time_series()`
#' - ACF Plot: `timetk::plot_acf_diagnostics()`
#' - Seasonality Plot: `timetk::plot_seasonal_diagnostics()`
#'
#'
#' @inheritParams timetk::plot_time_series
#' @param .data A `tibble` that is the output of [modeltime_residuals()]
#' @param .type One of "timeplot", "acf", or "seasonality". The default is "timeplot".
#'  When the residuals have an id column (from `modeltime_calibrate(id = ...)`), the
#'  "acf" and "seasonality" plots have one panel per model and id (see `.by_id`).
#'  The "acf" plot warns when repeated timestamps within a model, or within a model
#'  and id, show that several series are pooled, and then uses their residuals in
#'  row order.
#' @param .legend_show Logical. Whether or not to show the legend.
#'  Can save space with long model descriptions.
#' @param .legend_max_width Numeric. The width of truncation to apply to the legend text.
#' @param .by_id Logical. Used by the "acf" and "seasonality" plots when the
#'  residuals have an id column. `TRUE` (the default) draws one panel per model
#'  and id. Many series make a plot that is slow to draw and hard to read:
#'  2 models and 100 series give 200 sets of panels, one per model and id, which
#'  take several seconds to draw. `FALSE` draws one panel per model. Its series
#'  are pooled as for residuals without an id, in row order when timestamps
#'  repeat, and no warning is given. The "timeplot" does not use `.by_id`, and
#'  [modeltime_residuals_test()] always tests each series.
#' @param ... Additional arguments passed to:
#' - Time Plot: `timetk::plot_time_series()`
#' - ACF Plot: `timetk::plot_acf_diagnostics()`
#' - Seasonality Plot: `timetk::plot_seasonal_diagnostics()`
#'
#' @return A static `ggplot2` plot or an interactive `plotly` plot containing residuals vs time
#'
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
#' # Split Data 80/20
#' splits <- initial_time_split(m750, prop = 0.9)
#'
#' # --- MODELS ---
#'
#' # Model 1: prophet ----
#' model_fit_prophet <- prophet_reg() %>%
#'     set_engine(engine = "prophet") %>%
#'     fit(value ~ date, data = training(splits))
#'
#'
#' # ---- MODELTIME TABLE ----
#'
#' models_tbl <- modeltime_table(
#'     model_fit_prophet
#' )
#'
#' # ---- RESIDUALS ----
#'
#' residuals_tbl <- models_tbl %>%
#'     modeltime_calibrate(new_data = testing(splits)) %>%
#'     modeltime_residuals()
#'
#' residuals_tbl %>%
#'     plot_modeltime_residuals(
#'         .type = "timeplot",
#'         .interactive = FALSE
#'     )
#'
#' @export
plot_modeltime_residuals <- function(.data,
                                     .type = c("timeplot", "acf", "seasonality"),
                                     .smooth = FALSE,
                                     .legend_show = TRUE,
                                     .legend_max_width = 40,
                                     # .y_intercept = 0,
                                     # .y_intercept_color = "#3366FF",
                                     .title = "Residuals Plot", .x_lab = "", .y_lab = "",
                                     .color_lab = "Legend",
                                     .interactive = TRUE,
                                     .by_id = TRUE,
                                     ...) {

    # Checks
    if (!inherits(.data, "data.frame")) {
        cli::cli_abort("No method for {.obj_type_friendly {(.data)}}. Expecting the output of 'modeltime_residuals()'.")
    }

    if (!all(c(".model_id", ".model_desc", ".type", ".index", ".actual", ".prediction", ".residuals") %in% names(.data))) {
        rlang::abort("Expecting the following names to be in the data frame: .index, .actual, .prediction, and .residuals. Try using 'modeltime_residuals()' to return a data frame in the appropriate structure.")
    }

    .type <- tolower(.type[[1]])
    if (!any(c("timeplot", "acf", "seasonality") %in% .type)) {
        rlang::abort("Expecting `.type` to be one of 'timeplot', 'acf', 'seasonality'.")
    }

    if (!(isTRUE(.by_id) || isFALSE(.by_id))) {
        rlang::abort("`.by_id` must be TRUE or FALSE.")
    }


    data_prepared <- .data %>%
        # dplyr::ungroup() %>%
        dplyr::mutate(.model_desc = ifelse(!is.na(.model_id), stringr::str_c(.model_id, "_", .model_desc), .model_desc)) %>%
        dplyr::mutate(.model_desc = ifelse(is.na(.type), stringr::str_c("(ERROR) ", .model_desc), .model_desc)) %>%
        dplyr::mutate(.model_desc = .model_desc %>% stringr::str_trunc(width = .legend_max_width)) %>%
        dplyr::mutate(.model_desc = forcats::as_factor(.model_desc))

    # mutate() on grouped residuals drops the attribute that records the id
    # columns, so carry it over from the input
    attr(data_prepared, "modeltime_id_cols") <- attr(.data, "modeltime_id_cols", exact = TRUE)

    # ACF and seasonality plots use one panel per model and series (id column
    # from calibration with `id`), with residuals in time order. With
    # `.by_id = FALSE` they use one panel per model and pool its series.
    id_cols <- if (.by_id) residuals_id_cols(data_prepared) else character()


    if (.type == "timeplot") {
        g <- timetk::plot_time_series(
            .data          = data_prepared,
            .date_var      = .index,
            .value         = .residuals,
            .color_var     = .model_desc,

            .smooth            = .smooth,
            # .y_intercept       = .y_intercept,
            # .y_intercept_color = .y_intercept_color,

            .legend_show   = .legend_show,
            .title         = .title,
            .x_lab         = .x_lab,
            .y_lab         = .y_lab,
            .color_lab     = .color_lab,
            .interactive   = .interactive,
            ...
        )

    } else if (.type == "acf") {

        if (.by_id) {
            warn_pooled_residuals(data_prepared, id_cols, "plot_modeltime_residuals()")
        }

        data_acf <- data_prepared %>%
            arrange_residuals_by_index(id_cols) %>%
            group_residual_series(id_cols)

        g <- timetk::plot_acf_diagnostics(
            .data          = data_acf,
            .date_var      = .index,
            .value         = .residuals,

            .title         = .title,
            .x_lab         = .x_lab,
            .y_lab         = .y_lab,
            .interactive   = .interactive,
            ...
        )

    } else if (.type == "seasonality") {

        g <- timetk::plot_seasonal_diagnostics(
            .data          = group_residual_series(data_prepared, id_cols),
            .date_var      = .index,
            .value         = .residuals,

            .title         = .title,
            .x_lab         = .x_lab,
            .y_lab         = .y_lab,
            .interactive   = .interactive,
            ...
        )
    }

    if (!.legend_show) {
        g <- hide_plot_legend(g)
    }

    g

}

# Hides the legend of a ggplot or plotly plot
hide_plot_legend <- function(g) {
    if (inherits(g, "ggplot")) {
        g <- g + ggplot2::theme(legend.position = "none")
    } else if (inherits(g, "plotly")) {
        g <- plotly::layout(g, showlegend = FALSE)
    }
    g
}

# Groups residuals by model and series. timetk's diagnostic plots take one
# group column reliably, so the id values are added to the model label.
group_residual_series <- function(data, id_cols = character()) {
    if (length(id_cols) > 0) {
        labels <- do.call(paste, c(
            list(as.character(data$.model_desc)),
            lapply(data[id_cols], as.character),
            sep = " | "
        ))
        data$.model_desc <- forcats::as_factor(labels)
    }
    dplyr::group_by(data, .model_desc)
}
