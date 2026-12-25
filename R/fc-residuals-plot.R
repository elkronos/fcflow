#' Interactive Residuals Visualization
#'
#' This is a wrapper for examining residuals using:
#' - Time Plot: `timetk::plot_time_series()`
#' - ACF Plot: `timetk::plot_acf_diagnostics()`
#' - Seasonality Plot: `timetk::plot_seasonal_diagnostics()`
#'
#'
#' @inheritParams timetk::plot_time_series
#' @param .data A `tibble` that is the output of [fc_residuals()]
#' @param .type One of "timeplot", "acf", or "seasonality". The default is "timeplot".
#'  When the residuals have an id column (from `fc_calibrate(id = ...)`), the
#'  "acf" and "seasonality" plots have one panel per model and id (see `.by_id`).
#'  The "acf" plot warns when repeated timestamps within a model, or within a model
#'  and id, show that several series are pooled, and then uses their residuals in
#'  row order. A panel with a single residual is left out of the "acf" plot, and
#'  a panel with a single timestamp is left out of the "seasonality" plot, with a
#'  warning. For example, a series with one row in the calibration data has no
#'  panel. A model that failed calibration has no residuals, so both plots
#'  leave it out and warn that it failed.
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
#'  [fc_residuals_test()] always tests each series.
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
#' residuals_tbl <- models_tbl %>%
#'     fc_calibrate(new_data = testing(splits)) %>%
#'     fc_residuals()
#'
#' residuals_tbl %>%
#'     plot_fc_residuals(
#'         .type = "timeplot",
#'         .interactive = FALSE
#'     )
#'
#' @export
plot_fc_residuals <- function(.data,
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
        cli::cli_abort("No method for {.obj_type_friendly {(.data)}}. Expecting the output of 'fc_residuals()'.")
    }

    if (!all(c(".model_id", ".model_desc", ".type", ".index", ".actual", ".prediction", ".residuals") %in% names(.data))) {
        rlang::abort("Expecting the following names to be in the data frame: .index, .actual, .prediction, and .residuals. Try using 'fc_residuals()' to return a data frame in the appropriate structure.")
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
        dplyr::mutate(.model_desc = .model_desc %>% stringr::str_trunc(width = .env$.legend_max_width)) %>%
        dplyr::mutate(.model_desc = forcats::as_factor(.model_desc))

    # mutate() on grouped residuals drops the attribute that records the id
    # columns, so carry it over from the input
    attr(data_prepared, "fc_id_cols") <- attr(.data, "fc_id_cols", exact = TRUE)

    # ACF and seasonality plots use one panel per model and series (id column
    # from calibration with `id`), with residuals in time order. With
    # `.by_id = FALSE` they use one panel per model and pool its series.
    id_cols <- if (.by_id) residuals_id_cols(data_prepared) else character()


    if (.type == "timeplot") {
        # One line per model would connect the errors of different forecasts
        if (".resample" %in% names(data_prepared) && !".resample" %in% dplyr::group_vars(data_prepared) &&
            resamples_overlap(data_prepared)) {
            rlang::inform(c(
                "The resamples overlap, and each line connects the residuals of all of them.",
                i = "Use `dplyr::group_by(.resample)` before `plot_fc_residuals()` for one panel per resample."
            ))
        }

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
            warn_pooled_residuals(data_prepared, id_cols, "plot_fc_residuals()")
        }

        data_acf <- data_prepared %>%
            drop_single_point_panels(id_cols) %>%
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
            .data          = data_prepared %>%
                drop_single_point_panels(id_cols, distinct_index = TRUE) %>%
                group_residual_series(id_cols),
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

# The ACF diagnostics need two or more residuals in each panel, and the
# seasonality diagnostics need two or more timestamps. timetk fails on a panel
# with fewer, for example a series with one row in the calibration data, so
# such panels are left out with a warning. Panels are models, or models and
# ids when id_cols is not empty. With distinct_index = TRUE, rows with the
# same .index in a panel count once. The placeholder row of a model that
# failed calibration is left out too, and the warning names that model as
# failed.
drop_single_point_panels <- function(data, id_cols = character(), distinct_index = FALSE) {

    if (nrow(data) == 0) return(data)

    model_cols <- intersect(c(".model_id", ".model_desc"), names(data))
    key_cols   <- c(model_cols, intersect(id_cols, names(data)))
    short      <- residual_group_size(data, key_cols, distinct_index) < 2

    if (!any(short)) return(data)

    point <- if (distinct_index) "timestamp" else "residual"

    # A model that failed calibration keeps one placeholder row with a
    # missing .type. It has no residuals, so name it as failed rather than
    # as a series with a single residual.
    failed <- short & is.na(data$.type)
    single <- short & !failed

    # Pooling the series helps when a left-out series belongs to a model
    # that has two or more of them
    pooled_size <- residual_group_size(data, model_cols, distinct_index)
    hint <- if (length(id_cols) > 0 && any(single & pooled_size >= 2)) {
        c("i" = "Use `.by_id = FALSE` to pool the series of each model into one panel.")
    }

    if (all(short)) {
        rlang::abort(c(
            paste0("plot_fc_residuals(): Every panel has a single ", point, ", so the plot cannot be drawn."),
            hint
        ))
    }

    label_cols  <- setdiff(key_cols, ".model_desc")
    label_names <- ifelse(label_cols == ".model_id", "model", label_cols)
    # paste() of a name and an empty vector gives the name, not an empty
    # vector, so build labels only when a series is left out
    labels <- if (any(single)) {
        unique(do.call(paste, c(
            purrr::map2(label_cols, label_names, function(col, name) {
                paste(name, as.character(data[[col]][single]))
            }),
            sep = " / "
        )))
    } else {
        character()
    }
    failed_ids <- unique(data$.model_id[failed])

    rlang::warn(c(
        if (length(failed_ids) > 0) {
            paste0(
                "plot_fc_residuals(): Left out ",
                if (length(failed_ids) == 1) "model " else "models ",
                paste(failed_ids, collapse = ", "),
                if (length(failed_ids) == 1) ", which failed calibration and has no residuals."
                else ", which failed calibration and have no residuals."
            )
        },
        if (length(labels) > 0) {
            c(
                paste0(
                    "plot_fc_residuals(): Left out ", length(labels),
                    if (length(labels) == 1) " panel" else " panels",
                    " with a single ", point, ": ", paste(labels, collapse = ", "), "."
                ),
                hint
            )
        }
    ))

    data <- dplyr::ungroup(data)[!short, , drop = FALSE]
    if (is.factor(data$.model_desc)) {
        data$.model_desc <- droplevels(data$.model_desc)
    }
    data
}

# For each row, the number of rows in its group (rows with the same values in
# key_cols), or with distinct_index = TRUE the number of distinct .index
# values in its group
residual_group_size <- function(data, key_cols, distinct_index = FALSE) {
    group_id <- dplyr::ungroup(data) %>%
        dplyr::group_by(dplyr::across(dplyr::all_of(key_cols))) %>%
        dplyr::group_indices()
    counted <- if (distinct_index) {
        group_id[!duplicated(data.frame(group_id = group_id, index = data$.index))]
    } else {
        group_id
    }
    tabulate(counted, nbins = max(group_id))[group_id]
}

# TRUE when a date of one model and series is in several resamples
resamples_overlap <- function(residuals) {
    ids  <- intersect(residuals_id_cols(residuals), names(residuals))
    cols <- c(".model_id", ".index", setdiff(ids, ".resample"))
    rows <- dplyr::distinct(dplyr::ungroup(residuals)[c(cols, ".resample")])
    anyDuplicated(rows[cols]) > 0
}
