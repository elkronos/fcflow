#' Plot a forecast
#'
#' Plots the result of [fc_forecast()] with [timetk::plot_time_series()], as an interactive
#' (`plotly`) or static (`ggplot2`) plot.
#'
#' @inheritParams timetk::plot_time_series
#' @param .data A tibble from [fc_forecast()]. Group it with `dplyr::group_by()` to get
#'  one panel per group.
#' @param .legend_show Logical. Whether to show the legend.
#'  Hide it to save space with long model descriptions.
#' @param .legend_max_width Numeric. The maximum number of characters of a legend label.
#' @param .conf_interval_show Logical. Whether to show the confidence interval as a ribbon.
#'  If `.data` has no intervals, the plot leaves them out with a warning.
#' @param .conf_interval_fill Fill color for the confidence interval.
#' @param .conf_interval_alpha Fill opacity for the confidence interval, from 0 to 1.
#' @param ... Additional arguments passed to [timetk::plot_time_series()].
#'
#' @return A `plotly` plot, or a `ggplot2` plot with `.interactive = FALSE`. With
#'  `.trelliscope = TRUE`, a trelliscope display, which needs the trelliscopejs package.
#'
#' @examples
#' library(dplyr)
#' library(lubridate)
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
#' # Models
#'
#' # Model 1: auto_arima
#' model_fit_arima <- arima_reg() %>%
#'     set_engine(engine = "auto_arima") %>%
#'     fit(value ~ date, data = training(splits))
#'
#'
#' # Model table
#'
#' models_tbl <- fc_table(
#'     model_fit_arima
#' )
#'
#' # Forecast
#'
#' models_tbl %>%
#'     fc_calibrate(new_data = testing(splits)) %>%
#'     fc_forecast(
#'         new_data    = testing(splits),
#'         actual_data = m750
#'     ) %>%
#'     plot_fc_forecast(.interactive = FALSE)
#'
#' @export
plot_fc_forecast <- function(
    .data,
    .conf_interval_show = TRUE,
    .conf_interval_fill = "grey20",
    .conf_interval_alpha = 0.20,
    .smooth = FALSE,
    .legend_show = TRUE,
    .legend_max_width = 40,
    .facet_ncol = 1,
    .facet_nrow = 1,
    .facet_scales = "free_y",
    .title = "Forecast Plot",
    .x_lab = "",
    .y_lab = "",
    .color_lab = "Legend",
    .interactive = TRUE,
    .plotly_slider = FALSE,
    .trelliscope = FALSE,
    .trelliscope_params = list(),
    ...
) {

    # Checks
    if (!inherits(.data, "data.frame")) {
        cli::cli_abort("No method for {.obj_type_friendly {(.data)}}. Expecting the output of 'fc_forecast()'.")
    }

    if (!all(c(".model_id", ".model_desc", ".key", ".index", ".value") %in% names(.data))) {
        rlang::abort(c("Expecting the following names to be in the data frame: `.key`, `.index`, `.value.`.",
                     "Try using 'fc_forecast()' to return a data frame in the appropriate structure."))
    }

    # trelliscopejs is a suggested package
    if (isTRUE(.trelliscope)) {
        rlang::check_installed("trelliscopejs", reason = "to plot with `.trelliscope = TRUE`.")
    }

    if (.conf_interval_show) {
        if (!all(c(".conf_lo", ".conf_hi") %in% names(.data))) {
            .conf_interval_show <- FALSE
            rlang::warn(c(
                x = "Expecting the following names to be in the data frame: .conf_hi, .conf_lo.",
                i = "Proceeding with '.conf_interval_show = FALSE' to visualize the forecast without confidence intervals.",
                "Alternatively, try using `fc_calibrate()` before forecasting to add confidence intervals."))
        }
    }


    g <- plot_fc_forecast_multi(
        .data                  = .data,
        .conf_interval_show    = .conf_interval_show,
        .conf_interval_fill    = .conf_interval_fill,
        .conf_interval_alpha   = .conf_interval_alpha,
        .smooth                = .smooth,
        .legend_show           = .legend_show,
        .legend_max_width      = .legend_max_width,
        .facet_ncol            = .facet_ncol,
        .facet_nrow            = .facet_nrow,
        .facet_scales          = .facet_scales,
        .title                 = .title,
        .x_lab                 = .x_lab,
        .y_lab                 = .y_lab,
        .color_lab             = .color_lab,
        .interactive           = .interactive,
        .plotly_slider         = .plotly_slider,
        ...
    )


    # INTERACTIVE

    # Convert to trelliscope and/or plotly?
    if (!.trelliscope) {

        if (.interactive) {

            g <- plotly::ggplotly(g, dynamicTicks = TRUE)

            if (.plotly_slider) {
                g <- g %>%
                    plotly::layout(
                        xaxis = list(
                            rangeslider = list(type = "date")
                        )
                    )
            }

        }

    } else {

        group_names   <- dplyr::group_vars(.data)

        # g <- g +
        #     trelliscopejs::facet_trelliscope(
        #         facets    = ggplot2::vars(!!! rlang::syms(group_names)),
        #         ncol      = .facet_ncol,
        #         nrow      = .facet_nrow,
        #         scales    = .facet_scales,
        #         as_plotly = .interactive,
        #
        #     )

        trell <- do.call(trelliscopejs::facet_trelliscope, c(
            list(
                facets    = ggplot2::vars(!!! rlang::syms(group_names)),
                ncol      = .facet_ncol,
                nrow      = .facet_nrow,
                scales    = .facet_scales,
                as_plotly = .interactive
            ),
            .trelliscope_params
        ))

        g <- g + trell


    }

    return(g)

}



plot_fc_forecast_multi <- function(
    .data,
    .conf_interval_show = TRUE,
    .conf_interval_fill = "grey20",
    .conf_interval_alpha = 0.20,
    .smooth = FALSE,
    .legend_show = TRUE,
    .legend_max_width = 40,
    .title = "Forecast Plot",
    .x_lab = "",
    .y_lab = "",
    .color_lab = "Legend",
    .interactive = TRUE,
    .plotly_slider = FALSE,
    ...
) {


    # Data prep
    # - Missing actual values are kept and leave gaps in the ACTUAL line.
    #   They stay labeled ACTUAL, even when every actual value is NA.
    # - A model is labeled "(ERROR)" only when every one of its values is NA.
    #   A few NA predictions leave gaps in its line instead of splitting it
    #   into a second series. In a grouped plot this is checked per group, so
    #   a model that fails for one series is marked in that series' panel.
    group_names <- dplyr::group_vars(.data)

    data_prepared <- .data %>%
        dplyr::ungroup() %>%
        dplyr::arrange(.key, .model_id, .index)

    model_failed <- data_prepared$.key != "actual" & stats::ave(
        is.na(data_prepared$.value),
        do.call(paste, c(
            list(data_prepared$.key, data_prepared$.model_id),
            lapply(data_prepared[group_names], as.character)
        )),
        FUN = all
    )

    data_prepared <- data_prepared %>%
        # ifelse() would take the codes of a factor
        dplyr::mutate(.model_desc = as.character(.model_desc)) %>%
        dplyr::mutate(.model_desc = ifelse(!is.na(.model_id), stringr::str_c(.model_id, "_", .model_desc), .model_desc)) %>%
        dplyr::mutate(.model_desc = ifelse(.env$model_failed, stringr::str_c("(ERROR) ", .model_desc), .model_desc)) %>%
        dplyr::mutate(.model_desc = .model_desc %>% stringr::str_trunc(width = .env$.legend_max_width)) %>%
        dplyr::mutate(.model_desc = forcats::as_factor(.model_desc)) %>%
        dplyr::group_by(!!! rlang::syms(group_names))

    # Isolate just the forecast data
    data_prepared_forecast_only <- data_prepared %>%
        dplyr::filter(.key != "actual")

    # Models with a forecast for one date, in the panel of a grouped plot: a
    # line or ribbon needs two dates to show
    one_step_data <- data_prepared_forecast_only %>%
        dplyr::group_by(.model_desc, .add = TRUE) %>%
        dplyr::filter(dplyr::n_distinct(.index) == 1) %>%
        dplyr::group_by(!!! rlang::syms(group_names))
    all_one_step <- nrow(one_step_data) == nrow(data_prepared_forecast_only)

    # Make the plot
    g <- timetk::plot_time_series(
        .data         = data_prepared,
        .date_var     = .index,
        .value        = .value,
        .color_var    = .model_desc,

        .smooth       = .smooth,

        .title        = .title,
        .x_lab        = .x_lab,
        .y_lab        = .y_lab,
        .color_lab    = .color_lab,
        .interactive  = FALSE,
        ...
    )

    # Forecasts of one date are points
    if (nrow(one_step_data) > 0) {
        g <- g +
            ggplot2::geom_point(
                ggplot2::aes(color = .model_desc),
                data = . %>% dplyr::semi_join(
                    dplyr::ungroup(one_step_data),
                    by = c(group_names, ".key", ".model_desc", ".index")
                )
            )
    }

    # Add ribbon
    if (.conf_interval_show) {

        # A ribbon needs two dates, so the interval of a single date is a line
        if (nrow(one_step_data) > 0) {
            g <- g +
                ggplot2::geom_linerange(
                    ggplot2::aes(ymin = .conf_lo, ymax = .conf_hi, color = .model_desc),
                    data = . %>%
                        dplyr::semi_join(
                            dplyr::ungroup(one_step_data),
                            by = c(group_names, ".key", ".model_desc", ".index")
                        ) %>%
                        dplyr::filter(!is.na(.conf_lo), !is.na(.conf_hi))
                )
        }

        if (!all_one_step) {

            # Add ribbon
            g <- g +
                ggplot2::geom_ribbon(
                    ggplot2::aes(
                        ymin = .conf_lo,
                        ymax = .conf_hi,
                        # group = .model_desc
                        # ,
                        color = .model_desc
                    ),
                    fill     = .conf_interval_fill,
                    alpha    = .conf_interval_alpha,
                    # color    = .conf_interval_fill,
                    # na.rm    = TRUE, # causes error
                    # data = . %>% dplyr::filter(.model_desc != "ACTUAL"),
                    linetype = 0
                )


            # Draw the ribbon first (it was added last), so the lines,
            # smoother and intercept layers stay on top of it
            n_layers <- length(g$layers)
            g$layers <- c(g$layers[n_layers], g$layers[-n_layers])

        }

    }

    if (!.legend_show) {
        g <- g +
            ggplot2::theme(legend.position = "none")
    }

    return(g)

}
