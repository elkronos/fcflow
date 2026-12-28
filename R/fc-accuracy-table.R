#' Show accuracy as a table
#'
#' Converts the results of [fc_accuracy()] into an interactive (`reactable`) or static (`gt`)
#' table.
#'
#' @param .data A tibble from [fc_accuracy()].
#' @param .round_digits The number of digits to round the accuracy metrics to.
#'  Use `NULL` for no rounding.
#' @param .sortable Whether you can sort by columns. `reactable` tables only.
#'  Passed to `reactable(sortable)`.
#' @param .show_sortable Whether to show which columns you can sort. `reactable` tables only.
#'  Passed to `reactable(showSortable)`.
#' @param .searchable Whether to add a search box. `reactable` tables only.
#'  Passed to `reactable(searchable)`.
#' @param .filterable Whether to add a filter to each column. `reactable` tables only.
#'  Passed to `reactable(filterable)`.
#' @param .expand_groups Whether to expand the groups at first. `reactable` tables only.
#'  Passed to `reactable(defaultExpanded)`.
#' @param .title The title of the table. `gt` tables only.
#'  Passed to [gt::tab_header()].
#' @param .interactive `TRUE` returns an interactive `reactable` table, `FALSE` a static `gt`
#'  table.
#' @param ... Additional arguments passed to [reactable::reactable()]
#'  or [gt::gt()], depending on `.interactive`.
#'
#' @return A `reactable` or `gt` table with the accuracy metrics.
#'
#' @details
#'
#' You need the reactable package for interactive tables and the gt package for static ones.
#'
#' Use `dplyr::group_by()` on `.data` to group the rows of the table.
#'
#' __Reactable Output__
#'
#' `reactable` tables are HTML widgets that you can search and sort. Use the arguments above
#' for the common options, and `...` for the other arguments of [reactable::reactable()].
#'
#' __GT Output__
#'
#' `gt` tables suit PDF and Word documents, which cannot show interactive content. You can
#' customize the returned table with more gt functions. See the
#' [GT Documentation](https://gt.rstudio.com/index.html).
#'
#' @examplesIf rlang::is_installed("reactable")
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
#' # Accuracy
#'
#' models_tbl %>%
#'     fc_calibrate(new_data = testing(splits)) %>%
#'     fc_accuracy() %>%
#'     table_fc_accuracy()
#'
#'
#' @export
table_fc_accuracy <- function(.data, .round_digits = 2,
                                     .sortable = TRUE, .show_sortable = TRUE, .searchable = TRUE,
                                     .filterable = FALSE, .expand_groups = TRUE,
                                     .title = "Accuracy Table",
                                     .interactive = TRUE, ...) {

    # Checks
    # If using an argument inside cli inline markup that starts with . like `.data`,
    # we must use {(.data)} for it. https://cli.r-lib.org/reference/inline-markup.html

    if (!inherits(.data, "data.frame")) {
        cli::cli_abort("No method for {.obj_type_friendly {(.data)}}. Expecting the output of 'fc_accuracy()'.")
    }

    if (!all(c(".model_id", ".model_desc") %in% names(.data))) {
        rlang::abort("Expecting the following names to be in the data frame: .model_id, .model_desc. Try using 'fc_accuracy()' to return a data frame in the appropriate structure.")
    }

    # Data Preparation
    data_formatted <- .data

    if (!is.null(.round_digits)) {
        # Base indexing: a column named .round_digits must not replace the argument
        dbl_cols <- vapply(data_formatted, is.double, logical(1))
        # A numeric series id is no metric
        dbl_cols <- dbl_cols & !names(data_formatted) %in% numeric_id_cols(.data)
        data_formatted[dbl_cols] <- lapply(data_formatted[dbl_cols], round, digits = .round_digits)
    }

    # Output either reactable() or gt()
    if (.interactive) {
        # Reactable

        group_vars_text <- dplyr::group_vars(data_formatted)

        group_by_cols <- NULL
        if (length(group_vars_text) > 0) {
            group_by_cols <- group_vars_text
        }

        rlang::check_installed("reactable", reason = "to make interactive accuracy tables.")

        t <- data_formatted %>%
            reactable::reactable(
                groupBy         = group_by_cols,
                sortable        = .sortable,
                showSortable    = .show_sortable,
                searchable      = .searchable,
                filterable      = .filterable,
                defaultExpanded = .expand_groups,
                ...
            )
        # TODO gt now allows opt_interactive
       # gt %>%
       #      gt::opt_interactive(
       #          use_sorting = .show_sortable,
       #          use_filters = .filterable,
       #          use_search = .searchable,
       #      )

    } else {
        # gt()

        rlang::check_installed("gt", reason = "to make static accuracy tables.")

        t <- data_formatted %>%
            gt::gt(...) %>%
            gt::tab_header(title = .title)
    }

    return(t)

}

# Records numeric series ids of an accuracy table for table_fc_accuracy(): the name
# of the column `id_col`, and its values, which show the ids when the user renames it
record_numeric_ids <- function(data, id_col) {
    ids <- if (length(id_col) > 0) data[[id_col[1]]]
    if (!is.double(ids)) return(data)
    attr(data, "fc_id_cols")   <- id_col
    attr(data, "fc_id_values") <- unique(as.double(ids))
    data
}

# The names of the numeric series id columns in an accuracy table
numeric_id_cols <- function(data) {
    ids   <- attr(data, "fc_id_values", exact = TRUE)
    is_id <- vapply(data, function(x) is.double(x) && all(x %in% c(ids, NA)), logical(1))
    c(attr(data, "fc_id_cols", exact = TRUE), dplyr::group_vars(data), names(data)[is_id])
}
