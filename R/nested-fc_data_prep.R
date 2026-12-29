


#' Prepare nested time series data
#'
#' @description
#' Prepare your data for [fc_nested_fit()] in three steps: extend each time series into
#' the future, nest the data to one row per series, and split each series into
#' training and testing rows.
#'
#' @param .data For `extend_timeseries()` and `nest_timeseries()`, a data frame with:
#'
#' - an id column (`.id_var`) that identifies the time series
#' - a date or date-time column
#' - a numeric column with the values to forecast
#'
#' For `split_nested_timeseries()`, the result of `nest_timeseries()`.
#'
#' @param .id_var The id column.
#' @param .date_var The date or date-time column.
#' @param .length_future How far the future data reach:
#'
#' - `extend_timeseries()`: How far to extend each time series, as a number of rows
#'   or a time phrase such as `"1 year"`.
#' - `nest_timeseries()`: The number of rows at the end of each time series that go into
#'   `.future_data`.
#'
#' @param .length_actual Optional. Keeps only this number of the most recent rows in
#'  `.actual_data`. `NULL` (default) keeps all of them.
#' @param .length_test The number of rows in the test split.
#' @param .length_train Optional. The number of rows in the training split. `NULL`
#'  (default) uses all rows before the test split.
#' @param ... For `extend_timeseries()`, more arguments for [timetk::future_frame()].
#'  It stops with an error when `.skip_values` or `.insert_values` would change other dates,
#'  which can happen with date-times outside UTC. Use `Date` columns for daily or longer steps.
#'  For steps within the day, convert the dates of the series and the values to UTC. Values in
#'  another time zone than the series can be used by their clock time, with a warning.
#'  For monthly and longer steps, a value usually stands for its month or quarter, not for its
#'  day: a date inserted into a month or quarter that already has one is left out, except when
#'  the step is two months or the dates are ends of quarters.
#'  `split_nested_timeseries()` does not use them and warns about any you pass.
#'
#' @return
#' - `extend_timeseries()`: `.data` with the future rows added. Columns other than the id
#'   and the date are `NA` in these rows.
#' - `nest_timeseries()`: A tibble with one row per series and the columns
#'   `.actual_data` and `.future_data`.
#' - `split_nested_timeseries()`: `.data` with the column `.splits` added.
#'
#' @details
#'
#' ### Step 1: Extend the time series
#'
#' `extend_timeseries()` sorts the data by date and adds the future dates.
#' They continue the step of the dates, also when some dates are missing. Dates without a
#' regular step can continue with the median step, with a warning.
#' Date-times that are a day or more apart keep the time of the day of the last one, or the
#' most common time when only the last one has it.
#'
#' ### Step 2: Nest the time series
#'
#' `nest_timeseries()` moves the last `.length_future` rows of each series into
#' `.future_data` and the rows before them into `.actual_data`.
#'
#' Both hold the rows of each series in date order. Sort the data by date yourself if it
#' has date columns that do not have the same order, or dates in another class than a date
#' or date-time.
#'
#' It warns in two cases:
#'
#' - Rows of `.future_data` have no missing values. This happens when `.length_future` is
#'   larger than the extension and moves actual data into `.future_data`.
#' - An id has no rows left for `.actual_data`. The function drops this id.
#'
#' The result stores the name of the id column in its `"id"` attribute.
#' Data nested by hand or with upstream modeltime lack this attribute, and
#' [split_nested_timeseries()] and [fc_nested_fit()] take the first column as the id. They
#' stop if that column has more than one row per series, is a list column or has a name
#' that starts with a dot. If several columns identify a series, combine them into one
#' before you nest.
#'
#' ### Step 3: Split the actual data
#'
#' `split_nested_timeseries()` uses the last `.length_test` rows of `.actual_data` for
#' testing. Set `.length_test` to `.length_future` to test over the horizon you forecast.
#'
#' An id gets a `NULL` split and a warning when `.actual_data` has no more than
#' `.length_test` rows, or when the training split has fewer than 2 rows.
#' [fc_nested_fit()] then logs an error for each model of that id.
#'
#' To write a preprocessing recipe, get the rows of one series with
#' [extract_nested_train_split()] or [extract_nested_test_split()].
#'
#' @examples
#' library(dplyr)
#' library(timetk)
#'
#'
#' nested_data_tbl <- walmart_sales_weekly %>%
#'     select(id, date = Date, value = Weekly_Sales) %>%
#'
#'     # Step 1: Extend each time series into the future
#'     extend_timeseries(
#'         .id_var     = id,
#'         .date_var   = date,
#'         .length_future = 52
#'     ) %>%
#'
#'     # Step 2: Nest into .actual_data and .future_data
#'     nest_timeseries(
#'         .id_var     = id,
#'         .length_future = 52
#'     ) %>%
#'
#'     # Step 3: Add the column .splits with the training and testing rows
#'     split_nested_timeseries(
#'         .length_test = 52
#'     )
#'
#' nested_data_tbl
#'
#' # Get the training data of the first series
#' extract_nested_train_split(nested_data_tbl, .row_id = 1)
#'
#' @name prep_nested
NULL

#' @export
#' @rdname prep_nested
extend_timeseries <- function(.data, .id_var, .date_var, .length_future, ...) {

    # val_expr <- rlang::enquo(.value)
    id_expr   <- unquoted_name(rlang::enquo(.id_var))
    date_expr <- unquoted_name(rlang::enquo(.date_var))

    # if (rlang::quo_is_missing(val_expr)) rlang::abort("`.value` is missing with no default. This should be a target variable.")
    if (rlang::quo_is_missing(id_expr)) rlang::abort("`.id_var` is missing with no default. This should be a column that identifies time series groupings.")
    if (rlang::quo_is_missing(date_expr)) rlang::abort("`.date_var` is missing with no default. This should be a column that identifies time series date or datetime column.")

    # CHECKS

    # missing_data_tbl <- .data %>%
    #     dplyr::filter(is.na(!! val_expr))
    #
    # if (nrow(missing_data_tbl) > 0) {
    #     col_name <- rlang::quo_name(val_expr)
    #     cli::cli_h2("Missing Target Value Report:")
    #     cli::cli_alert_danger(stringr::str_glue("The following data has missing values in the `{col_name}` column."))
    #     print(missing_data_tbl)
    #     rlang::warn(
    #         stringr::str_glue("Missing data detected in `{col_name}` .value column. Please fix by filling missing values.")
    #     )
    # }

    # EXTEND

    .data   <- posixlt_to_posixct(.data)
    grouped <- .data %>%
        dplyr::group_by(!! id_expr) %>%
        dplyr::arrange(!! date_expr)

    dots   <- list(...)
    edited <- skips_or_inserts(dots)
    extend <- function(data, length_future, plain = FALSE) {
        args <- if (plain) without_skips_or_inserts(dots) else dots
        rlang::inject(timetk::future_frame(
            data,
            .date_var      = !! date_expr,
            .length_out    = length_future,
            .bind_data     = TRUE,
            !!! args
        ))
    }

    ret <- NULL
    if ((is.character(.length_future) || edited) && all(names(dots) %in% future_date_args)) {
        series <- series_number(dplyr::pull(grouped, !! id_expr))
        dates  <- unname(split(dplyr::pull(grouped, !! date_expr), series))
        rows   <- lapply(unique(dates), timetk_request, h = .length_future, dots = dots)[match(dates, unique(dates))]
        kinds  <- unique(rows)
        if (length(kinds) == 1) {
            ret   <- dplyr::ungroup(extend(grouped, kinds[[1]]$h, kinds[[1]]$plain))
        } else if (length(kinds) > 1) {
            # Each series gets the rows that it gets alone
            kind  <- match(rows, kinds)[series]
            parts <- lapply(seq_along(kinds), function(i) {
                extend(dplyr::group_by(dplyr::ungroup(grouped)[kind == i, ], !! id_expr), kinds[[i]]$h, kinds[[i]]$plain)
            })
            ret   <- dplyr::bind_rows(lapply(parts, dplyr::ungroup))
            id    <- function(data) dplyr::pull(dplyr::ungroup(data), !! id_expr)
            ret   <- ret[order(series_number(id(ret), id(grouped))), ]
        }
    }
    if (is.null(ret)) ret <- dplyr::ungroup(extend(grouped, .length_future))

    date_text <- names(dplyr::select(ret[0, ], !! date_expr))
    id_text   <- names(dplyr::select(ret[0, ], !! id_expr))
    if (!inherits(ret[[date_text]], c("Date", "POSIXct"))) return(ret)

    # Dates that timetk gets wrong (see repair_future_dates()). The new rows of a
    # series follow its own.
    dates  <- ret[[date_text]]
    known  <- split(.data[[date_text]], series_number(.data[[id_text]]))
    rows   <- split(seq_len(nrow(ret)), series_number(ret[[id_text]], .data[[id_text]]))
    status <- character()
    for (key in names(rows)) {
        at  <- rows[[key]]
        idx <- sort(known[[key]])
        n   <- length(idx)
        if (n == 0 || n > length(at) || !isTRUE(all(dates[at[seq_len(n)]] == idx))) next
        # Not the rows of the series whose date is missing
        new <- at[-seq_len(length(known[[key]]))]
        if (length(new) == 0 && !edited) next
        horizon     <- if (edited) exact_horizon(idx, .length_future, dots)
        fixed       <- series_future_dates(idx, dates[new], dots, horizon)
        dates[new]  <- fixed$dates
        status[key] <- fixed$status
    }
    report_future_dates(status, ids = unique(.data[[id_text]])[as.integer(names(status))])
    ret[[date_text]] <- dates
    if (inherits(ret[[date_text]], "POSIXct") && anyNA(ret[[date_text]]) && !anyNA(.data[[date_text]])) warn_missing_future_dates()
    ret
}



#' @export
#' @rdname prep_nested
nest_timeseries <- function(.data, .id_var, .length_future, .length_actual = NULL) {

    id_var_expr    <- unquoted_name(rlang::enquo(.id_var))

    # The last rows below are the most recent ones
    .data <- posixlt_to_posixct(.data)
    .data <- sort_series_by_date(list(.data), list(series_number(dplyr::pull(.data, !! id_var_expr))))[[1]]

    # SPLIT FUTURE AND ACTUAL DATA

    .data <- .data %>%
        tibble::rowid_to_column(var = "..rowid")

    future_data_tbl <- .data %>%
        panel_tail(id = !!id_var_expr, n = .length_future)

    actual_data_tbl <- .data %>%
        dplyr::anti_join(future_data_tbl, by = "..rowid")

    # REMOVE ROWID
    future_data_tbl <- future_data_tbl %>% dplyr::select(-..rowid)
    actual_data_tbl <- actual_data_tbl %>% dplyr::select(-..rowid)

    # groups <- future_data_tbl$id %>% unique() %>% length()
    #
    # n_group <- .data %>%
    #     dplyr::group_by(!!id_var_expr) %>%
    #     dplyr::summarise(n = dplyr::n() - (dim(future_data_tbl)[1] / groups) )
    #
    # actual_data_tbl <- .data %>%
    #     dplyr::inner_join(n_group, by = rlang::quo_name(id_var_expr)) %>%
    #     dplyr::group_by(!!id_var_expr) %>%
    #     dplyr::slice(seq(dplyr::first(n))) %>%
    #     dplyr::ungroup() %>%
    #     dplyr::select(-n)

    if (!is.null(.length_actual)) {
        actual_data_tbl <- actual_data_tbl %>%
            dplyr::group_by(!! id_var_expr) %>%
            dplyr::slice_tail(n = .length_actual) %>%
            dplyr::ungroup()
    }


    # CHECKS
    if (nrow(future_data_tbl) == 0) {
        rlang::warn("Future Data is `NULL`. Try using `extend_timeseries()` to add future data.")
    }

    id_col_text <- names(dplyr::select(future_data_tbl[0, ], !! id_var_expr))[[1]]

    # Rows added by extend_timeseries() have a missing target. Future rows
    # without any missing value are actual data taken by a `.length_future`
    # larger than the extension.
    future_values   <- future_data_tbl[, setdiff(names(future_data_tbl), id_col_text), drop = FALSE]
    complete_future <- stats::complete.cases(future_values)
    if (ncol(future_values) > 0 && any(complete_future)) {
        ids <- unique(future_data_tbl[[id_col_text]][complete_future])
        rlang::warn(c(
            stringr::str_glue("{sum(complete_future)} rows of `.future_data` have no missing values, so they look like actual data."),
            i = stringr::str_glue("`.length_future` ({.length_future}) may be larger than the number of rows added by `extend_timeseries()`."),
            i = stringr::str_glue("Ids affected: {paste(utils::head(ids, 10), collapse = ', ')}{if (length(ids) > 10) ', ...' else ''}.")
        ))
    }

    # Ids whose rows all went to .future_data are dropped by the join below
    ids_without_actual <- setdiff(
        unique(future_data_tbl[[id_col_text]]),
        unique(actual_data_tbl[[id_col_text]])
    )
    if (length(ids_without_actual) > 0) {
        rlang::warn(c(
            stringr::str_glue("{length(ids_without_actual)} ids have no rows left for `.actual_data` and are dropped."),
            i = stringr::str_glue("They have `.length_future` ({.length_future}) rows or fewer."),
            i = stringr::str_glue("Ids dropped: {paste(utils::head(ids_without_actual, 10), collapse = ', ')}{if (length(ids_without_actual) > 10) ', ...' else ''}.")
        ))
    }

    # NEST

    ret_1 <- actual_data_tbl %>%
        tidyr::nest(.actual_data = - (!! id_var_expr))

    ret_2 <- future_data_tbl %>%
        tidyr::nest(.future_data = - (!! id_var_expr))

    # JOIN

    ret <- dplyr::left_join(ret_1, ret_2, by = id_col_text)

    # Later steps find the id column by this name, not by position
    attr(ret, "id") <- id_col_text

    return(ret)


}

#' @export
#' @rdname prep_nested
split_nested_timeseries <- function(.data, .length_test, .length_train = NULL, ...) {

    if (rlang::is_missing(.length_test)) rlang::abort("`.length_test` is missing. Provide a value for the time series length of the test split. ")

    if (!".actual_data" %in% names(.data)) rlang::abort("`.actual_data` column is not found. Try using `nest_timeseries()` to create a nested data frame with columns `.actual_data` and `.future_data`.")

    if (!is.numeric(.length_test) || length(.length_test) != 1 || is.na(.length_test)) {
        rlang::abort("`.length_test` must be a single number of rows.")
    }
    if (.length_test < 1) rlang::abort("`.length_test` must be 1 row or more.")
    use_dots(rlang::enquos(...), fn = "split_nested_timeseries")

    id_text <- nested_id_text(.data)

    # cum <- FALSE
    # if (is.null(.length_train)) {
    #     cum <- TRUE
    #     .length_train <- 5
    # }

    # The splits hold row numbers, and take the test set from the last rows
    actual <- seq_len(nrow(.data))
    sorted <- sort_series_by_date(c(.data$.actual_data, .data[[".future_data"]]))
    .data$.actual_data <- sorted[actual]
    if (".future_data" %in% names(.data)) .data$.future_data <- sorted[-actual]

    ret <- suppressMessages({
        .data %>%
            dplyr::mutate(.splits = purrr::map2(.actual_data, !!rlang::ensym(id_text), .f = function(x, i) {

                # print(i)

                tryCatch({

                    make_ts_splits(x, .length_test = .env$.length_test, .length_train = .env$.length_train)

                }, error = function(e) {
                    # rlang::warn("Problem with: {as.character(i)}")
                    error_msg = conditionMessage(e)

                    rlang::warn(stringr::str_glue("Problem Splitting ID: {i} | Returing <NULL> split | {error_msg}"))
                    NULL
                })


            }))
    })

    attr(ret, "id") <- id_text

    ret

}



# Helpers ----

# Each table of the list `data` with the rows of its series in date order, in the places
# of that series. `series` has the number of the series of each row.
sort_series_by_date <- function(data, series = lapply(data, function(x) rep(1L, NROW(x)))) {
    order <- purrr::map2(data, series, series_order)
    for (note in unique(purrr::compact(purrr::map(order, "note")))) {
        if (length(note$in_order) == 0) {
            rlang::warn(c(
                paste0("The rows are not in the order of any date column (", quoted_names(note$others), "), so they are not sorted."),
                i = "The last rows of each series are used as the most recent ones. Sort the data by date first."
            ), class = "fc_series_not_sorted")
        } else {
            rlang::inform(c(
                paste0("The rows are in the order of ", quoted_names(note$in_order), ", but not of ", quoted_names(note$others), "."),
                i = "The last rows of each series are used as the most recent ones. Sort the data first if that is wrong."
            ), class = "fc_series_order")
        }
    }
    for (i in which(lengths(purrr::map(order, "rows")) > 0)) {
        data[[i]] <- dplyr::dplyr_row_slice(data[[i]], order[[i]]$rows)
    }
    data
}

quoted_names <- function(x) paste0("`", x, "`", collapse = ", ")

# The `rows` of `data` in date order, or a `note` with the date columns when they
# contradict each other. Neither for data in order. Series in order stay as they are. In
# others, rows with the same date keep their order, and rows without a date come first.
series_order <- function(data, series) {

    if (!is.data.frame(data) || nrow(data) < 2) return(NULL)
    data      <- posixlt_to_posixct(data)
    date_cols <- timetk::tk_get_timeseries_variables(data)

    place <- order(series)
    # The series whose dates, in the order `place`, have a step of `is_step`
    steps <- function(name, is_step, place) {
        date  <- as.numeric(data[[name]])[place]
        known <- !is.na(date)
        found <- is_step(diff(date[known])) & diff(series[place][known]) == 0
        unique(series[place][known][-1][found])
    }
    is_back <- function(x) x < 0
    # A date that is the same in all rows of a series does not show the order
    if (length(date_cols) > 1) {
        varies    <- lengths(lapply(date_cols, steps, function(x) x != 0, place)) > 0
        date_cols <- date_cols[varies]
    }
    back     <- lapply(date_cols, steps, is_back, place)
    in_order <- lengths(back) == 0
    if (all(in_order)) return(NULL)
    # Another date, such as the one a row was loaded, need not be in order
    if (any(in_order)) return(list(note = list(in_order = date_cols[in_order], others = date_cols[!in_order])))

    for (i in seq_along(date_cols)) {
        date <- as.numeric(data[[date_cols[i]]])
        # Positions for the series that are in order, which they keep
        stays       <- !series %in% back[[i]]
        date[stays] <- seq_along(date)[stays]
        sorted      <- order(series, !is.na(date), date)
        # The others, such as the first day of the month of the date, must follow
        if (all(lengths(lapply(date_cols[-i], steps, is_back, sorted)) == 0)) {
            rows        <- seq_along(date)
            rows[place] <- sorted
            return(list(rows = rows))
        }
    }
    list(note = list(in_order = character(), others = date_cols))
}

# A column name given as a string, as a symbol. group_by() would otherwise make
# a new column that holds the string.
unquoted_name <- function(quo) {
    expr <- rlang::quo_get_expr(quo)
    if (rlang::is_string(expr)) rlang::new_quosure(rlang::sym(expr), rlang::quo_get_env(quo)) else quo
}

# Name of the id column of nested data. nest_timeseries() and
# split_nested_timeseries() store it in the "id" attribute, as does
# fc_nested_fit() for Nested Model Tables. Nested data built by
# hand or by older versions has no attribute and uses the first column.
# That column is checked: a list column, a dot column such as .actual_data,
# or the first key of a composite key would mix up the logs of the series.
nested_id_text <- function(.data) {
    id_text <- attr(.data, "id", exact = TRUE)
    if (rlang::is_string(id_text) && id_text %in% names(.data)) {
        return(id_text)
    }
    id_text <- names(.data)[[1]]
    ids     <- .data[[id_text]]
    if (startsWith(id_text, ".") || is.list(ids) || anyDuplicated(ids) > 0) {
        rlang::abort(c(
            stringr::str_glue(
                "Column `{id_text}` cannot be used as the nested id: ",
                "it must be an atomic column with one row per series."
            ),
            i = "Nest with nest_timeseries(), or combine composite keys into one id column first."
        ))
    }
    id_text
}

#' Create train and test row indices for a time series
#'
#' @param .data A data frame in ascending date order.
#' @param .length_test The number of rows in the test set, taken from the end of
#'  `.data`.
#' @param .length_train Optional. The number of rows in the training set, taken from
#'  the rows before the test set. `NULL` (default) uses all of them.
#'
#' @return A list with the row numbers `idx_train` and `idx_test`. The function
#'  stops when fewer than 2 rows are left for training.
#'
#' @keywords internal
#' @export
make_ts_splits <- function(.data, .length_test, .length_train = NULL) {

    idx <- seq_len(nrow(.data))

    # print("idx")
    # print(idx)

    idx_test <- utils::tail(idx, n = .length_test)

    # print("idx_test")
    # print(idx_test)

    if (length(idx) <= .length_test) {
        rlang::abort(stringr::str_glue(
            "The data has {length(idx)} rows, so no rows are left for training ",
            "after the last {.length_test} rows (`.length_test`) are used for testing."
        ))
    }

    idx_train <- seq_len(length(idx) - length(idx_test))

    # print("idx_train")
    # print(idx_train)

    if (!is.null(.length_train)) {
        idx_train <- utils::tail(idx_train, n = .length_train)
    }

    if (length(idx_train) < 2) {
        rlang::abort(stringr::str_glue(
            "The training split has {length(idx_train)} row, and at least 2 are needed."
        ))
    }

    ret <- list(
        idx_train = idx_train,
        idx_test  = idx_test
    )

    class(ret) <- c("ts_split_indicies")

    return(ret)
}

#' @export
print.ts_split_indicies <- function(x, ...) {
    print(stringr::str_glue("split [{length(x$idx_train)}|{length(x$idx_test)}|{length(x$idx_test)+length(x$idx_train)}]"))
    invisible(x)
}

# Extract Train / Test Splits from Nested fcflow Data
#
# These function simplify extracting training and testing data, which is
# useful when developing preprocessing recipes for models using the `recipes` package.
#
# @param .data Data that has been nested and split with [nest_timeseries()] and [split_nested_timeseries()].
# @param .row_id The row number to extract from the nested data.
#
# @name extract_split

# The number of the series of each id, among those of `all_ids`. A missing id is a
# series too, which split() would leave out.
series_number <- function(ids, all_ids = ids) {
    match(refit_key_string(ids), unique(refit_key_string(all_ids)))
}
