# THE DATE COLUMN OF A MODEL ----
#
# Each row of a forecast or calibration has a date. Without `date_var`, forecast rows take
# the first date column after the recipe (row_date_name()) and actual rows a date column of
# the data (model_index_name()). These can be two different dates.
#
# `date_var` names the column. The name is kept in an attribute of the model, so that it
# stays with the model in tables, files, refits and parallel workers. The date of a row is
# then
# - the value of this column in the data, before the recipe, when the data has it as a date.
#   The rows are matched with forged_row_map();
# - otherwise the value of the column with this name after the recipe ("built" dates).
#
# The functions here decide which one it is. Everything else asks them.

named_date <- function(object) attr(object, "fc_date_var", exact = TRUE)

# A model that keeps the name `date_var`. NULL leaves an earlier name.
set_named_date <- function(object, date_var) {
    if (is.null(object) || is.null(date_var)) return(object)
    attr(object, "fc_date_var") <- date_var

    # Recursive models store the date that orders their rows
    if (inherits(object, recursive_classes)) {
        in_fit <- inherits(object, "workflow")
        spec   <- if (in_fit) object$fit$fit$spec else object$spec
        if (is.data.frame(spec$train_tail)) {
            index_col <- recursive_model_index_col(object, dplyr::ungroup(spec$train_tail), spec$id)
            if (in_fit) object$fit$fit$spec$index_col <- index_col else object$spec$index_col <- index_col
        }
    }
    object
}

without_named_date <- function(object) {
    attr(object, "fc_date_var") <- NULL
    object
}

# The models of a list or table with the name `date_var`
set_named_dates <- function(models, date_var) {
    if (is.null(date_var)) models else purrr::map(models, set_named_date, date_var = date_var)
}

has_named_dates <- function(models) any(purrr::map_lgl(models, function(m) !is.null(named_date(m))))

date_columns <- function(data) {
    if (is.data.frame(data)) timetk::tk_get_timeseries_variables(data) else character()
}

# `date_var` as the user gave it: NULL or one string. Evaluating it fails for most unquoted
# names, and gives a function for others, such as `date`.
check_date_var_arg <- function(date_var, call = rlang::caller_env()) {
    msg      <- "`date_var` must be one quoted column name, such as \"date\"."
    date_var <- tryCatch(date_var, error = function(e) rlang::abort(msg, parent = e, call = call))
    if (!is.null(date_var) && !(rlang::is_string(date_var) && nzchar(date_var))) rlang::abort(msg, call = call)
    invisible(date_var)
}

# Stops unless each model finds its named date in `data` or builds it in its recipe
check_named_dates <- function(models, data, data_name, call = rlang::caller_env()) {
    if (!is.data.frame(data)) return(invisible(NULL))
    data  <- posixlt_to_posixct(data)
    dates <- date_columns(data)
    for (object in models) {
        named <- named_date(object)
        if (is.null(named) || named %in% dates) next
        mold <- mold_or_prepared(object, data)
        if (is.null(built_dates(mold, named))) abort_named_date(named, data, mold, data_name, call)
    }
    invisible(NULL)
}

# The mold of a workflow. One that is not fitted yet only runs its recipe.
mold_or_prepared <- function(object, data) {
    if (!inherits(object, "workflow")) return(NULL)
    if (isTRUE(object$trained)) return(tryCatch(get_workflow_mold(object), error = function(e) NULL))
    withr::with_preserve_seed(tryCatch(
        suppressWarnings(suppressMessages(workflows::.fit_pre(object, data)$pre$mold)),
        error = function(e) NULL
    ))
}

abort_named_date <- function(named, data, mold, data_name, call = rlang::caller_env()) {
    dates <- date_columns(data)
    built <- setdiff(unlist(purrr::map(mold_tables(mold), date_columns)), dates)
    cli::cli_abort(c(
        "{.arg date_var} is not a date column of {.arg {data_name}}: {.val {named}}.",
        "x" = if (named %in% names(data)) "It holds {.obj_type_friendly {data[[named]]}}, and no date after preprocessing.",
        "i" = if (length(dates) > 0) {
            "The date columns of {.arg {data_name}} are {.val {dates}}."
        } else {
            "{.arg {data_name}} has no date columns."
        },
        "i" = if (length(built) > 0) "The recipe makes the date columns {.val {built}}."
    ), class = "fc_date_var_not_found", call = call)
}

# The processed columns of a mold or forge: the predictors, and those with a role of their own
mold_tables <- function(forged) {
    purrr::keep(c(list(forged$predictors), unname(as.list(forged$extras$roles))), is.data.frame)
}

# The dates `name` after the recipe, NULL when it is not a date column there
built_dates <- function(forged, name) {
    for (tbl in mold_tables(forged)) {
        if (name %in% date_columns(tbl)) return(posixlt_to_posixct(tbl[[name]]))
    }
    NULL
}

# The date column of the data behind the named date: the named one itself or, when the
# recipe builds it, the date column that it is computed from, such as `date` for
# month = floor_date(date). The name itself when there is none, such as for text.
named_index_name <- function(object, data) {
    named <- named_date(object)
    dates <- date_columns(data)
    if (named %in% dates) return(named)
    source <- built_from(object, named, data)
    if (source %in% dates) source else named
}

# The date column that the recipe computes the date `name` from, NA for none: `name`
# changes when this column does
built_from <- function(object, name, data = NULL) {

    blueprint <- if (inherits(object, "workflow")) stored_blueprint(object)
    if (!inherits(blueprint$recipe, "recipe")) return(NA_character_)

    rows <- recipe_template(object)
    if (!is.data.frame(rows) || nrow(rows) == 0) rows <- data
    if (!is.data.frame(rows)) return(NA_character_)
    rows   <- posixlt_to_posixct(utils::head(dplyr::ungroup(rows), 50))
    before <- built_dates(forge_again(rows, blueprint), name)
    if (is.null(before)) return(NA_character_)

    for (col in intersect(date_columns(rows), blueprint$recipe$var_info$variable)) {
        moved        <- rows
        moved[[col]] <- moved[[col]] + if (inherits(moved[[col]], "POSIXct")) 400 * 86400 else 400
        if (!identical(built_dates(forge_again(moved, blueprint), name), before)) return(col)
    }
    NA_character_
}

# The named dates of the rows that the recipe returned (`forged`) for `data`, NULL when they
# are not known. `row_map` holds the row of `data` behind each one.
named_row_dates <- function(object, data, forged, row_map) {
    named <- named_date(object)
    if (named %in% date_columns(data)) {
        return(if (!is.null(row_map)) posixlt_to_posixct(data[[named]])[row_map])
    }
    built_dates(forged, named)
}

# forged_row_map() can fail for rows whose dates the recipe changed. With a named date the
# rows are also followed by a column of row numbers when these stay in order.
follow_rows <- function(data, predictors, blueprint) {
    marks <- forge_row_marks(data, predictors, blueprint)
    if (!is.null(marks) && !is.unsorted(marks)) return(marks)
    if (nrow(data) == nrow(predictors) && rows_stay_in_place(data, predictors, blueprint)) seq_len(nrow(data))
}


# CALIBRATION DATA WITH A NAMED DATE ----

# Records the named date in the calibration data `cal` of `data`. Dates that the recipe
# built are not those of the data, which `h` extends, so both are kept.
keep_named_dates <- function(object, cal, data) {

    named <- named_date(object)
    name  <- names(cal)[1]
    attr(cal, "fc_date_var") <- named
    if (!name %in% date_columns(data)) return(cal)

    if (name != named) {
        # Predicted rows are in the order of the recipe, stored fitted values in that of the data
        for (recipe_order in c(TRUE, FALSE)) {
            rows <- model_seen_dates(object, data, named, recipe_order = recipe_order)
            raw  <- if (recipe_order) data[[name]][rows$map] else data[[name]]
            if (length(raw) == nrow(cal) && identical(rows$shown, cal[[1]])) {
                attr(cal, "fc_built_dates") <- list(built = rows$shown, data = raw)
                break
            }
        }
    }

    # A few dates do not show the frequency
    if (nrow(cal) < 10 && inherits(object, "workflow") && nrow(cal) > 0) {
        attr(cal, "fc_earlier_dates") <- tryCatch({
            shown <- row_date_name(get_workflow_mold(object)$predictors)
            seen  <- if (is.na(shown)) data[[name]] else model_seen_dates(object, data, shown)$dates
            earlier_data_dates(object, name, sort(data[[name]]), sort(seen))
        }, error = function(e) NULL)
    }
    cal
}

# The calibration data `cal` with the dates that the data had before the recipe, for a new
# forecast: each date then goes through the recipe once. `raw` tells that it has them
# already. Stops when it was calibrated with other dates than the model has now.
named_calibration <- function(object, cal, raw = FALSE, h = NULL, call = rlang::caller_env()) {

    named <- named_date(object)
    if (is.null(named) || !is.data.frame(cal)) return(cal)
    name  <- names(cal)[1]

    if (identical(attr(cal, "fc_date_var", exact = TRUE), named)) {
        if (raw || name == named) return(cal)
        stored <- attr(cal, "fc_built_dates", exact = TRUE)
        rows   <- if (identical(cal[[1]], stored$built)) {
            seq_len(nrow(cal))
        } else if (!is.null(stored) && !anyDuplicated(stored$built)) {
            match_dates(cal[[1]], stored$built)
        }
        if (!is.null(rows) && !anyNA(rows)) {
            cal[[1]] <- stored$data[rows]
            return(cal)
        }
    } else {
        # Calibrated without this name. The dates of the data can be known all the same.
        source <- c(named, built_from(object, named))
        if (name %in% source && (raw || (name == named && keeps_data_date(object, name)))) return(cal)
        stored <- attr(match_data_dates(cal), "fc_data_dates", exact = TRUE)
        if (!is.null(h) && isTRUE(stored$name %in% source)) {
            return(tibble::tibble(!!stored$name := stored$dates))
        }
    }

    cli::cli_abort(c(
        "The calibration data does not have the dates of {.code date_var = {.val {named}}}.",
        "i" = "Run {.fn fc_calibrate} again with {.arg date_var}, or give {.arg new_data} instead of {.arg h}."
    ), class = "fc_date_var_calibration", call = call)
}

# TRUE when the date `name` of the data is the date after the recipe as well
keeps_data_date <- function(object, name) {
    if (!inherits(object, "workflow")) return(TRUE)
    shown <- row_date_name(get_workflow_mold(object)$predictors)
    if (is.na(shown)) return(TRUE)
    identical(date_origins(shown, stored_blueprint(object)), name) && !recipe_changes_dates(object, shown)
}

# Named calibration data of all models of a table, for a forecast without new data
named_calibrations <- function(object, h = NULL, call = rlang::caller_env()) {
    models <- object$.model
    cals   <- object$.calibration_data
    if (!has_named_dates(models)) return(cals)
    raw <- rep(FALSE, length(cals))
    if (is_calibrated_on_resamples(object)) {
        # Models with another date column have a window of their own
        named <- purrr::map_chr(models, function(m) named_date(m) %||% NA_character_)
        for (nm in unique(named)) {
            same       <- named %in% nm
            window     <- latest_resample_window(if (any(purrr::map_lgl(cals[same], is.data.frame))) object[same, ] else object)
            raw[same]  <- isTRUE(attr(window, "fc_raw_dates", exact = TRUE))
            cals[same] <- list(window)
        }
    }
    # purrr would wrap the error
    lapply(seq_along(models), function(i) named_calibration(models[[i]], cals[[i]], raw = raw[i], h = h, call = call))
}

# Data with earlier dates of the column `name`, for fill_short_index(): dates of the data,
# or dates after a recipe that leaves this column as it is
named_date_sources <- function(object, calibration_data, name, actual_data) {
    earlier <- attr(calibration_data, "fc_earlier_dates", exact = TRUE)
    fit_obj <- if (inherits(object, "workflow")) object$fit$fit else object
    kept    <- keeps_data_date(object, name)
    list(
        if (kept && is_fc_model(object)) fit_obj$fit$data,
        if (kept && inherits(object, "workflow")) get_workflow_mold(object)$predictors,
        if (length(earlier) > 0) tibble::tibble(!!name := earlier),
        recipe_template(object),
        actual_data
    )
}

abort_no_dates_to_extend <- function(named, call = rlang::caller_env()) {
    cli::cli_abort(c(
        "{.arg h} cannot extend the dates of {.code date_var = {.val {named}}}: the data has no date column that they come from.",
        "i" = "Use {.arg new_data} instead of {.arg h}."
    ), call = call)
}


# WARNING ABOUT A GUESSED DATE ----
#
# Without `date_var`, the date after the recipe can be another one than that of the actual
# rows, or one that is not the date of the series. A model whose recipe created its date
# tells this with a condition of class "fc_date_guess" where its data is processed anyway.
# The calling function collects these for all models, and warns once.

# A log of guesses. `watch()` evaluates an expression for a model and notes its conditions.
date_guess_log <- function() {
    found <- list()
    add   <- function(model_id, guess) {
        if (!is.null(guess)) found[[length(found) + 1]] <<- c(list(model_id = model_id), guess[c("kind", "used", "other", "source")])
    }
    list(
        add   = add,
        get   = function() unique(found),
        watch = function(model_id, expr) {
            withCallingHandlers(expr, fc_date_guess = function(cnd) add(model_id, cnd))
        }
    )
}

# Signals that the forecast rows get a date that the recipe created, when the date column
# of the data that the actual rows get has other dates
signal_created_date <- function(object, data, predictors, row_map) {
    # A failure here must not stop the forecast
    guess <- tryCatch(created_date(object, data, predictors, row_map), error = function(e) NULL)
    if (!is.null(guess)) rlang::inject(rlang::signal("", class = "fc_date_guess", !!!guess))
    invisible(NULL)
}

created_date <- function(object, data, predictors, row_map) {

    if (!inherits(object, "workflow") || !is.null(named_date(object))) return(NULL)
    dates <- date_columns(data)
    used  <- row_date_name(predictors)
    if (length(dates) == 0 || is.na(used)) return(NULL)
    if (date_origins(used, get_workflow_mold(object)$blueprint) %in% dates) return(NULL)

    other <- model_index_name(object, data)
    shown <- predictors[[used]]
    given <- data[[other]]
    same  <- if (is.null(row_map)) {
        all(day_text(given) %in% day_text(shown))
    } else {
        same_row_dates(shown, given[row_map])
    }
    if (same) return(NULL)
    list(kind = "created", used = used, other = other, source = built_from(object, used, data))
}

# TRUE when two dates of the same rows mean the same: equal, the same clock time in another
# time zone, or the same day or month in another class
same_row_dates <- function(x, y) {
    x <- posixlt_to_posixct(x)
    y <- posixlt_to_posixct(y)
    if (inherits(x, "POSIXct") && inherits(y, "POSIXct")) {
        same <- function(x, y) identical(is.na(x), is.na(y)) && all(x == y, na.rm = TRUE)
        return(same(as.numeric(x), as.numeric(y)) || same(format(x), format(y)))
    }
    # Several times of one day are not the same as this day
    if (length(unique(x)) < length(unique(y))) return(FALSE)
    for (period in c("yearmon", "yearqtr")) {
        if (inherits(x, period) || inherits(y, period)) {
            as_period <- getExportedValue("zoo", paste0("as.", period))
            return(isTRUE(all.equal(as.numeric(as_period(x)), as.numeric(as_period(y)))))
        }
    }
    utc <- function(x) if (inherits(x, "POSIXct")) format(x, "%Y-%m-%d", tz = "UTC") else day_text(x)
    identical(day_text(x), day_text(y)) || identical(utc(x), utc(y))
}

day_text <- function(x) {
    if (inherits(x, "POSIXt")) format(x, "%Y-%m-%d") else as.character(as.Date(x))
}

# The guess that a date column of the data is not the date of the series, NULL without one.
# It takes two signs. The dates have no regular step while those of another date column that
# the recipe got do. And the rows do not follow these dates, but do follow the other ones: an
# irregular series is in the order of its dates as well.
# Judged on the data of the recipe, or `data` when it has too few rows.
unlikely_date <- function(object, data) {

    if (!inherits(object, "workflow") || !is.null(named_date(object)) || !is.data.frame(data)) return(NULL)
    mold    <- get_workflow_mold(object)
    data    <- posixlt_to_posixct(dplyr::ungroup(data))
    inputs  <- c(names(mold$blueprint$ptypes$predictors), mold$blueprint$recipe$var_info$variable)
    dates   <- intersect(date_columns(data), inputs)
    if (length(dates) < 2) return(NULL)

    used <- row_date_name(mold$predictors)
    used <- if (is.na(used)) model_index_name(object, data) else date_origins(used, mold$blueprint)
    if (!used %in% dates) return(NULL)

    rows <- posixlt_to_posixct(recipe_template(object))
    if (!is.data.frame(rows) || nrow(rows) < 10 || !all(dates %in% date_columns(rows))) rows <- data
    if (nrow(rows) < 10 || is_regular_date(rows[[used]])) return(NULL)

    others <- purrr::keep(setdiff(dates, used), function(other) {
        is_regular_date(rows[[other]]) && !follows_date(rows[[other]], rows[[used]])
    })
    if (length(others) == 0) return(NULL)

    groups <- row_groupings(dplyr::ungroup(rows))
    for (other in others) {
        if (rows_follow_other(rows[[used]], rows[[other]], groups)) {
            return(list(kind = "irregular", used = used, other = other, source = NA_character_))
        }
    }
    NULL
}

# The ways to split rows into series, as group numbers: all rows together, by each column
# that repeats its values, and by all such text and factor columns together. The columns with
# the ids are not known here.
row_groupings <- function(rows) {
    keep   <- setdiff(names(rows)[purrr::map_lgl(rows, function(x) is.atomic(x) && is.null(dim(x)))], date_columns(rows))
    groups <- purrr::map(rows[keep], function(x) match(x, unique(x)))
    groups <- purrr::keep(groups, function(g) max(g) <= nrow(rows) / 2)
    labels <- groups[purrr::map_lgl(rows[names(groups)], function(x) is.character(x) || is.factor(x))]
    if (length(labels) > 1) {
        all_labels <- do.call(paste, labels)
        groups     <- c(groups, list(match(all_labels, unique(all_labels))))
    }
    c(list(rep(1L, nrow(rows))), unname(groups))
}

# TRUE when the rows of each series go through the dates `other` in order, while `used` is
# the same for a whole series, such as a launch date, or in no order. Any split into series
# in which `used` can be the date counts for it.
rows_follow_other <- function(used, other, groups) {

    # The steps from row to row within the series, NULL for a split into too small groups
    steps_of <- function(date) {
        date <- as_days(date)
        purrr::map(groups, function(g) {
            rows  <- order(g)
            steps <- diff(date[rows])[diff(g[rows]) == 0]
            steps <- steps[!is.na(steps)]
            if (length(steps) > 0 && length(steps) >= length(date) / 2) steps
        })
    }
    # The share of the steps in the most common direction. Newest rows can come first.
    one_way <- function(steps) if (length(steps) == 0) 0 else max(mean(steps > 0), mean(steps < 0))

    used  <- steps_of(used)
    if (any(purrr::map_dbl(used, one_way) >= 0.9)) return(FALSE)
    other <- purrr::map_dbl(steps_of(other), one_way) >= 0.9
    if (!any(other)) return(FALSE)

    constant <- purrr::map_lgl(used, function(steps) !is.null(steps) && all(steps == 0))
    if (any(constant & other)) return(TRUE)
    # Rows sorted by date repeat a date for each series
    all(purrr::map_dbl(used, function(steps) one_way(steps[steps != 0])) < 0.8)
}

# Dates in days
as_days <- function(x) {
    as.numeric(x) * if (inherits(x, "POSIXct")) 1 / 86400 else if (inherits(x, c("yearmon", "yearqtr"))) 365.25 else 1
}

# TRUE when most steps between the distinct dates are about the same. Months have 28 to 31
# days, and weekends or holidays interrupt a daily series.
is_regular_date <- function(x) {
    steps <- diff(sort(unique(as_days(x))))
    if (length(steps) < 3) return(FALSE)
    middle <- stats::median(steps)
    mean(abs(steps - middle) <= 0.12 * middle) >= 0.7
}

# TRUE when the date `x` seems to be made from `date`, such as the day or month of a time.
# It is regular also when the series is not.
follows_date <- function(x, date) {
    x    <- as_days(x)
    date <- as_days(date)
    x    <- x[order(date, x)]
    date <- sort(date, na.last = TRUE)
    if (is.unsorted(x, na.rm = TRUE)) return(FALSE)
    step <- stats::median(diff(sort(unique(x))))
    length(unique(x)) < length(unique(date)) || all(abs(x - date) <= step, na.rm = TRUE)
}

# The guesses of unlikely_date() for the models of a table. A failure here must not stop
# the forecast.
log_unlikely_dates <- function(log, models, model_ids, data) {
    purrr::walk2(models, model_ids, function(object, model_id) {
        log$add(model_id, tryCatch(unlikely_date(object, data), error = function(e) NULL))
    })
}

warn_date_guesses <- function(log) {

    found <- log$get()
    if (length(found) == 0) return(invisible(NULL))

    key   <- purrr::map_chr(found, function(x) paste(x$kind, x$used, x$other, sep = "\r"))
    lines <- purrr::map(unique(key), function(k) {
        ids    <- sort(unique(unlist(purrr::map(found[key == k], "model_id"))))
        x      <- found[[match(k, key)]]
        models <- paste0(if (length(ids) > 1) "Models " else "Model ", paste(ids, collapse = ", "))
        if (x$kind == "created") {
            paste0(
                models, ": the predictions get the date `", x$used, "`, which the recipe makes. The data has other dates in `",
                x$other, "`, which the actual values get."
            )
        } else {
            paste0(
                models, ": the predictions get the date `", x$used, "`, which has no regular time step. The dates in `",
                x$other, "` have one, and the rows follow them."
            )
        }
    })
    lines  <- unlist(lines)
    choice <- unique(unlist(purrr::map(found, function(x) stats::na.omit(c(x$source, x$other, x$used)))))
    rlang::warn(c(
        "The date column of some models is a guess, and can be the wrong one:",
        stats::setNames(lines, rep("x", length(lines))),
        "i" = paste0("Name the column with the dates of the rows: ", paste0("`date_var = \"", choice, "\"`", collapse = " or "), ".")
    ), class = "fc_date_column_guessed")
    invisible(NULL)
}
