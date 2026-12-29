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

# Stops unless each model finds its named date in `data` or builds it in its recipe. One
# model without a date stops the call for all of them: a model that fails later would only be
# left out, or be one of "all models failed". `all_data` is a list with the data of all series
# when `data` has only the first one. Without a named date nothing here looks at `data`, and data
# that is not a data frame is left to the checks of the caller.
check_named_dates <- function(models, data, data_name, model_ids = seq_along(models), all_data = list(data),
                              call = rlang::caller_env()) {
    if (!has_named_dates(models) || !is.data.frame(data)) return(invisible(NULL))
    data  <- posixlt_to_posixct(dplyr::ungroup(data))
    dates <- date_columns(data)
    found <- purrr::map(models, function(object) {
        named <- named_date(object)
        if (is.null(named) || named %in% dates) list(ok = TRUE) else find_built_date(object, data, named)
    })
    bad <- which(!purrr::map_lgl(found, "ok"))
    if (length(bad) == 0) return(invisible(NULL))

    first <- found[[bad[1]]]
    named <- named_date(models[[bad[1]]])
    if (!named %in% names(data)) abort_named_date(named, data, first$mold, data_name, call)
    same <- bad[purrr::map_lgl(models[bad], function(object) identical(named_date(object), named))]
    abort_not_a_date(
        named, data, first, data_name,
        values    = purrr::map(purrr::keep(all_data, is.data.frame), named),
        model_ids = if (length(same) < length(models)) model_ids[same],
        call      = call
    )
}

# Does the recipe of a model make the date `named`, which is not a date in `data`? Returns
# `ok`, the `mold` that tells, whether the model was trained on a real date (`trained_date`)
# and the `error` of a recipe that fails. A refit needs the column types of the first fit, so
# the mold of a fitted workflow tells for it as well.
find_built_date <- function(object, data, named) {

    out <- list(ok = FALSE)
    if (!inherits(object, "workflow")) return(out)
    if (isTRUE(object$trained)) {
        out$mold <- tryCatch(get_workflow_mold(object), error = function(e) NULL)
    } else {
        # A workflow that is not fitted yet only runs its recipe
        withr::with_preserve_seed(tryCatch(
            out$mold <- suppressWarnings(suppressMessages(workflows::.fit_pre(object, data)$pre$mold)),
            error = function(e) out$error <<- e
        ))
    }

    # The recipe did not make the date when the training data had it
    out$trained_date <- named %in% names(data) && named %in% date_columns(trained_column(out$mold$blueprint, named))
    out$ok           <- !out$trained_date && !is.null(built_dates(out$mold, named))

    # The mold shows the training data. When `data` lacks the column, the recipe has to make it from `data`.
    if (out$ok && isTRUE(object$trained) && !named %in% names(data)) {
        out$mold <- forge_without_outcomes(data, stored_blueprint(object))
        out$ok   <- !is.null(built_dates(out$mold, named)) || !needs_missing_columns(object, data, named)
    }
    out
}

# forge_again() for data that can lack the outcomes
forge_without_outcomes <- function(data, blueprint) {
    outcomes <- blueprint$ptypes$outcomes
    for (nm in setdiff(names(outcomes), names(data))) data[[nm]] <- vctrs::vec_init(outcomes[[nm]], nrow(data))
    forge_again(data, blueprint)
}

# Does the date `named` after the recipe come from columns that `data` lacks? It does when it
# was such a column in the training data, or when it changes with them. A recipe that fails
# for another missing column keeps its own error.
needs_missing_columns <- function(object, data, named) {
    blueprint <- stored_blueprint(object)
    if (!is.null(trained_column(blueprint, named))) return(TRUE)

    rows <- recipe_template(object)
    if (!is.data.frame(rows) || nrow(rows) == 0) return(FALSE)
    rows   <- posixlt_to_posixct(utils::head(dplyr::ungroup(rows), 50))
    before <- built_dates(forge_again(rows, blueprint), named)
    dates  <- date_columns(rows)
    for (nm in setdiff(names(rows), c(names(data), names(blueprint$ptypes$outcomes)))) {
        rows[[nm]] <- if (nm %in% dates) move_dates(rows[[nm]]) else vctrs::vec_init(rows[[nm]], nrow(rows))
    }
    after <- built_dates(forge_again(rows, blueprint), named)
    !is.null(before) && !is.null(after) && !identical(after, before)
}

# Other dates than `x`
move_dates <- function(x) x + if (inherits(x, "POSIXct")) 400 * 86400 else 400

# The empty table that holds the training type of the column `name`, before the recipe. NULL
# when no table has it. hardhat keeps columns with a role of their own, such as "ID", apart
# from the predictors, and leaves out those that new data does not need (`bake = FALSE` in
# recipes::update_role_requirements()). The recipe itself still knows these.
trained_column <- function(blueprint, name) {
    tables <- c(list(blueprint$ptypes$predictors), unname(as.list(blueprint$extra_role_ptypes)), list(blueprint$recipe$ptype))
    purrr::detect(tables, function(tbl) name %in% names(tbl))
}

abort_named_date <- function(named, data, mold, data_name, call = rlang::caller_env()) {
    dates <- date_columns(data)
    built <- setdiff(unlist(purrr::map(mold_tables(mold), date_columns)), dates)
    cli::cli_abort(c(
        "{.arg date_var} is not a date column of {.arg {data_name}}: {.val {named}}.",
        "i" = if (length(dates) > 0) {
            "The date columns of {.arg {data_name}} are {.val {dates}}."
        } else {
            "{.arg {data_name}} has no date columns."
        },
        "i" = if (length(built) > 0) "The recipe makes the date columns {.val {built}}."
    ), class = "fc_date_var_not_found", call = call)
}


# A NAMED COLUMN THAT IS NOT A DATE ----
#
# The user converts the column: text such as 05/01/2024 has several meanings. The message
# only shows code or functions that were tried on the values. rlang::abort() keeps the code
# as it is, while cli would wrap it and join spaces in names.

abort_not_a_date <- function(named, data, found, data_name, values, model_ids = NULL, call = rlang::caller_env()) {

    dates  <- date_columns(data)
    built  <- setdiff(unlist(purrr::map(mold_tables(found$mold), date_columns)), c(dates, named))
    quoted <- function(x) paste0("\"", x, "\"", collapse = ", ")
    advice <- tryCatch(date_advice(values, named), error = function(e) list(fix = general_date_fix))

    rlang::abort(c(
        paste0("`date_var` names a column that is not a date: \"", named, "\" in `", data_name, "` is ", column_type(data[[named]]), "."),
        "x" = if (isTRUE(found$trained_date)) {
            "The model was trained on data with real dates in this column."
        } else if (!is.null(found$error)) {
            paste0("The recipe stopped with this column: ", gsub("\\s*\n\\s*", " ", cli::ansi_strip(conditionMessage(found$error))))
        } else if (inherits(found$mold$blueprint, "recipe_blueprint")) {
            "The recipe does not turn it into a date."
        },
        "x" = advice$reason,
        "i" = advice$fix,
        " " = advice$code,
        "i" = if (isTRUE(found$trained_date)) {
            paste0("Do this in `", data_name, "`, and then run the function again.")
        } else if (identical(data_name, "nested_data")) {
            "Do this before `extend_timeseries()` and `nest_timeseries()`, and before you make the recipes."
        } else {
            "Do this in all your data before you make the recipes and fit the models. Make existing ones again."
        },
        "i" = if (length(dates) > 0) paste0("The date columns of `", data_name, "` are ", quoted(dates), "."),
        "i" = if (length(built) > 0) paste0("The recipe makes the date columns ", quoted(built), "."),
        "i" = if (length(model_ids) > 0) paste0("Models without this date: ", paste(model_ids, collapse = ", "), ".")
    ), class = c("fc_date_var_not_a_date", "fc_date_var_not_found"), call = call)
}

column_type <- function(x) {
    if (is.factor(x)) return("a factor")
    if (is.character(x)) return("text (character)")
    if (is.numeric(x) && !is.object(x)) return(paste0("numbers (", typeof(x), ")"))
    paste0("of class ", paste(class(x), collapse = "/"))
}

general_date_fix <- "Convert the column to a date."

# What is wrong with the values of the column `name`, and how to make them dates: `reason`,
# `fix` and `code`. `values` is a list with the column of each data set.
date_advice <- function(values, name) {

    n_values <- sum(lengths(values))
    if (n_values == 0) return(list(reason = "It has no values.", fix = general_date_fix))
    if (all(purrr::map_lgl(values, function(x) all(is.na(x))))) {
        return(list(reason = "All its values are missing.", fix = "Fill in the dates, as a date column."))
    }
    is_text <- function(x) is.character(x) || is.factor(x)
    if (!all(purrr::map_lgl(values, is_text))) {
        is_number <- all(purrr::map_lgl(values, is.numeric))
        return(list(
            reason = if (is_number) "Numbers do not tell what they count, such as days, seconds or years, and from which date.",
            fix    = if (is_number) "If the numbers stand for dates, convert the column to a date." else general_date_fix
        ))
    }

    text    <- unlist(purrr::map(values, as.character))
    text    <- text[!is.na(text)]
    value   <- unique(text)
    such_as <- function(x) {
        x <- utils::head(unique(x), 3)
        x <- ifelse(nchar(x) > 40, paste0(substr(x, 1, 40), "..."), x)
        paste0("such as ", paste(encodeString(x, quote = "\""), collapse = ", "))
    }
    count <- function(bad) paste0(sum(text %in% bad), " of ", length(text), " values")
    correct_fix <- "Correct these values or replace them with `NA`. Then convert the column to a date."

    # yyyy-mm-dd
    iso  <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", value)
    real <- iso & !is.na(as.Date(value, format = "%Y-%m-%d"))
    if (all(real)) {
        code <- date_code(values, name)
        return(list(
            reason = if (!is.null(code)) "Its values are dates written as text.",
            fix    = if (is.null(code)) general_date_fix else "Convert the column to a date (`data` stands for your data):",
            code   = code
        ))
    }
    if (any(iso)) {
        bad <- value[!real]
        return(list(
            reason = paste0(count(bad), " are not real dates in the form yyyy-mm-dd, ", such_as(bad), "."),
            fix    = correct_fix
        ))
    }

    # Other formats, with the lubridate functions that read all values
    reads <- function(fn) purrr::map_lgl(fn, function(f) !anyNA(read_dates(value, f)))
    all_like <- function(pattern) all(grepl(pattern, value))
    use  <- function(fn, what) list(
        reason = paste0("Its values are text, ", such_as(value), "."),
        fix    = paste0("If the values are ", what, ", convert the column with `lubridate::", fn, "()`.")
    )
    sep <- "[-/. ]"
    if (all_like(paste0("^([0-9]{4}", sep, "[0-9]{1,2}", sep, "[0-9]{1,2}|[0-9]{8})$")) && reads("ymd")) {
        return(use("ymd", "year, month and day"))
    }
    if (all_like(paste0("^[0-9]{4}", sep, "[0-9]{1,2}$")) && reads("ym")) return(use("ym", "year and month"))
    if (all_like(paste0("^([0-9]{1,2}|[[:alpha:]]+)", sep, "[0-9]{4}$")) && reads("my")) return(use("my", "month and year"))

    # The function for a time has to fit: others can read a wrong date
    has_time <- grepl(":", value)
    time <- if (!any(has_time)) "" else if (all_like("^[^:]+[0-9]:[0-9]{2}:[0-9]{2}")) "_hms" else
        if (all_like("^[^:]+[0-9]:[0-9]{2}[^:]*$")) "_hm"
    fn <- paste0("ymd", time)
    if (isTRUE(nzchar(time)) && all_like("^[0-9]{4}-[0-9]{2}-[0-9]{2}[T ]") && reads(fn)) {
        out     <- use(fn, "dates with a time")
        out$fix <- paste(out$fix, "Its argument `tz` sets the time zone.")
        return(out)
    }

    # Three parts, such as 05/01/2024 or 5 Jan 2024
    end   <- if (isTRUE(nzchar(time))) "[T ]" else "$"
    parts <- paste0(
        "^[0-9]{8}$|^[0-9]{1,2}", sep, "[0-9]{1,2}", sep, "([0-9]{4}|[0-9]{2})", end,
        "|^([0-9]{1,2}[-/. ]+[[:alpha:]]+|[[:alpha:]]+[-/. ]+[0-9]{1,2})[-/., ]+([0-9]{4}|[0-9]{2})", end
    )
    if (!is.null(time) && all_like(parts)) {
        fn    <- paste0(c("dmy", "mdy"), time)
        dates <- purrr::map(fn, function(f) !is.na(read_dates(value, f)))
        read  <- dates[[1]] | dates[[2]]
        if (any(read)) {
            if (!all(read)) return(list(
                reason = paste0(count(value[!read]), " cannot be read as a date, ", such_as(value[!read]), "."),
                fix    = correct_fix
            ))
            fits <- purrr::map_lgl(dates, all)
            if (!any(fits)) return(list(
                reason = paste0("Its values mix several orders of day and month, ", such_as(value), "."),
                fix    = "Write all values in one format, such as yyyy-mm-dd. Then convert the column to a date."
            ))
            return(list(
                reason = paste0("The order of day and month cannot be determined safely from text, ", such_as(value), "."),
                fix    = paste0(
                    "Convert the column with `lubridate::", fn[1], "()` if the day comes first, or with `lubridate::",
                    fn[2], "()` if the month comes first.",
                    if (!all(fits)) paste0(" `", fn[!fits], "()` cannot read all of these values.")
                )
            ))
        }
    }
    list(
        reason = paste0("Its values are not dates in one known format, ", such_as(value), "."),
        fix    = "Write all values in one format, such as yyyy-mm-dd. Then convert the column to a date."
    )
}

read_dates <- function(x, fn) {
    suppressWarnings(tryCatch(getExportedValue("lubridate", fn)(x, quiet = TRUE), error = function(e) rep(NA, length(x))))
}

# The line that converts a column with text such as 2024-01-31, NULL when none works for all `values`
date_code <- function(values, name) {
    column <- if (make.names(name) == name) name else paste0("`", gsub("([`\\\\])", "\\\\\\1", name), "`")
    column <- paste0("data$", column)
    for (code in c("as.Date(%s)", "as.Date(as.character(%s))")) {
        works <- purrr::map_lgl(values, function(x) {
            expected <- as.Date(as.character(x), format = "%Y-%m-%d")
            made     <- tryCatch(eval(str2lang(sprintf(code, "x"))), error = function(e) NULL)
            identical(as.numeric(made), as.numeric(expected))
        })
        if (all(works)) return(paste0(column, " <- ", sprintf(code, column)))
    }
    NULL
}

# The processed columns of a mold or forge: the predictors, and those with a role of their own.
# timetk cannot look for dates in a table without columns, such as a role that new data lacks.
mold_tables <- function(forged) {
    tables <- c(list(forged$predictors), unname(as.list(forged$extras$roles)))
    purrr::keep(tables, function(tbl) is.data.frame(tbl) && ncol(tbl) > 0)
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
    if (any(source %in% dates)) source else named
}

# The date column that the recipe computes the date `name` from: `name` changes when this
# column does. NA when it comes from no date column, such as from text, and character(0)
# when the recipe does not make it.
built_from <- function(object, name, data = NULL) {

    blueprint <- if (inherits(object, "workflow")) stored_blueprint(object)
    if (!inherits(blueprint$recipe, "recipe")) return(character())

    rows <- recipe_template(object)
    if (!is.data.frame(rows) || nrow(rows) == 0) rows <- data
    if (!is.data.frame(rows)) return(character())
    rows   <- posixlt_to_posixct(utils::head(dplyr::ungroup(rows), 50))
    before <- built_dates(forge_again(rows, blueprint), name)
    if (is.null(before)) return(character())

    for (col in intersect(date_columns(rows), blueprint$recipe$var_info$variable)) {
        moved        <- rows
        moved[[col]] <- move_dates(moved[[col]])
        if (!identical(built_dates(forge_again(moved, blueprint), name), before)) return(col)
    }
    NA_character_
}

# The dates of `data` before the recipe that tell training rows from later ones, NULL when
# the data has none. For a named date that the recipe builds, these are the dates that it is
# computed from. Without such dates, an unrelated date column does not take their place.
dates_before_model <- function(object, data) {
    named <- named_date(object)
    if (!is.null(named) && !named %in% date_columns(data)) {
        source <- built_from(object, named, data)
        if (length(source) == 1) {
            return(if (source %in% date_columns(data)) posixlt_to_posixct(data[[source]]))
        }
    }
    posixlt_to_posixct(model_own_index(object, data))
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

    # A date that the recipe builds from text, for example
    if (!is.null(h) && name == named && anyNA(built_from(object, named))) abort_no_dates_to_extend(named, call)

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
