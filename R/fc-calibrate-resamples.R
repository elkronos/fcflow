# CALIBRATION ON RESAMPLES ----
#
# fc_calibrate() with a set of resamples (forecast origins) as `new_data`. Each
# model is refitted on the analysis rows of every origin and predicts its
# assessment rows. The calibration rows of all origins are stacked, with two
# more columns than a calibration on a test set has:
#   .resample  the origin a row belongs to
#   .horizon   the number of periods ahead: the position of the row's date among the
#              dates of the origin's assessment rows (of its own series with `id`)
# Functions that read calibration data use the helpers below, so that these
# columns are not taken for a series id.

resample_cols <- c(".resample", ".horizon")

# TRUE for an rset such as timetk::time_series_cv() returns, also after a dplyr
# verb dropped its class
is_resamples <- function(x) {
    is.data.frame(x) && "splits" %in% names(x) && is.list(x[["splits"]]) &&
        nrow(x) > 0 && all(purrr::map_lgl(x[["splits"]], inherits, "rsplit"))
}

# TRUE when one calibration data frame comes from resamples
is_resampled_calibration <- function(cal) {
    is.data.frame(cal) && all(resample_cols %in% names(cal))
}

# TRUE when a Model Table was calibrated on resamples
is_calibrated_on_resamples <- function(object) {
    ".calibration_data" %in% names(object) &&
        any(purrr::map_lgl(object$.calibration_data, is_resampled_calibration))
}

# Names of the id columns in one calibration data frame. It holds the index,
# .actual, .prediction and .residuals, plus the id when calibrated with `id`.
calibration_id_cols <- function(cal) {
    if (!is.data.frame(cal)) return(character())
    extra <- c(".actual", ".prediction", ".residuals")
    if (is_resampled_calibration(cal)) extra <- c(extra, resample_cols)
    setdiff(names(cal)[-1], extra)
}

# The dates that `h` extends: those of the latest origin. Taken from the model whose
# calibration ends last, so that a model that failed for the latest origin is
# forecast for the same dates as the others.
latest_resample_window <- function(object) {
    cals <- purrr::keep(object$.calibration_data, is_resampled_calibration)
    ends <- purrr::map_dbl(cals, function(cal) max(as.numeric(cal[[1]]), na.rm = TRUE))
    cal  <- cals[[which.max(ends)]]
    last <- cal$.resample[which.max(as.numeric(cal[[1]]))]

    # Rows of the latest origin can have been removed since the calibration
    origin <- attr(cal, "fc_origin_dates", exact = TRUE)
    is_named <- !is.null(attr(cal, "fc_date_var", exact = TRUE)) && isTRUE(origin$resample %in% cal$.resample)
    if (is_named || identical(origin$resample, last)) {
        window <- tibble::tibble(!!names(cal)[1] := origin$dates)
        # See named_calibration(). Without a name at the calibration, the latest origin is
        # not known when several end with the same date, such as the month.
        at_end <- cal$.resample[as.numeric(cal[[1]]) %in% max(as.numeric(cal[[1]]), na.rm = TRUE)]
        attr(window, "fc_date_var")  <- attr(cal, "fc_date_var", exact = TRUE)
        attr(window, "fc_raw_dates") <- if (has_named_dates(object$.model) && (is_named || length(unique(at_end)) == 1)) TRUE
        return(window)
    }

    cal[cal$.resample %in% last, setdiff(names(cal), resample_cols), drop = FALSE]
}

# The dates of the assessment rows of one origin as in the data: those of the
# calibration rows went through the recipe, which can change them. A window of
# one or two dates does not show the frequency of the series, which `h` needs to
# extend it, so training dates fill it up to 10 dates.
origin_dates <- function(split, models) {
    train <- sort(unique(table_index(models, rsample::analysis(split))))
    test  <- sort(table_index(models, rsample::assessment(split)))
    c(utils::tail(train, max(0, 10 - length(unique(test)))), test)
}

# Position of each date among the sorted distinct dates of its group
date_rank <- function(dates, groups = NULL) {
    dates <- as.numeric(dates)
    if (is.null(groups)) return(match(dates, sort(unique(dates))))
    out  <- rep(NA_integer_, length(dates))
    rows <- split(seq_along(dates), groups, drop = TRUE)
    for (i in rows) out[i] <- match(dates[i], sort(unique(dates[i])))
    out
}

# One label per origin: the id column(s) of the resamples
resample_labels <- function(resamples) {
    id_cols <- grep("^id[0-9]*$", names(resamples), value = TRUE)
    labels  <- if (length(id_cols) > 0) {
        do.call(paste, c(lapply(id_cols, function(col) as.character(resamples[[col]])), sep = "_"))
    } else {
        paste0("Slice", seq_len(nrow(resamples)))
    }
    make.unique(labels, sep = "_")
}

# Stops unless every origin forecasts dates after its training dates. Folds
# drawn at random, or a split with lagged rows, would test on known data.
check_resamples_are_ordered <- function(resamples, labels, models, call = rlang::caller_env()) {
    ordered <- purrr::map_lgl(resamples$splits, function(split) {
        train <- table_index(models, rsample::analysis(split))
        test  <- table_index(models, rsample::assessment(split))
        length(train) > 0 && length(test) > 0 && isTRUE(max(train) < min(test))
    })
    if (!all(ordered)) {
        cli::cli_abort(c(
            "The assessment dates of each resample must come after its analysis dates.",
            "x" = "They do not for: {.val {labels[!ordered]}}.",
            "i" = "Make the resamples with {.fn timetk::time_series_cv} or {.fn rsample::sliding_period}, without {.arg lag}."
        ), call = call)
    }
    invisible(NULL)
}

# Runs `expr` and shows a message or warning only the first time it comes. Every
# origin repeats those of the others. `messages = FALSE` lets all messages through.
signal_once <- function(expr, messages = TRUE) {
    seen   <- character()
    repeats <- function(cnd) {
        key    <- paste(class(cnd)[1], conditionMessage(cnd))
        is_old <- key %in% seen
        seen  <<- c(seen, key)
        is_old
    }
    withCallingHandlers(
        expr,
        warning = function(w) if (repeats(w)) rlang::cnd_muffle(w),
        message = function(m) if (messages && repeats(m)) rlang::cnd_muffle(m)
    )
}

calibrate_on_resamples <- function(object, resamples, id = NULL, quiet = TRUE,
                                   control = control_refit(), call = rlang::caller_env()) {

    labels <- resample_labels(resamples)
    check_resamples_are_ordered(resamples, labels, object$.model, call = call)

    if (!is.null(id) && id %in% resample_cols) {
        cli::cli_abort("{.arg id} cannot be named {.val {id}}: calibration on resamples adds a column with this name.", call = call)
    }

    refit_info <- attr(object, "fc_refit")
    data <- dplyr::ungroup(object) %>%
        dplyr::select(-dplyr::any_of(c(".type", ".calibration_data")))

    # One set of workers for all origins. The refits use the ones that are running.
    refit_control <- control
    is_parallel   <- control$cores > 1 && control$allow_par
    if (is_parallel) {
        t1      <- Sys.time()
        workers <- setup_parallel_processing(control, foreach::getDoParWorkers() > 1, t1)
        on.exit(workers$teardown(), add = TRUE)
        refit_control$shared_workers <- TRUE
    }

    guesses <- date_guess_log()
    origins <- signal_once(messages = !control$verbose, {
        warn_dropped_case_weights(data$.model, data$.model_id)
        purrr::map2(resamples$splits, labels, function(split, label) {
            if (control$verbose) cli::cli_alert_info("Resample {label}")
            calibrate_one_origin(data, split, label, id = id, quiet = quiet, control = refit_control, guesses = guesses)
        })
    })
    if (is_parallel) {
        finish_parallel_processing(
            control, workers$clusters_made, workers$cl, t1,
            teardown = workers$teardown, internal = workers$internal
        )
    }

    # Stack the origins of each model
    named <- purrr::map(data$.model, named_date)
    cals  <- purrr::map(seq_len(nrow(data)), function(i) {
        rows <- purrr::compact(purrr::map(origins, function(origin) origin$rows[[i]]))
        if (length(rows) == 0) return(NA)
        cal  <- dplyr::bind_rows(rows)
        last <- cal$.resample[which.max(as.numeric(cal[[1]]))]
        if (!is.null(named[[i]])) {
            # Dates that a recipe builds, such as the month, can be the same in several resamples
            used <- match(unique(cal$.resample), labels)
            ends <- purrr::map_dbl(resamples$splits[used], function(split) {
                max(as.numeric(table_index(data$.model[i], rsample::assessment(split))), na.rm = TRUE)
            })
            last <- labels[used[which.max(ends)]]
        }
        attr(cal, "fc_origin_dates") <- list(
            resample = last,
            dates    = origin_dates(
                resamples$splits[[match(last, labels)]],
                if (is.null(named[[i]])) data$.model[lengths(named) == 0] else data$.model[i]
            )
        )
        attr(cal, "fc_date_var") <- named[[i]]
        cal
    })
    ok <- purrr::map_lgl(cals, is.data.frame)

    # Report the models that failed for some or all origins
    errors   <- do.call(rbind, purrr::map(origins, "errors"))
    failures <- resample_failure_text(data, errors, labels)
    if (!any(ok)) rlang::abort(c("All models failed calibration.", failures), call = call)
    if (length(failures) > 0) {
        rlang::warn(c(
            "Some models failed for some resamples. Their accuracy and intervals leave these resamples out, so they are not comparable with those of the other models:",
            failures
        ), class = "fc_models_failed")
    }

    warn_date_guesses(guesses)

    ret <- dplyr::mutate(
        data,
        .type             = ifelse(.env$ok, "Test", NA_character_),
        .calibration_data = .env$cals
    )
    if (!inherits(ret, "fc_tbl")) class(ret) <- c("fc_tbl", class(ret))

    # The models in the table did not make these predictions, so a refit before
    # or after the calibration does not change what the residuals describe
    attr(ret, "fc_refit") <- NULL
    if (!is.null(refit_info)) {
        refit_info$calibration_before_refit <- FALSE
        attr(ret, "fc_refit") <- refit_info
    }

    ret
}

# Refits all models on one origin and predicts its assessment rows. Returns the
# calibration rows of each model (NULL for one that failed) and a character
# matrix of errors with the columns row, resample and text.
calibrate_one_origin <- function(data, split, label, id, quiet, control, guesses = date_guess_log()) {

    train <- dplyr::ungroup(rsample::analysis(split))
    test  <- table_index_first(data$.model, posixlt_to_posixct(dplyr::ungroup(rsample::assessment(split))))

    refit  <- if (control$cores > 1 && control$allow_par) fc_refit_parallel else fc_refit_sequential
    refits <- refit(data, data = train, control = control)
    models <- refits$.model
    one_line <- function(error) gsub("\\s*\n\\s*", " ", cli::ansi_strip(conditionMessage(error)))

    safe_residuals <- purrr::safely(calc_residuals, otherwise = NULL, quiet = quiet)
    results <- purrr::pmap(list(models, attr(refits, "refit_errors"), data$.model_id), function(model, refit_error, model_id) {
        if (is.null(model)) {
            reason <- if (is.null(refit_error)) "No model." else one_line(refit_error)
            return(list(error = paste("The refit failed.", reason)))
        }
        res <- guesses$watch(model_id, safe_residuals(model, test_data = test, id = id, refit_data = list(train)))
        cal <- res$result$.calibration_data[[1]]
        if (!is.data.frame(cal)) {
            return(list(error = if (is.null(res$error)) "No predictions." else one_line(res$error)))
        }
        list(rows = cal)
    })

    ok <- purrr::map_lgl(results, function(r) !is.null(r$rows))
    if (any(ok)) {
        warn_calibration_outcome(
            models    = models[ok],
            model_ids = data$.model_id[ok],
            types     = rep("Test", sum(ok)),
            actual    = purrr::map(results[ok], function(r) r$rows$.actual),
            new_data  = test
        )
    }

    # The horizon counts all assessment dates, also those of rows that a
    # recipe removed. When the recipe changed the dates (step_mutate(date =
    # floor_date(date, "month"))), it counts the new ones, as
    # horizon_interval_cols() does for a forecast.
    groups  <- if (is.null(id)) NULL else refit_key_string(test[[id]])
    named   <- purrr::map(data$.model, named_date)
    dates_of <- function(models) {
        idx <- table_index(models, test)
        list(rank = date_rank(idx, groups), key = paste(as.numeric(idx), groups))
    }
    shared <- if (any(lengths(named) == 0)) dates_of(data$.model[lengths(named) == 0])
    # Each key with how often it occurred so far: the calibration rows are
    # assessment rows only if they repeat no date more often than those
    numbered <- function(key) paste(key, stats::ave(seq_along(key), key, FUN = seq_along))
    rows <- purrr::map(seq_along(results), function(i) {
        cal <- results[[i]]$rows
        if (is.null(cal)) return(NULL)
        ref           <- if (is.null(named[[i]])) shared else dates_of(models[i])
        cal_groups    <- if (is.null(id)) NULL else refit_key_string(cal[[id]])
        key           <- paste(as.numeric(cal[[1]]), cal_groups)
        same_dates    <- all(numbered(key) %in% numbered(ref$key))
        cal$.resample <- rep(label, nrow(cal))
        cal$.horizon  <- if (same_dates) ref$rank[match(key, ref$key)] else date_rank(cal[[1]], cal_groups)
        cal
    })

    list(
        rows   = rows,
        errors = cbind(
            row      = which(!ok),
            resample = rep(label, sum(!ok)),
            text     = purrr::map_chr(results[!ok], "error")
        )
    )
}

# One line per model and error, naming the resamples it came from
resample_failure_text <- function(data, errors, labels) {
    if (is.null(errors) || nrow(errors) == 0) return(character())
    key   <- paste(errors[, "row"], errors[, "text"])
    lines <- purrr::map_chr(unique(key), function(k) {
        rows <- errors[key == k, , drop = FALSE]
        i    <- as.integer(rows[1, "row"])
        where <- if (nrow(rows) == length(labels)) "all resamples" else paste(rows[, "resample"], collapse = ", ")
        sprintf("Model %s (%s), %s: %s", data$.model_id[i], data$.model_desc[i], where, rows[1, "text"])
    })
    stats::setNames(lines, rep("x", length(lines)))
}


# INTERVALS BY HORIZON ----

# Standard deviation of the forecast error at horizons 1, 2, ... from the
# residuals of one calibration set: the root mean squared error of each horizon,
# averaged with its neighbours where it would otherwise fall (weighted isotonic
# regression on the squared errors). A few origins give only a few errors per
# horizon, and errors do not get smaller further ahead. NULL without residuals.
horizon_scale <- function(residuals, horizon) {

    keep <- is.finite(residuals) & !is.na(horizon)
    if (!any(keep)) return(NULL)

    sq     <- split(residuals[keep]^2, horizon[keep])
    level  <- as.integer(names(sq))
    values <- unname(purrr::map_dbl(sq, mean))
    weight <- unname(lengths(sq))

    # Pool adjacent violators
    v <- w <- size <- numeric()
    for (i in seq_along(values)) {
        v <- c(v, values[i]); w <- c(w, weight[i]); size <- c(size, 1)
        while (length(v) > 1 && v[length(v) - 1] > v[length(v)]) {
            n <- length(v)
            v[n - 1]    <- sum(v[c(n - 1, n)] * w[c(n - 1, n)]) / sum(w[c(n - 1, n)])
            w[n - 1]    <- w[n - 1] + w[n]
            size[n - 1] <- size[n - 1] + size[n]
            v <- v[-n]; w <- w[-n]; size <- size[-n]
        }
    }
    fitted <- rep(v, size)

    # A horizon without residuals takes the next one's scale
    sqrt(fitted[pmin(findInterval(seq_len(max(level)), level, left.open = TRUE) + 1, length(fitted))])
}

# The .conf_lo and .conf_hi columns with one width per step ahead. The arguments
# are those of conformal_interval_cols(), with the date of each value (`index`)
# and the horizon of each residual (`horizons`). The step of a value is the
# position of its date among those of its set. Steps beyond the last calibrated
# one take its width.
horizon_interval_cols <- function(value, index, residuals, horizons, set, conf_interval) {

    scales <- purrr::map2(residuals, horizons, function(r, h) if (is.null(r)) NULL else horizon_scale(r, h))
    rows   <- which(!is.na(set))
    rows   <- rows[lengths(scales)[set[rows]] > 0]
    step   <- date_rank(index[rows], set[rows])
    width  <- rep(NA_real_, length(value))
    width[rows] <- stats::qnorm((1 + conf_interval) / 2) * purrr::map2_dbl(
        set[rows], step,
        function(s, k) scales[[s]][min(k, length(scales[[s]]))]
    )

    list(.conf_lo = value - width, .conf_hi = value + width)
}

# Warns when few origins stand behind each horizon
warn_few_resamples <- function(horizons, labels) {
    # Models calibrated on one test set have no horizons and their own warning
    horizons <- purrr::map(horizons, function(h) h[!is.na(h)])
    n   <- purrr::map_dbl(horizons, function(h) if (length(h) == 0) NA else stats::median(tabulate(h)))
    few <- !is.na(n) & n < 3
    if (any(few)) {
        rlang::warn(c(
            paste0(
                "normal_by_horizon has fewer than 3 calibration residuals per horizon for: ",
                paste(labels[few], collapse = ", "), "."
            ),
            i = "The interval widths are unreliable. Calibrate on more resamples."
        ), class = "fc_few_resamples")
    }
    invisible(NULL)
}
