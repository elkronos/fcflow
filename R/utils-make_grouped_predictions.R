# FORECASTS FROM STORED VALUES (SNAIVE AND WINDOW) ----
# The stored values of a series are repeated over its new_data rows in date
# order: the earliest date gets the first stored value, whatever the row order
# of new_data. Predictions come back in the row order of new_data.

# Position (1, 2, ...) of each row within its id when rows are counted in date
# order. Rows with the same date keep their row order. Without the index
# column, rows are counted in row order.
date_order_position <- function(new_data, idx_col, id = NULL) {
    n   <- nrow(new_data)
    idx <- if (!is.null(idx_col) && idx_col %in% names(new_data)) new_data[[idx_col]] else seq_len(n)
    s   <- baseline_sorted_values(seq_len(n), idx, id)
    pos <- integer(n)
    pos[s$ord] <- s$pos
    pos
}

# Ungrouped models: one set of stored values
recycle_in_date_order <- function(values, new_data, idx_col) {
    if (length(values) == 0) {
        return(rep(NA_real_, nrow(new_data)))
    }
    pos <- date_order_position(new_data, idx_col)
    values[(pos - 1L) %% length(values) + 1L]
}

# Grouped models: `model` has one or more rows per id with the stored values in
# column `value`. Ids that are not in the model get NA.
make_grouped_predictions <- function(model, new_data, id_col, idx_col) {

    new_id <- new_data[[id_col]]
    pos    <- date_order_position(new_data, idx_col, new_id)

    # Stored values grouped by id, keeping their stored order within each id
    model_id <- model[[id_col]]
    ids      <- unique(model_id)
    grp      <- match(model_id, ids)
    values   <- model$value[order(grp, method = "radix")]
    n_values <- tabulate(grp, nbins = length(ids))
    offset   <- c(0L, cumsum(n_values))[seq_along(ids)]

    k <- match(new_id, ids)
    values[offset[k] + (pos - 1L) %% n_values[k] + 1L]
}


# IN-SAMPLE FITTED VALUES FOR BASELINE MODELS ----
# One-step-ahead fitted values, computed on rows in date order within each id
# and returned in the input row order. calc_residuals() reuses these when a
# calibration window falls inside the training data.

baseline_sorted_values <- function(value, idx, id = NULL) {
    n   <- length(value)
    grp <- if (is.null(id)) rep(1L, n) else id
    ord <- order(grp, idx, method = "radix")
    g   <- grp[ord]
    start <- cummax(ifelse(!duplicated(g), seq_len(n), 0L))
    list(
        ord = ord,
        g   = g,
        v   = as.numeric(value)[ord],
        pos = seq_len(n) - start + 1L
    )
}

baseline_unsort <- function(fitted_sorted, ord) {
    out <- rep(NA_real_, length(ord))
    out[ord] <- fitted_sorted
    out
}

# NAIVE (lag = 1) and SNAIVE (lag = seasonal period)
baseline_lag_fitted <- function(value, idx, id = NULL, lag = 1) {
    lag    <- as.integer(lag)
    s      <- baseline_sorted_values(value, idx, id)
    fitted <- rep(NA_real_, length(s$v))
    ok     <- s$pos > lag
    fitted[ok] <- s$v[which(ok) - lag]
    baseline_unsort(fitted, s$ord)
}

# WINDOW: the window function applied to the `window` values before each row
# (all earlier values when window is Inf). Only the first returned value is
# used, which is the one-step-ahead forecast. The user's arguments for `fun` come
# in the list `fun_args`: in `...`, one named `v` or `window` would match an
# argument of this function.
baseline_window_fitted <- function(value, idx, id = NULL, window = Inf, fun = mean, ..., fun_args = list(...)) {
    s      <- baseline_sorted_values(value, idx, id)
    fitted <- rep(NA_real_, length(s$v))
    min_history <- if (is.finite(window)) window else 1

    # Fast path for mean(), with or without na.rm: sums and counts of earlier
    # values within each id. The loop below calls the function once per row,
    # which is quadratic for window_size = "all" on long series.
    dots  <- fun_args
    na_rm <- NULL
    if (identical(fun, base::mean)) {
        if (length(dots) == 0) {
            na_rm <- FALSE
        } else if (length(dots) == 1 && identical(names(dots), "na.rm") &&
                   is.logical(dots$na.rm) && length(dots$na.rm) == 1 && !is.na(dots$na.rm)) {
            na_rm <- dots$na.rm
        }
    }

    if (!is.null(na_rm) && length(s$v) > 0) {
        # Integer codes keep an NA id as its own series (split() would drop it)
        code <- cumsum(!duplicated(s$g))
        prev_cumsum <- function(x) {
            stats::ave(x, code, FUN = function(z) c(0, cumsum(z)[-length(z)]))
        }

        vals     <- if (na_rm) ifelse(is.na(s$v), 0, s$v) else s$v
        prev_sum <- prev_cumsum(vals)
        prev_n   <- if (na_rm) prev_cumsum(as.numeric(!is.na(s$v))) else s$pos - 1

        if (!is.finite(window)) {
            ok <- s$pos > 1
            fitted[ok] <- prev_sum[ok] / prev_n[ok]
            return(baseline_unsort(fitted, s$ord))
        }

        # A moving window subtracts running sums, which needs finite values
        if (all(is.finite(vals))) {
            w  <- as.integer(window)
            ok <- which(s$pos > w)
            fitted[ok] <- (prev_sum[ok] - prev_sum[ok - w]) / (prev_n[ok] - prev_n[ok - w])
            return(baseline_unsort(fitted, s$ord))
        }
    }

    apply_fun <- do.call(function(...) function(.x) fun(.x, ...), fun_args, quote = TRUE)
    for (i in which(s$pos > min_history)) {
        first <- if (is.finite(window)) i - window else i - s$pos[i] + 1L
        res <- tryCatch(
            suppressWarnings(apply_fun(s$v[first:(i - 1L)])),
            error = function(e) NA_real_
        )
        fitted[i] <- if (length(res) >= 1) suppressWarnings(as.numeric(res[[1]])) else NA_real_
    }

    baseline_unsort(fitted, s$ord)
}
