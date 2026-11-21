

make_grouped_predictions <- function(model, new_data, id_col, idx_col) {

    # print("Start")

    nested_tbl <- model %>%
        dplyr::group_by(!! rlang::sym(id_col)) %>%
        tidyr::nest(.pred_values = value) %>%
        dplyr::ungroup()

    # print("Nested")
    # print(nested_tbl)

    new_data_nested_tbl <- new_data %>%

        tibble::rowid_to_column(var = ".row_id") %>%
        dplyr::select(.row_id, !! rlang::sym(id_col), !! rlang::sym(idx_col)) %>%
        dplyr::group_by(!! rlang::sym(id_col)) %>%
        tidyr::nest(.idx_values = c(.row_id, !! rlang::sym(idx_col))) %>%
        dplyr::ungroup()

    # print("Data Nested")
    # print(new_data_nested_tbl)

    data_joined_tbl <- new_data_nested_tbl %>%
        dplyr::left_join(nested_tbl, by = id_col)

    # print("Data Joined")
    # print(data_joined_tbl)

    data_joined_tbl <- data_joined_tbl %>%
        dplyr::mutate(.final_values = purrr::map2(
            .x = .idx_values, .y = .pred_values, .f = function(x, y) {

                ret <- tryCatch({
                    tibble::tibble(value = rep_len(y$value, length.out = nrow(x)))
                }, error = function(e) {
                    tibble::tibble(value = rep_len(NA, length.out = nrow(x)))
                })

                return(ret)

            })) %>%
        dplyr::select(-.pred_values) %>%
        tidyr::unnest(cols = c(.idx_values, .final_values)) %>%

        dplyr::arrange(.row_id)

    # print(data_joined_tbl)

    preds <- data_joined_tbl$value

    return(preds)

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
# used, which is the one-step-ahead forecast.
baseline_window_fitted <- function(value, idx, id = NULL, window = Inf, fun = mean, ...) {
    s      <- baseline_sorted_values(value, idx, id)
    fitted <- rep(NA_real_, length(s$v))
    min_history <- if (is.finite(window)) window else 1

    # Fast path for mean(), with or without na.rm: sums and counts of earlier
    # values within each id. The loop below calls the function once per row,
    # which is quadratic for window_size = "all" on long series.
    dots  <- list(...)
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

    for (i in which(s$pos > min_history)) {
        first <- if (is.finite(window)) i - window else i - s$pos[i] + 1L
        res <- tryCatch(
            suppressWarnings(fun(s$v[first:(i - 1L)], ...)),
            error = function(e) NA_real_
        )
        fitted[i] <- if (length(res) >= 1) suppressWarnings(as.numeric(res[[1]])) else NA_real_
    }

    baseline_unsort(fitted, s$ord)
}
