# Edge-case matrices for snapshot.R (JOBS.md section 8), sourced after
# scenarios.R. Each matrix is one scenario. A cell is one case of the matrix
# (a column name, a calendar, an id type, a failure) and records the four
# entry points under "<cell>:<entry>":
#
#   <cell>:calibrate        calibration of the test rows (by id for panels), with
#                           quiet = FALSE so that the causes of failures are kept
#   <cell>:accuracy         accuracy (by id for panels)
#   <cell>:forecast         forecast of the test rows with actual data and keep_data
#   <cell>:forecast_plain   forecast of the test rows alone (no actual data, no
#                           keep_data), so zero-row and other new_data-only paths run
#   <cell>:refit            refit on the full data
#   <cell>:forecast_refit   forecast after the refit (future rows or h)
#
# The data are small synthetic series made here, from fixed seeds, so the
# matrices do not depend on package data sets. Models are cheap and
# deterministic: lm, naive, snaive, window and ets. A phase that adds an entry
# point or an internal column adds it here.

# ---------------------------------------------------------------------------
# Shared helpers
# ---------------------------------------------------------------------------

mx_cell <- function(cell, tbl, test, actual, refit_data = actual, forecast_data = test,
                    future = NULL, h = NULL, id = NULL) {
    by_id <- !is.null(id)
    calib <- rec(paste0(cell, ":calibrate"), modeltime_calibrate(tbl, new_data = test, id = id, quiet = FALSE))
    rec(paste0(cell, ":accuracy"), modeltime_accuracy(calib, acc_by_id = by_id))
    rec(paste0(cell, ":forecast"), modeltime_forecast(
        calib, new_data = forecast_data, actual_data = actual, keep_data = TRUE, conf_by_id = by_id
    ))
    # Without actual_data the forecast data hold only new_data rows, so a zero-row
    # new_data reaches the nrow(data) == 0 branch of the forecast code.
    rec(paste0(cell, ":forecast_plain"), modeltime_forecast(
        calib, new_data = forecast_data, conf_by_id = by_id
    ))
    set.seed(123)
    refit <- rec(paste0(cell, ":refit"), modeltime_refit(calib, data = refit_data))
    rec(paste0(cell, ":forecast_refit"), modeltime_forecast(
        refit, new_data = future, h = h, actual_data = actual, conf_by_id = by_id
    ))
    invisible(refit)
}

# Monthly series: trend, yearly season and rounded noise from a fixed seed
mx_monthly <- function(n, start = "2019-01-01", level = 100, seed = 11) {
    set.seed(seed)
    t <- seq_len(n)
    tibble::tibble(
        date  = seq(as.Date(start), by = "month", length.out = n),
        value = round(level + 2 * t + 10 * sin(2 * pi * t / 12) + stats::rnorm(n, sd = 3), 2)
    )
}

mx_panel <- function(n = 30, ids = c("a", "b", "c")) {
    dplyr::bind_rows(lapply(seq_along(ids), function(i) {
        dplyr::mutate(mx_monthly(n, level = 100 * i, seed = 10 + i), id = ids[i], .before = 1)
    }))
}

# Last k rows (of each id) as the test set
mx_split <- function(data, k, id = NULL) {
    if (is.null(id)) {
        n <- nrow(data)
        return(list(train = data[seq_len(n - k), ], test = data[(n - k + 1):n, ]))
    }
    g <- dplyr::group_by(data, .data[[id]])
    list(train = dplyr::ungroup(dplyr::slice_head(g, n = -k)),
         test  = dplyr::ungroup(dplyr::slice_tail(g, n = k)))
}

mx_future <- function(data, k, id = NULL) {
    if (is.null(id)) return(suppressMessages(timetk::future_frame(data, date, .length_out = k)))
    data %>%
        dplyr::group_by(.data[[id]]) %>%
        timetk::future_frame(date, .length_out = k) %>%
        dplyr::ungroup() %>%
        suppressMessages()
}

mx_lm <- function(train, f = value ~ as.numeric(date)) {
    set.seed(123)
    parsnip::linear_reg() %>% parsnip::set_engine("lm") %>% fit(f, data = train)
}

mx_window_grouped <- function(train, id, size = 3) {
    set.seed(123)
    window_reg(id = id, window_size = size) %>%
        parsnip::set_engine("window_function", window_function = mean, na.rm = TRUE) %>%
        fit(stats::as.formula(paste("value ~ date +", id)), data = train)
}

# ---------------------------------------------------------------------------
# M1. Column-name collisions: user data holding a column with the name of a
#     column that R/ creates internally
# ---------------------------------------------------------------------------

# From JOBS.md section 8 and a scan of R/ (column names made by dplyr verbs,
# tibble() and data.frame(), and strings used as column names), without
# date, value and id, which the data already hold
MX_COLLISION_NAMES <- c(
    # named in the plan
    "idx", ".conf_lo", ".conf_hi", ".value", "..rowid", "s", "q_val", "conf_interval", ".set", "x",
    # forecast, calibration, residual and accuracy columns
    ".model_id", ".model_desc", ".model", ".key", ".index", ".type", ".calibration_data",
    ".actual", ".prediction", ".residuals", ".pred", ".pred_res", ".fitted", ".metric",
    ".estimate", ".estimator", ".forecast", ".error_desc", ".is_null",
    # helper columns of joins, groups and row ids
    ".id", ".row_id", "..row_id", "rowid..", "rowid", ".grp", ".groups", ".series", ".slot",
    ".stored", ".stored_act", ".offset", ".ci", ".last", ".date", ".nested.col", "..indicator",
    "..y", ".model_table", ".model_desc_user", ".model_desc_old", ".model_desc_new",
    ".final_values", ".idx_values", ".pred_values", "value.x", "value.y",
    # plain names used for columns in R/
    "n", "y", "actual", "prediction", "fitted", "residuals", "data", "row", "group_id", "this_model"
)

# From I1 on, add the suffixed interval names (.conf_lo_80, .conf_hi_95).

# Names also run on a panel with id = "id" and conf_by_id = TRUE
MX_COLLISION_PANEL <- c(
    "idx", ".conf_lo", ".conf_hi", ".value", "..rowid", "s", "q_val", "conf_interval", ".set", "x",
    ".model_id", ".key", ".index", ".residuals", ".id", ".row_id", "..row_id", "rowid", ".grp",
    ".groups", "n", "data", "group_id"
)

mx_add_col <- function(d, name) {
    d[[name]] <- 1000 + seq_len(nrow(d))
    d
}

mx_columns <- function() {
    # Single series
    full <- mx_monthly(36)
    sp   <- mx_split(full, 6)
    future <- mx_future(full, 6)
    fit_lm <- rec("single:fit_lm", keep = NULL, mx_lm(sp$train))
    fit_sn <- rec("single:fit_snaive", keep = NULL, {
        set.seed(123)
        naive_reg(seasonal_period = 12) %>% parsnip::set_engine("snaive") %>% fit(value ~ date, data = sp$train)
    })
    tbl <- rec("single:table", modeltime_table(fit_lm, fit_sn))
    mx_cell("single/none", tbl, test = sp$test, actual = full, h = 6)
    for (nm in MX_COLLISION_NAMES) {
        mx_cell(paste0("single/", nm), tbl,
                test = mx_add_col(sp$test, nm), actual = mx_add_col(full, nm),
                future = mx_add_col(future, nm))
    }

    # Panel with id
    p_full <- mx_panel(30, ids = c("a", "b"))
    p_sp   <- mx_split(p_full, 6, id = "id")
    p_future <- mx_future(p_full, 6, id = "id")
    p_lm  <- rec("panel:fit_lm", keep = NULL, mx_lm(p_sp$train))
    p_win <- rec("panel:fit_window", keep = NULL, mx_window_grouped(p_sp$train, "id"))
    p_tbl <- rec("panel:table", modeltime_table(p_lm, p_win))
    mx_cell("panel/none", p_tbl, test = p_sp$test, actual = p_full, future = p_future, id = "id")
    for (nm in MX_COLLISION_PANEL) {
        mx_cell(paste0("panel/", nm), p_tbl,
                test = mx_add_col(p_sp$test, nm), actual = mx_add_col(p_full, nm),
                future = mx_add_col(p_future, nm), id = "id")
    }
}

# ---------------------------------------------------------------------------
# M2. Calendars: regular and irregular date and date-time indexes
# ---------------------------------------------------------------------------

mx_calendar_index <- function(kind) {
    days <- function(from, n) seq(as.Date(from), by = "day", length.out = n)
    wd   <- function(d) as.POSIXlt(d)$wday  # 0 = Sunday
    switch(kind,
        daily        = days("2023-01-01", 90),
        business_day = { d <- days("2023-01-02", 140); d[!wd(d) %in% c(0, 6)][1:90] },
        six_day_week = { d <- days("2023-01-02", 120); d[wd(d) != 0][1:90] },
        weekly       = seq(as.Date("2021-01-03"), by = "week", length.out = 104),
        semi_monthly = sort(c(seq(as.Date("2020-01-01"), by = "month", length.out = 24),
                              seq(as.Date("2020-01-15"), by = "month", length.out = 24))),
        dekadal      = sort(c(seq(as.Date("2019-01-01"), by = "month", length.out = 24),
                              seq(as.Date("2019-01-11"), by = "month", length.out = 24),
                              seq(as.Date("2019-01-21"), by = "month", length.out = 24))),
        monthly      = seq(as.Date("2018-01-01"), by = "month", length.out = 60),
        intraday_sessions = {
            d <- days("2023-03-06", 21); d <- d[!wd(d) %in% c(0, 6)][1:15]
            as.POSIXct(paste(rep(format(d), each = 8), sprintf("%02d:00:00", 9:16)), tz = "UTC")
        },
        stop("unknown calendar ", kind)
    )
}

mx_calendar_data <- function(kind, seed) {
    idx <- mx_calendar_index(kind)
    n   <- length(idx)
    set.seed(seed)
    t   <- seq_len(n)
    tibble::tibble(date = idx,
                   value = round(50 + 0.5 * t + 5 * sin(2 * pi * t / 7) + stats::rnorm(n, sd = 1), 2))
}

MX_CALENDARS <- c("daily", "business_day", "six_day_week", "weekly", "semi_monthly", "dekadal",
                  "monthly", "intraday_sessions")

mx_calendars <- function() {
    for (i in seq_along(MX_CALENDARS)) {
        kind <- MX_CALENDARS[i]
        full <- mx_calendar_data(kind, seed = 100 + i)
        sp   <- mx_split(full, 10)
        f_lm <- rec(paste0(kind, ":fit_lm"), keep = NULL, mx_lm(sp$train))
        f_sn <- rec(paste0(kind, ":fit_snaive_auto"), keep = NULL, {
            set.seed(123)
            naive_reg() %>% parsnip::set_engine("snaive") %>% fit(value ~ date, data = sp$train)
        })
        f_ets <- rec(paste0(kind, ":fit_ets_auto"), keep = NULL, {
            set.seed(123)
            exp_smoothing() %>% parsnip::set_engine("ets") %>% fit(value ~ date, data = sp$train)
        })
        tbl <- rec(paste0(kind, ":table"), as_model_table(list(f_lm, f_sn, f_ets)))
        mx_cell(kind, tbl, test = sp$test, actual = full, h = 10)
    }

    # Ragged panel: weekly series with different starts and ends
    spec <- list(a = c("2021-01-03", 80), b = c("2021-06-06", 60), c = c("2021-03-07", 70))
    full <- dplyr::bind_rows(lapply(seq_along(spec), function(i) {
        n <- as.integer(spec[[i]][2])
        set.seed(200 + i)
        t <- seq_len(n)
        tibble::tibble(id = names(spec)[i],
                       date = seq(as.Date(spec[[i]][1]), by = "week", length.out = n),
                       value = round(100 * i + t + 8 * sin(2 * pi * t / 13) + stats::rnorm(n, sd = 2), 2))
    }))
    sp <- mx_split(full, 8, id = "id")
    f_lm  <- rec("ragged_panel:fit_lm", keep = NULL, mx_lm(sp$train))
    f_win <- rec("ragged_panel:fit_window", keep = NULL, mx_window_grouped(sp$train, "id", size = 4))
    tbl <- rec("ragged_panel:table", modeltime_table(f_lm, f_win))
    mx_cell("ragged_panel", tbl, test = sp$test, actual = full, future = mx_future(full, 8, id = "id"), id = "id")
}

# ---------------------------------------------------------------------------
# M3. Id types
# ---------------------------------------------------------------------------

mx_id_variant <- function(kind) {
    full <- mx_panel(30)
    test_extra <- NULL
    future_extra <- NULL
    idcol <- "id"
    switch(kind,
        character = NULL,
        factor    = { full$id <- factor(full$id, levels = c("c", "a", "b", "z")) },
        integer   = { full$id <- match(full$id, c("a", "b", "c")) },
        double    = { full$id <- unname(c(a = 10, b = 2, c = 3.5)[full$id]) },
        renamed   = { full <- dplyr::rename(full, store = id); idcol <- "store" },
        one_row   = NULL,
        all_na    = {
            e <- dplyr::mutate(mx_monthly(30, seed = 19), id = "e", value = NA_real_, .before = 1)
            full <- dplyr::bind_rows(full, e)
        },
        unknown_id = NULL,
        stop("unknown id kind ", kind)
    )
    sp <- mx_split(full, 6, id = idcol)
    future <- mx_future(full, 6, id = idcol)
    if (kind == "one_row") {
        # A series with one row, in the test rows only
        d <- tibble::tibble(id = "d", date = max(full$date), value = 250)
        sp$test <- dplyr::bind_rows(sp$test, d)
        full <- dplyr::bind_rows(full, d)
    }
    forecast_data <- sp$test
    if (kind == "unknown_id") {
        # Rows for an id that is neither in the training nor in the calibration data
        u <- tibble::tibble(id = "u", date = utils::tail(sort(unique(sp$test$date)), 2), value = c(400, 410))
        forecast_data <- dplyr::bind_rows(sp$test, u)
        future <- dplyr::bind_rows(future, tibble::tibble(id = "u", date = utils::head(sort(unique(future$date)), 2)))
    }
    list(full = full, train = sp$train, test = sp$test, forecast_data = forecast_data, future = future, id = idcol)
}

MX_ID_KINDS <- c("character", "factor", "integer", "double", "renamed", "one_row", "all_na", "unknown_id")

mx_id_types <- function() {
    for (kind in MX_ID_KINDS) {
        v <- mx_id_variant(kind)
        f_lm  <- rec(paste0(kind, ":fit_lm"), keep = NULL, mx_lm(v$train))
        f_win <- rec(paste0(kind, ":fit_window"), keep = NULL, mx_window_grouped(v$train, v$id))
        tbl <- rec(paste0(kind, ":table"), as_model_table(list(f_lm, f_win)))
        mx_cell(kind, tbl, test = v$test, actual = v$full, forecast_data = v$forecast_data,
                future = v$future, id = v$id)
        rec(paste0(kind, ":accuracy_global"), modeltime_accuracy(
            modeltime_calibrate(tbl, new_data = v$test, id = v$id), acc_by_id = FALSE
        ))
    }
}

# ---------------------------------------------------------------------------
# M4. Failures: some models fail, every model fails, zero rows, NA actuals,
#     the refit fails
# ---------------------------------------------------------------------------

mx_add_x <- function(d) dplyr::mutate(d, x1 = round((as.numeric(date) %% 7) + 1, 1))

mx_failure_models <- function(prefix, train_x, id = NULL) {
    f_lm_x <- rec(paste0(prefix, ":fit_lm_x"), keep = NULL, mx_lm(train_x, value ~ as.numeric(date) + x1))
    f_wf_x <- rec(paste0(prefix, ":fit_workflow_x"), keep = NULL, {
        set.seed(123)
        workflows::workflow() %>%
            workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
            workflows::add_recipe(recipes::recipe(value ~ date + x1, data = train_x) %>%
                                      recipes::step_mutate(trend = as.numeric(date)) %>%
                                      recipes::step_rm(date)) %>%
            fit(train_x)
    })
    f_base <- if (is.null(id)) {
        rec(paste0(prefix, ":fit_snaive"), keep = NULL, {
            set.seed(123)
            naive_reg(seasonal_period = 12) %>% parsnip::set_engine("snaive") %>% fit(value ~ date, data = train_x)
        })
    } else {
        rec(paste0(prefix, ":fit_window"), keep = NULL, mx_window_grouped(train_x, id))
    }
    list(lm_x = f_lm_x, wf_x = f_wf_x, base = f_base)
}

mx_failure_cells <- function(prefix, full_x, k, id = NULL) {
    sp     <- mx_split(full_x, k, id = id)
    future <- mx_add_x(mx_future(full_x, k, id = id))
    drop_x <- function(d) dplyr::select(d, -x1)
    m <- mx_failure_models(prefix, sp$train, id = id)
    tbl_all <- rec(paste0(prefix, ":table"), as_model_table(list(m$lm_x, m$wf_x, m$base)))
    tbl_x   <- rec(paste0(prefix, ":table_x_only"), as_model_table(list(m$lm_x, m$wf_x)))

    # The models that need x1 fail at every entry point
    mx_cell(paste0(prefix, "/partial"), tbl_all, test = drop_x(sp$test), actual = drop_x(full_x),
            future = drop_x(future), id = id)
    mx_cell(paste0(prefix, "/all_failed"), tbl_x, test = drop_x(sp$test), actual = drop_x(full_x),
            future = drop_x(future), id = id)
    # Zero rows at every entry point
    mx_cell(paste0(prefix, "/zero_rows"), tbl_all, test = sp$test[0, ], actual = full_x,
            refit_data = full_x[0, ], future = future[0, ], id = id)
    # NA actual values in the calibration and refit data
    na_rows <- function(d, rows) { d$value[rows[rows <= nrow(d)]] <- NA; d }
    full_na <- na_rows(full_x, c(3, 10, 11, nrow(full_x) - 1))
    mx_cell(paste0(prefix, "/na_actuals"), tbl_all, test = na_rows(sp$test, c(2, 5)), actual = full_na,
            future = future, id = id)
    # Calibration works, the refit data lack x1
    mx_cell(paste0(prefix, "/refit_fails"), tbl_all, test = sp$test, actual = full_x,
            refit_data = drop_x(full_x), future = future, id = id)
}

mx_failures <- function() {
    mx_failure_cells("single", mx_add_x(mx_monthly(48)), k = 8)
    mx_failure_cells("panel", mx_add_x(mx_panel(30, ids = c("a", "b"))), k = 6, id = "id")
}

# ---------------------------------------------------------------------------
# Registry
# ---------------------------------------------------------------------------

SCENARIOS$m1_columns   <- list(fun = mx_columns)
SCENARIOS$m2_calendars <- list(fun = mx_calendars)
SCENARIOS$m3_id_types  <- list(fun = mx_id_types)
SCENARIOS$m4_failures  <- list(fun = mx_failures)
