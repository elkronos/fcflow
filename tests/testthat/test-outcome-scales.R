# A table with models that transform the outcome in different ways: their
# metrics and forecasts are on different scales, which gives one warning

os_m750  <- timetk::m4_monthly %>% dplyr::filter(id == "M750") %>% dplyr::select(date, value)
os_train <- utils::head(os_m750, -24)
os_test  <- utils::tail(os_m750, 24)
os_mae   <- yardstick::metric_set(yardstick::mae)
os_spec  <- naive_reg() %>% set_engine("naive")

os_wf <- function(rec, spec = os_spec, data = rec$template) {
    suppressWarnings(
        workflows::workflow() %>% workflows::add_recipe(rec) %>% workflows::add_model(spec) %>% fit(data)
    )
}
os_rec     <- recipes::recipe(value ~ date, os_train)
os_raw     <- fit(os_spec, value ~ date, data = os_train)
os_wf_raw  <- os_wf(os_rec)
os_log     <- fit(os_spec, log(value) ~ date, data = os_train)
os_wf_log  <- os_wf(recipes::step_log(os_rec, value))
os_wf_form <- workflows::workflow() %>%
    workflows::add_formula(log(value) ~ date) %>% workflows::add_model(linear_reg() %>% set_engine("lm")) %>% fit(os_train)

# The messages of the scale warnings of `expr`
scale_warnings <- function(expr) {
    out <- character()
    withCallingHandlers(suppressMessages(expr), warning = function(w) {
        if (inherits(w, "fc_outcome_scales")) out <<- c(out, conditionMessage(w))
        rlang::cnd_muffle(w)
    })
    out
}
calibrated <- function(..., data = os_test, id = NULL) {
    suppressWarnings(suppressMessages(fc_calibrate(fc_table(...), data, id = id)))
}
both_ways <- function(cal, new_data = os_test) {
    list(
        scale_warnings(fc_accuracy(cal, metric_set = os_mae)),
        scale_warnings(fc_forecast(cal, new_data = new_data, actual_data = new_data))
    )
}

test_that("fc_accuracy() and fc_forecast() warn once about models on different scales", {
    for (other in list(
        os_log, os_wf_log, os_wf_form,
        os_wf(recipes::step_mutate(os_rec, value = value / 1000)),
        os_wf(recipes::step_normalize(os_rec, value)),
        os_wf(recipes::step_log(os_rec, value) %>% timetk::step_ts_clean(value))
    )) {
        for (raw in list(os_raw, os_wf_raw)) {
            for (cal in list(calibrated(raw, other), calibrated(other, raw))) {
                found <- both_ways(cal)
                expect_length(found[[1]], 1)
                expect_length(found[[2]], 1)
                expect_match(found[[2]], "actual rows are on the scale of model 1")
            }
        }
    }
    found <- scale_warnings(fc_accuracy(calibrated(os_raw, os_log, os_wf_log, os_wf_raw), metric_set = os_mae))
    expect_length(found, 1)
    expect_match(found, "Models 1, 4: the outcome as in the data", fixed = TRUE)
    expect_match(found, "Model 2: `log(value)`", fixed = TRUE)
    expect_match(found, "Model 3: step_log()", fixed = TRUE)

    # fc_accuracy(new_data =) calibrates first
    expect_length(scale_warnings(fc_accuracy(fc_table(os_raw, os_log), new_data = os_test, metric_set = os_mae)), 1)
})

test_that("a transformation is found however the recipe is written", {
    k      <- 1000
    by_k   <- function(k) recipes::step_mutate(os_rec, value = value / k)
    square <- function(x) x^2
    for (rec in list(
        recipes::step_mutate(os_rec, dplyr::across(value, log)),
        recipes::step_mutate(os_rec, dplyr::across(value, ~ log(.x))),
        recipes::step_mutate(os_rec, dplyr::across(where(is.numeric), square)),
        recipes::step_mutate(os_rec, scaled = log(value)) %>% recipes::step_mutate(value = scaled),
        by_k(1000)
    )) {
        found <- both_ways(calibrated(os_wf_raw, os_wf(rec)))
        expect_length(found[[1]], 1)
        expect_length(found[[2]], 1)
    }
    # The same step with other settings
    counts <- tibble::tibble(date = os_m750$date[1:84], value = withr::with_seed(3, rpois(84, 3)))
    rec    <- recipes::recipe(value ~ date, counts[1:60, ])
    offset <- function(x) os_wf(recipes::step_log(rec, value, offset = x))
    found  <- scale_warnings(fc_accuracy(calibrated(offset(1), offset(.01), data = counts[61:84, ]), metric_set = os_mae))
    expect_length(found, 1)
    expect_match(found, "Models 1, 2: step_log() with different settings", fixed = TRUE)
    expect_length(both_ways(calibrated(os_wf(by_k(10)), os_wf(by_k(1000))))[[1]], 1)
    expect_length(both_ways(calibrated(os_wf(by_k(10)), os_wf(by_k(10))))[[1]], 0)
})

test_that("rows are compared when a recipe changes the dates", {
    for (expr in list(
        quote(date - 1), quote(lubridate::floor_date(date, "quarter")), quote(as.POSIXct(date))
    )) {
        moved  <- recipes::step_mutate(os_rec, date = !!expr)
        logged <- os_wf(recipes::step_log(moved, value))
        expect_equal(lengths(both_ways(calibrated(os_raw, logged))), c(1, 1))
        expect_equal(lengths(both_ways(calibrated(os_wf(moved), logged))), c(1, 1))
        expect_equal(lengths(both_ways(calibrated(os_raw, os_wf(moved)))), c(0, 0))
        expect_equal(lengths(both_ways(calibrated(os_wf_log, logged))), c(0, 0))
    }
})

test_that("models with the same scale give no warning", {
    expect_equal(both_ways(calibrated(os_raw, os_wf_raw)), list(character(), character()))
    expect_equal(both_ways(calibrated(os_log, os_wf_log, os_wf_form)), list(character(), character()))
    # floating point noise
    noise <- os_wf(recipes::step_mutate(os_rec, value = exp(log(value))))
    expect_equal(both_ways(calibrated(os_raw, noise)), list(character(), character()))
})

test_that("missing actuals, dropped rows and cleaned values give no warning", {
    gaps <- dplyr::mutate(os_test, value = replace(value, 3:5, NA))
    none <- dplyr::mutate(os_test, value = NA_real_)
    drop <- os_wf(recipes::step_naomit(os_rec, value, skip = FALSE))
    lags <- os_wf(recipes::step_lag(os_rec, value, lag = 1))
    clean  <- os_wf(timetk::step_ts_clean(os_rec, value))
    smooth <- os_wf(timetk::step_smooth(os_rec, value, period = 7))
    spike  <- dplyr::mutate(os_test, value = replace(value, 9, 90000))
    quiet  <- list(character(), character())
    expect_equal(both_ways(calibrated(os_raw, drop, lags, data = gaps), gaps), quiet)
    expect_equal(both_ways(calibrated(os_raw, os_wf_log, data = none), none), quiet)
    expect_equal(both_ways(calibrated(os_raw, clean, smooth, data = spike), spike), quiet)
    # Rows are matched by date when one model drops some
    with_x <- function(d) dplyr::mutate(d, x = as.numeric(date) %% 7)
    rec_x  <- recipes::recipe(value ~ date + x, with_x(os_train))
    lm     <- linear_reg() %>% set_engine("lm")
    drop_x <- function(rec) os_wf(recipes::step_naomit(rec, x, skip = FALSE), lm)
    test_x <- dplyr::mutate(with_x(os_test), x = replace(x, 3:5, NA))
    dropped <- calibrated(os_raw, drop_x(rec_x), data = test_x)
    expect_equal(nrow(dropped$.calibration_data[[2]]), 21)
    expect_length(both_ways(dropped, test_x)[[1]], 0)
    expect_length(both_ways(calibrated(os_raw, drop_x(recipes::step_log(rec_x, value)), data = test_x), test_x)[[1]], 1)
})

test_that("models calibrated on other data give no warning", {
    other  <- timetk::m4_monthly %>% dplyr::filter(id == "M2", date %in% os_test$date) %>% dplyr::select(date, value)
    cal    <- function(...) {
        tbl <- dplyr::bind_rows(...)
        tbl$.model_id <- seq_len(nrow(tbl))
        scale_warnings(fc_accuracy(tbl, metric_set = os_mae))
    }
    later  <- dplyr::mutate(os_test, date = date + 3650)
    # across() on a predictor
    with_x <- function(d) dplyr::mutate(d, x = as.numeric(date))
    rec_x  <- recipes::step_mutate(recipes::recipe(value ~ date + x, with_x(os_train)), dplyr::across(x, log))
    expect_length(cal(calibrated(os_raw), calibrated(os_wf(rec_x), data = with_x(other))), 0)
    expect_length(cal(calibrated(os_raw), calibrated(os_wf_raw, data = other)), 0)
    expect_length(cal(calibrated(os_log), calibrated(os_log, data = other)), 0)
    expect_length(cal(calibrated(os_raw), calibrated(os_log, data = later)), 0)
})

test_that("panels and resamples are compared by series and origin", {
    panel <- timetk::m4_monthly %>%
        dplyr::filter(id %in% c("M1", "M2")) %>% dplyr::mutate(id = as.character(id)) %>%
        dplyr::group_by(id) %>% dplyr::slice_tail(n = 60) %>% dplyr::ungroup()
    spec <- naive_reg(id = "id") %>% set_engine("naive")
    rec  <- recipes::recipe(value ~ date + id, panel)
    raw    <- os_wf(rec, spec)
    sorted <- os_wf(recipes::step_arrange(rec, date, dplyr::desc(id)), spec)
    logs   <- os_wf(recipes::step_log(rec, value) %>% recipes::step_arrange(date), spec)
    for (id in list(NULL, "id")) {
        expect_length(both_ways(calibrated(raw, sorted, data = panel, id = id), panel)[[1]], 0)
        expect_length(both_ways(calibrated(raw, logs, data = panel, id = id), panel)[[1]], 1)
    }

    cv <- suppressMessages(timetk::time_series_cv(
        os_m750, date_var = date, assess = 12, skip = 6, cumulative = TRUE, slice_limit = 3
    ))
    expect_length(scale_warnings(fc_accuracy(calibrated(os_raw, os_wf_raw, data = cv), metric_set = os_mae)), 0)
    expect_length(scale_warnings(fc_accuracy(calibrated(os_raw, os_wf_log, data = cv), metric_set = os_mae)), 1)
})

test_that("a nested fit and the selection of the best model warn", {
    nested <- timetk::m4_monthly %>%
        dplyr::filter(id %in% c("M1", "M750")) %>% dplyr::mutate(id = as.character(id)) %>%
        extend_timeseries(.id_var = id, .date_var = date, .length_future = 12) %>%
        nest_timeseries(.id_var = id, .length_future = 12) %>%
        split_nested_timeseries(.length_test = 24)
    unfit <- function(rec) {
        workflows::workflow() %>% workflows::add_recipe(rec) %>% workflows::add_model(os_spec)
    }
    raw <- unfit(os_rec)
    log <- unfit(recipes::step_log(os_rec, value))
    ctl <- control_nested_fit(verbose = FALSE)

    expect_warning(
        mixed <- suppressMessages(fc_nested_fit(nested, raw, log, control = ctl)),
        "different scales", class = "fc_nested_unreliable"
    )
    found <- scale_warnings(best <- fc_nested_select_best(mixed, metric = "mae"))
    expect_length(found, 1)
    expect_match(found, "2 of 2 time series")
    # One model per series is left
    expect_length(scale_warnings(fc_nested_select_best(best, metric = "mae")), 0)

    same <- suppressMessages(fc_nested_fit(nested, raw, raw, control = ctl))
    expect_length(scale_warnings(fc_nested_select_best(same, metric = "mae")), 0)
})

test_that("a workflow without its mold gives no warning and no error", {
    cal      <- calibrated(os_wf_raw, os_wf_log)
    expected <- suppressWarnings(fc_accuracy(cal, metric_set = os_mae))
    for (stripped in list(1, 2, 1:2)) {
        small <- cal
        for (i in stripped) small$.model[[i]]$pre$mold <- NULL
        expect_length(scale_warnings(accuracy <- fc_accuracy(small, metric_set = os_mae)), 0)
        expect_equal(accuracy, expected)
    }
    expect_length(scale_warnings(fc_accuracy(cal, metric_set = os_mae)), 1)
})
