# Ids without training rows, with one row or with only missing values
#
# A grouped model (naive, seasonal naive or window with an `id`) has no
# history for an id that was not in its training data, or whose training rows
# were all missing. Its predictions for that id are NA, and the other ids keep
# theirs. Accuracy by id gives every id its own row, and a metric that cannot be
# computed for one id is NA for that id only.

iss_series <- function(id, level, n = 30, seed = 1) {
    set.seed(seed)
    tibble::tibble(
        id    = id,
        date  = seq(as.Date("2019-01-01"), by = "month", length.out = n),
        value = round(level + 2 * seq_len(n) + stats::rnorm(n, sd = 3), 2)
    )
}

iss_panel <- dplyr::bind_rows(
    iss_series("a", 100, seed = 11),
    iss_series("b", 200, seed = 12),
    iss_series("c", 300, seed = 13)
)
iss_split <- function(data, k = 6) {
    g <- dplyr::group_by(data, id)
    list(
        train = dplyr::ungroup(dplyr::slice_head(g, n = -k)),
        test  = dplyr::ungroup(dplyr::slice_tail(g, n = k))
    )
}

iss_table <- function(train) {
    fc_table(
        parsnip::linear_reg() %>%
            parsnip::set_engine("lm") %>%
            parsnip::fit(value ~ as.numeric(date), data = train),
        window_reg(id = "id", window_size = 3) %>%
            parsnip::set_engine("window_function", window_function = mean, na.rm = TRUE) %>%
            parsnip::fit(value ~ date + id, data = train)
    )
}

test_that("a grouped model predicts NA for an id it was not trained on", {

    sp  <- iss_split(iss_panel)
    tbl <- iss_table(sp$train)

    # Calibration rows for an id with one row and no training rows
    one_row <- tibble::tibble(id = "d", date = max(sp$test$date), value = 250)
    test    <- dplyr::bind_rows(sp$test, one_row)

    expect_warning(
        cal <- fc_calibrate(tbl, new_data = test, id = "id"),
        "no training data for id: d"
    )
    expect_false(any(is.na(cal$.type)))

    cal_ref <- fc_calibrate(tbl, new_data = sp$test, id = "id")
    window_cal <- cal$.calibration_data[[2]]
    expect_true(is.na(window_cal$.prediction[window_cal$id == "d"]))
    expect_equal(window_cal[window_cal$id != "d", ], cal_ref$.calibration_data[[2]])

    # Forecast: the other ids keep their predictions and intervals
    fcast     <- suppressWarnings(fc_forecast(cal, new_data = test, conf_by_id = TRUE))
    fcast_ref <- fc_forecast(cal_ref, new_data = sp$test, conf_by_id = TRUE)
    window_rows <- fcast$.model_id == 2
    expect_true(is.na(fcast$.value[window_rows & fcast$id == "d"]))
    expect_equal(
        fcast[window_rows & fcast$id != "d", ],
        fcast_ref[fcast_ref$.model_id == 2, ],
        ignore_attr = TRUE
    )
})

test_that("a grouped model predicts NA for an id whose training values are all missing", {

    all_na <- dplyr::mutate(iss_series("e", 400, seed = 19), value = NA_real_)
    data   <- dplyr::bind_rows(iss_panel, all_na)
    sp     <- iss_split(data)
    tbl    <- iss_table(sp$train)

    expect_warning(
        cal <- fc_calibrate(tbl, new_data = sp$test, id = "id"),
        "no training data for id: e"
    )
    expect_false(any(is.na(cal$.type)))

    window_cal <- cal$.calibration_data[[2]]
    expect_true(all(is.na(window_cal$.prediction[window_cal$id == "e"])))
    expect_false(anyNA(window_cal$.prediction[window_cal$id != "e"]))
})

test_that("unknown ids in the forecast data give NA rows instead of a failed model", {

    sp  <- iss_split(iss_panel)
    tbl <- iss_table(sp$train)
    cal <- fc_calibrate(tbl, new_data = sp$test, id = "id")

    unknown  <- tibble::tibble(id = "u", date = utils::tail(sort(unique(sp$test$date)), 2), value = c(400, 410))
    new_data <- dplyr::bind_rows(sp$test, unknown)

    expect_warning(
        fcast <- fc_forecast(cal, new_data = new_data, keep_data = TRUE),
        "no training data for id: u"
    )
    expect_equal(nrow(attr(fcast, "error_tbl")), 0)
    expect_equal(sum(fcast$.model_id == 2), nrow(new_data))
    expect_true(all(is.na(fcast$.value[fcast$.model_id == 2 & fcast$id == "u"])))
    expect_false(anyNA(fcast$.value[fcast$.model_id == 1]))

    fcast_ref <- fc_forecast(cal, new_data = sp$test, keep_data = TRUE)
    expect_equal(
        fcast[fcast$id != "u", ],
        fcast_ref,
        ignore_attr = TRUE
    )
})

iss_workflow <- function(train) {
    workflows::workflow() %>%
        workflows::add_model(naive_reg(id = "id") %>% parsnip::set_engine("naive")) %>%
        workflows::add_recipe(recipes::recipe(value ~ date + id, data = train)) %>%
        parsnip::fit(train)
}

# The value of `expr` and the number of fc_unknown_id warnings it gave
iss_count_unknown <- function(expr) {
    n <- 0L
    value <- withCallingHandlers(expr, fc_unknown_id = function(w) {
        n <<- n + 1L
        invokeRestart("muffleWarning")
    })
    list(value = value, n = n)
}

test_that("a workflow warns about an id it was not trained on", {

    sp      <- iss_split(iss_panel)
    tbl     <- fc_table(iss_workflow(sp$train))
    one_row <- tibble::tibble(id = "d", date = max(sp$test$date), value = 250)
    test    <- dplyr::bind_rows(sp$test, one_row)

    cal_ref <- fc_calibrate(tbl, new_data = sp$test, id = "id")
    expect_warning(
        cal <- fc_calibrate(tbl, new_data = test, id = "id"),
        "no training data for id: d", class = "fc_unknown_id"
    )
    cal_data <- cal$.calibration_data[[1]]
    expect_true(is.na(cal_data$.prediction[cal_data$id == "d"]))
    expect_equal(cal_data[cal_data$id != "d", ], cal_ref$.calibration_data[[1]])

    fcast_ref <- fc_forecast(cal_ref, new_data = sp$test, keep_data = TRUE)
    expect_warning(
        fcast <- fc_forecast(cal_ref, new_data = test, keep_data = TRUE),
        "no training data for id: d", class = "fc_unknown_id"
    )
    expect_true(is.na(fcast$.value[fcast$id == "d"]))
    expect_equal(fcast[fcast$id != "d", ], fcast_ref, ignore_attr = TRUE)
})

test_that("a workflow warns about an id whose training values are all missing", {

    # A recipe keeps the training rows with a missing outcome, which a
    # formula drops. The id still has no training value.
    all_na <- dplyr::mutate(iss_series("e", 400, seed = 19), value = NA_real_)
    sp     <- iss_split(dplyr::bind_rows(iss_panel, all_na))
    rec    <- recipes::recipe(value ~ date + id, data = sp$train)
    fit_wflw <- function(spec) {
        workflows::workflow() %>%
            workflows::add_model(spec) %>%
            workflows::add_recipe(rec) %>%
            parsnip::fit(sp$train) %>%
            suppressWarnings(classes = "fc_window_na")
    }
    tbl <- fc_table(
        fit_wflw(naive_reg(id = "id") %>% parsnip::set_engine("naive")),
        fit_wflw(
            window_reg(id = "id", window_size = 3) %>%
                parsnip::set_engine("window_function", window_function = mean, na.rm = TRUE)
        )
    )
    test_known <- sp$test[sp$test$id != "e", ]

    cal_ref <- fc_calibrate(tbl, new_data = test_known, id = "id")
    expect_warning(
        res <- iss_count_unknown(fc_calibrate(tbl, new_data = sp$test, id = "id")),
        NA
    )
    expect_equal(res$n, 2L)
    cal <- res$value
    expect_false(any(is.na(cal$.type)))
    for (k in seq_len(nrow(tbl))) {
        cal_data <- cal$.calibration_data[[k]]
        expect_true(all(is.na(cal_data$.prediction[cal_data$id == "e"])), info = k)
        expect_equal(cal_data[cal_data$id != "e", ], cal_ref$.calibration_data[[k]], info = k)
    }

    expect_warning(
        fc_forecast(cal_ref, new_data = sp$test),
        "no training data for id: e", class = "fc_unknown_id"
    )
    fcast_ref <- fc_forecast(cal_ref, new_data = test_known, keep_data = TRUE)
    res       <- iss_count_unknown(fc_forecast(cal_ref, new_data = sp$test, keep_data = TRUE))
    expect_equal(res$n, 2L)
    fcast <- res$value
    expect_true(all(is.na(fcast$.value[fcast$id == "e"])))
    expect_equal(fcast[fcast$id != "e", ], fcast_ref, ignore_attr = TRUE)
})

test_that("a factor id level without training rows gets NA predictions with a warning", {

    # The factor levels include an id that has rows only in the test period
    sp      <- iss_split(iss_panel)
    one_row <- tibble::tibble(id = "d", date = max(sp$test$date), value = 250)
    data    <- dplyr::mutate(dplyr::bind_rows(iss_panel, one_row), id = factor(id))
    train   <- data[data$date <  min(sp$test$date), ]
    test    <- data[data$date >= min(sp$test$date), ]
    expect_identical(levels(train$id), c("a", "b", "c", "d"))

    tbl <- fc_table(
        naive_reg(id = "id") %>%
            parsnip::set_engine("naive") %>%
            parsnip::fit(value ~ date + id, data = train),
        window_reg(id = "id", window_size = 3) %>%
            parsnip::set_engine("window_function") %>%
            parsnip::fit(value ~ date + id, data = train),
        iss_workflow(train)
    )

    cal_ref <- fc_calibrate(tbl, new_data = test[test$id != "d", ], id = "id")
    res     <- iss_count_unknown(fc_calibrate(tbl, new_data = test, id = "id"))
    expect_equal(res$n, 3L)
    cal <- res$value
    expect_false(any(is.na(cal$.type)))
    for (k in seq_len(nrow(tbl))) {
        cal_data <- cal$.calibration_data[[k]]
        expect_true(is.na(cal_data$.prediction[cal_data$id == "d"]), info = k)
        expect_equal(cal_data[cal_data$id != "d", ], cal_ref$.calibration_data[[k]], info = k)
    }

    fcast_ref <- fc_forecast(cal_ref, new_data = test[test$id != "d", ], keep_data = TRUE)
    res       <- iss_count_unknown(fc_forecast(cal_ref, new_data = test, keep_data = TRUE))
    expect_equal(res$n, 3L)
    fcast <- res$value
    expect_true(all(is.na(fcast$.value[fcast$id == "d"])))
    expect_equal(fcast[fcast$id != "d", ], fcast_ref, ignore_attr = TRUE)
})

test_that("accuracy by id keeps every id when a metric fails for one of them", {

    sp  <- iss_split(iss_panel)
    tbl <- iss_table(sp$train)

    one_row <- tibble::tibble(id = "d", date = max(sp$test$date), value = 250)
    test    <- dplyr::bind_rows(sp$test, one_row)
    cal     <- suppressWarnings(fc_calibrate(tbl, new_data = test, id = "id"))
    cal_ref <- fc_calibrate(tbl, new_data = sp$test, id = "id")

    warnings <- character()
    acc <- withCallingHandlers(
        fc_accuracy(cal, acc_by_id = TRUE),
        warning = function(w) {
            warnings <<- c(warnings, conditionMessage(w))
            invokeRestart("muffleWarning")
        }
    )
    acc_ref <- suppressWarnings(fc_accuracy(cal_ref, acc_by_id = TRUE))

    # No fallback to global accuracy, and one warning names the failed metric
    expect_false(any(grepl("was not detected", warnings)))
    expect_equal(sum(grepl("Some metrics could not be calculated", warnings, fixed = TRUE)), 1)
    expect_true(any(grepl("Model 1, id d: `mase()`", warnings, fixed = TRUE)))

    expect_equal(nrow(acc), 8)
    expect_equal(sort(unique(acc$id)), c("a", "b", "c", "d"))
    expect_equal(acc[acc$id != "d", ], acc_ref, ignore_attr = TRUE)

    # The one-row id: mase cannot be computed, the errors can
    lm_d <- acc[acc$.model_id == 1 & acc$id == "d", ]
    expect_true(is.na(lm_d$mase))
    expect_false(is.na(lm_d$mae))
    expect_equal(lm_d$mae, abs(250 - cal$.calibration_data[[1]]$.prediction[cal$.calibration_data[[1]]$id == "d"]))

    # The window model has no prediction for it
    window_d <- acc[acc$.model_id == 2 & acc$id == "d", ]
    expect_true(is.na(window_d$mae))
})

test_that("accuracy by id names a metric that fails for one id by the name it reports", {

    sp  <- iss_split(iss_panel)
    tbl <- iss_table(sp$train)

    one_row <- tibble::tibble(id = "d", date = max(sp$test$date), value = 250)
    test    <- dplyr::bind_rows(sp$test, one_row)
    cal     <- suppressWarnings(fc_calibrate(tbl, new_data = test, id = "id"))
    cal_ref <- fc_calibrate(tbl, new_data = sp$test, id = "id")

    # The metric set calls the metric `my_mase`; its results say `mase2`
    my_mase <- yardstick::metric_tweak("mase2", yardstick::mase, m = 2)
    metrics <- yardstick::metric_set(yardstick::mae, my_mase)

    acc     <- suppressWarnings(fc_accuracy(cal, metric_set = metrics, acc_by_id = TRUE))
    acc_ref <- fc_accuracy(cal_ref, metric_set = metrics, acc_by_id = TRUE)

    expect_identical(names(acc), names(acc_ref))
    expect_true("mase2" %in% names(acc))
    expect_false("my_mase" %in% names(acc))
    expect_equal(acc[acc$id != "d", ], acc_ref, ignore_attr = TRUE)

    lm_d <- acc[acc$.model_id == 1 & acc$id == "d", ]
    expect_true(is.na(lm_d$mase2))
    expect_false(is.na(lm_d$mae))
})

test_that("accuracy by id does not report a missing id column for a failed model", {

    sp  <- iss_split(iss_panel)
    tbl <- iss_table(sp$train)
    cal <- fc_calibrate(tbl, new_data = sp$test, id = "id")
    cal$.calibration_data[[2]] <- NA
    cal$.type[2] <- NA

    warnings <- character()
    acc <- withCallingHandlers(
        fc_accuracy(cal, acc_by_id = TRUE),
        warning = function(w) {
            warnings <<- c(warnings, conditionMessage(w))
            invokeRestart("muffleWarning")
        }
    )
    expect_false(any(grepl("was not detected", warnings)))
    expect_true(any(grepl("Model 2: it has no calibration data", warnings, fixed = TRUE)))
    expect_equal(unique(acc$id[acc$.model_id == 1]), c("a", "b", "c"))
})
