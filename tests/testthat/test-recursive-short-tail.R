# Models that accept missing predictors predict without a message when
# train_tail lacks the rows that the lags need. predict() warns about it.

short_tail_data <- function() {
    tidyr::crossing(id = c("A", "B", "C"), date = as.Date("2020-01-01") + 0:59) %>%
        dplyr::mutate(
            value = unname(c(A = 100, B = 500, C = 900)[id]) + 50 * sin(2 * pi * as.numeric(date) / 8),
            x     = as.numeric(date) %% 3
        )
}

short_tail_lags <- function(data) {
    data %>%
        dplyr::group_by(id) %>%
        dplyr::mutate(l1 = dplyr::lag(value, 1), l2 = dplyr::lag(value, 2), l4 = dplyr::lag(value, 4)) %>%
        dplyr::ungroup()
}

short_tail_last  <- as.Date("2020-02-22")
short_tail_train <- function() {
    short_tail_lags(short_tail_data()) %>%
        dplyr::filter(date <= short_tail_last) %>%
        tidyr::drop_na()
}
# As future_frame() and the lags give it: the outcome is NA, and so are the lags of future rows
short_tail_future <- function() {
    short_tail_data() %>%
        dplyr::mutate(value = ifelse(date > short_tail_last, NA, value)) %>%
        short_tail_lags() %>%
        dplyr::filter(date > short_tail_last)
}
# As test data for calibration: all values are known
short_tail_test <- function() {
    short_tail_lags(short_tail_data()) %>% dplyr::filter(date > short_tail_last)
}

short_tail_fits <- function(formula, train) {
    spec <- parsnip::boost_tree("regression", trees = 30) %>% parsnip::set_engine("xgboost")
    list(
        fit  = parsnip::fit(spec, formula, data = train),
        wflw = workflows::workflow() %>%
            workflows::add_recipe(recipes::recipe(formula, train)) %>%
            workflows::add_model(spec) %>%
            parsnip::fit(train)
    )
}

test_that("a panel model that accepts NA warns about ids whose tail is missing or too short", {

    skip_if_not_installed("xgboost")

    train <- short_tail_train()
    full  <- panel_tail(train, id, 8)
    no_c  <- dplyr::filter(full, id != "C")
    one_b <- dplyr::bind_rows(dplyr::filter(full, id != "B"), panel_tail(dplyr::filter(train, id == "B"), id, 1))

    for (fit in short_tail_fits(value ~ l1 + l4, train)) {
        rec <- function(tail) recursive(fit, short_tail_lags, tail, id = "id")

        for (new in list(short_tail_future(), short_tail_test())) {
            expect_no_warning(ref <- predict(rec(full), new)$.pred)

            expect_warning(got <- predict(rec(no_c), new)$.pred, "for id C used missing lags.*no rows for id C\\.")
            expect_false(anyNA(got))
            expect_equal(got[new$id != "C"], ref[new$id != "C"])

            expect_warning(predict(rec(one_b), new), "for id B used missing lags", class = "fc_recursive_short_tail")
        }

        # The order of the rows does not matter
        shuffled <- dplyr::arrange(short_tail_future(), date, dplyr::desc(id))
        expect_warning(predict(rec(no_c), shuffled), "for id C used missing lags")
    }
})

test_that("a single series model that accepts NA warns when the tail is too short", {

    skip_if_not_installed("xgboost")

    train  <- dplyr::filter(short_tail_train(), id == "C")
    future <- dplyr::filter(short_tail_future(), id == "C")

    for (fit in short_tail_fits(value ~ l1 + l4, train)) {
        expect_no_warning(predict(recursive(fit, short_tail_lags, utils::tail(train, 4)), future))
        expect_warning(
            predict(recursive(fit, short_tail_lags, utils::tail(train, 1)), future),
            "used missing lags", class = "fc_recursive_short_tail"
        )
    }
})

test_that("fc_forecast() shows the warning", {

    skip_if_not_installed("xgboost")

    train <- short_tail_train()
    no_c  <- dplyr::filter(panel_tail(train, id, 8), id != "C")
    fit   <- short_tail_fits(value ~ l1 + l4, train)$wflw
    expect_warning(
        fc_table(recursive(fit, short_tail_lags, no_c, id = "id")) %>%
            fc_forecast(new_data = short_tail_future(), actual_data = train),
        "for id C used missing lags"
    )
})

test_that("missing values that the tail does not explain give no warning", {

    skip_if_not_installed("xgboost")

    train <- short_tail_train()
    full  <- panel_tail(train, id, 8)
    no_c  <- dplyr::filter(full, id != "C")

    for (new in list(short_tail_future(), short_tail_test())) {

        # The lags of id C need only its own predictions
        for (fit in short_tail_fits(value ~ l1, train)) {
            expect_no_warning(predict(recursive(fit, short_tail_lags, no_c, id = "id"), new))
        }

        # chunk_size larger than the smallest lag
        for (fit in short_tail_fits(value ~ l1 + l4, train)) {
            expect_no_warning(predict(recursive(fit, short_tail_lags, full, id = "id", chunk_size = 3), new))
            expect_no_warning(predict(
                recursive(fit, short_tail_lags, dplyr::filter(full, id == "C"), chunk_size = 3),
                dplyr::filter(new, id == "C")
            ))
        }

        # A predictor that is missing in new_data
        new_x <- dplyr::mutate(new, x = ifelse(dplyr::row_number() %% 2 == 0, NA, x))
        for (fit in short_tail_fits(value ~ l1 + x, train)) {
            expect_no_warning(predict(recursive(fit, short_tail_lags, no_c, id = "id"), new_x))
        }

        # Everything fits in the first chunk
        for (fit in short_tail_fits(value ~ l1 + l4, train)) {
            first <- new %>% dplyr::group_by(id) %>% dplyr::slice_head(n = 1) %>% dplyr::ungroup()
            expect_no_warning(predict(recursive(fit, short_tail_lags, no_c, id = "id"), first))
        }
    }

    # The recipe removes the lag, so the model does not use it
    wflw <- workflows::workflow() %>%
        workflows::add_recipe(recipes::recipe(value ~ l1 + l4, train) %>% recipes::step_rm(l4)) %>%
        workflows::add_model(parsnip::boost_tree("regression", trees = 30) %>% parsnip::set_engine("xgboost")) %>%
        parsnip::fit(train)
    expect_no_warning(predict(recursive(wflw, short_tail_lags, no_c, id = "id"), short_tail_future()))
})

test_that("models that return NA for missing lags keep only their own warning", {

    train <- short_tail_train()
    no_c  <- dplyr::filter(panel_tail(train, id, 8), id != "C")
    fit   <- parsnip::linear_reg() %>% parsnip::set_engine("lm") %>% parsnip::fit(value ~ l1 + l4, data = train)

    warnings <- testthat::capture_warnings(
        preds <- predict(recursive(fit, short_tail_lags, no_c, id = "id"), short_tail_future())$.pred
    )
    expect_length(warnings, 1)
    expect_match(warnings, "recursive predictions are NA.*no rows for id C\\.")
    expect_true(anyNA(preds))
})

# Features that combine lag 1 with older lags are known for the first future row only

short_tail_features <- list(
    difference = function(data) {
        data %>%
            dplyr::group_by(id) %>%
            dplyr::mutate(l1 = dplyr::lag(value, 1), r = dplyr::lag(value, 1) - dplyr::lag(value, 4)) %>%
            dplyr::ungroup()
    },
    rolling_mean = function(data) {
        data %>%
            dplyr::group_by(id) %>%
            dplyr::mutate(
                l1 = dplyr::lag(value, 1),
                r  = Reduce(`+`, lapply(1:7, function(k) dplyr::lag(value, k))) / 7
            ) %>%
            dplyr::ungroup()
    }
)

test_that("features that combine lag 1 with older lags give the warning in a forecast", {

    skip_if_not_installed("xgboost")

    for (feature in short_tail_features) {
        data   <- short_tail_data() %>% dplyr::mutate(value = ifelse(date > short_tail_last, NA, value)) %>% feature()
        train  <- data %>% dplyr::filter(date <= short_tail_last) %>% tidyr::drop_na()
        future <- data %>% dplyr::filter(date > short_tail_last)
        test   <- feature(short_tail_data()) %>% dplyr::filter(date > short_tail_last)
        full   <- panel_tail(train, id, 8)
        no_c   <- dplyr::filter(full, id != "C")

        for (fit in short_tail_fits(value ~ l1 + r, train)) {
            for (new in list(future, test)) {
                expect_no_warning(predict(recursive(fit, feature, full, id = "id"), new))
                expect_no_warning(predict(recursive(fit, feature, full, id = "id", chunk_size = 3), new))
                for (chunk_size in c(1, 2)) {
                    expect_warning(
                        predict(recursive(fit, feature, no_c, id = "id", chunk_size = chunk_size), new),
                        "for id C used missing lags.*no rows for id C\\."
                    )
                }
                expect_warning(
                    predict(recursive(fit, feature, panel_tail(train, id, 2), id = "id"), new),
                    "for id A, B, C used missing lags"
                )

                one <- dplyr::filter(new, id == "C")
                expect_no_warning(predict(recursive(fit, feature, dplyr::filter(full, id == "C")), one))
                expect_warning(
                    predict(recursive(fit, feature, utils::tail(train, 1)), one),
                    "used missing lags", class = "fc_recursive_short_tail"
                )
            }
        }
    }
})

test_that("a series with a short history gives no warning", {

    skip_if_not_installed("xgboost")

    for (feature in short_tail_features) {
        train <- feature(short_tail_data()) %>% dplyr::filter(date <= short_tail_last) %>% tidyr::drop_na()
        fits  <- short_tail_fits(value ~ l1 + r, train)
        for (n_history in c(0, 2, 5)) {
            young <- dplyr::filter(short_tail_data(), id != "C" | date > short_tail_last - n_history)
            for (known in c(TRUE, FALSE)) {
                data <- young
                if (!known) data$value[data$date > short_tail_last] <- NA
                data <- feature(data)
                tail <- panel_tail(dplyr::filter(data, date <= short_tail_last), id, 8)
                for (fit in fits) {
                    expect_no_warning(predict(
                        recursive(fit, feature, tail, id = "id"), dplyr::filter(data, date > short_tail_last)
                    ))
                }
            }
        }
    }
})

test_that("gaps in new_data, removed rows and look-ahead are not blamed on train_tail", {

    skip_if_not_installed("xgboost")

    train <- short_tail_train()
    full  <- panel_tail(train, id, 8)

    # The lag of a predictor that is missing in new_data
    lag_x <- function(data) {
        data %>%
            dplyr::group_by(id) %>%
            dplyr::mutate(l1 = dplyr::lag(value, 1), x1 = dplyr::lag(x, 1)) %>%
            dplyr::ungroup()
    }
    gaps  <- short_tail_data() %>% dplyr::mutate(x = ifelse(date > short_tail_last, NA, x)) %>% lag_x()
    known <- gaps %>% dplyr::filter(date <= short_tail_last) %>% tidyr::drop_na()
    for (fit in short_tail_fits(value ~ l1 + x1, known)) {
        expect_no_warning(predict(
            recursive(fit, lag_x, dplyr::filter(panel_tail(known, id, 8), id != "C"), id = "id"),
            dplyr::filter(gaps, date > short_tail_last)
        ))
    }

    # `transform` removes a row to predict, so the next lag is missing
    drops <- function(data) short_tail_lags(data) %>% dplyr::filter(!(id == "C" & date == short_tail_last + 3))
    for (fit in short_tail_fits(value ~ l1 + l4, train)) {
        warnings <- testthat::capture_warnings(predict(recursive(fit, drops, full, id = "id"), short_tail_test()))
        expect_length(warnings, 1)
        expect_match(warnings, "`transform` removed 1 of the rows")
    }

    # lead() is missing in the last row
    ahead <- function(data) {
        short_tail_lags(data) %>%
            dplyr::group_by(id) %>%
            dplyr::mutate(x1 = dplyr::lead(x, 1)) %>%
            dplyr::ungroup()
    }
    data  <- ahead(short_tail_data())
    known <- data %>% dplyr::filter(date <= short_tail_last) %>% tidyr::drop_na()
    test  <- data %>% dplyr::filter(date > short_tail_last, date <= short_tail_last + 5)
    for (fit in short_tail_fits(value ~ l1 + l4 + x1, known)) {
        expect_no_warning(predict(recursive(fit, ahead, panel_tail(known, id, 8), id = "id"), test))
        expect_warning(
            predict(recursive(fit, ahead, dplyr::filter(panel_tail(known, id, 8), id != "C"), id = "id"), test),
            "for id C used missing lags"
        )
    }
})

# A longer train_tail does not change these missing values

test_that("a feature that is 0 / 0 for the predictions gives no warning", {

    skip_if_not_installed("xgboost")

    # Closed at weekends, so the lags and the predictions repeat
    data <- tidyr::crossing(id = c("A", "B"), date = as.Date("2021-01-01") + 0:179) %>%
        dplyr::mutate(value = ifelse(as.numeric(format(date, "%u")) >= 6, 0, 20 + as.numeric(date) %% 7))
    ratios <- function(data) {
        data %>%
            dplyr::group_by(id) %>%
            dplyr::mutate(
                l1 = dplyr::lag(value, 1),
                lo = pmin(l1, dplyr::lag(value, 2), dplyr::lag(value, 3)),
                hi = pmax(l1, dplyr::lag(value, 2), dplyr::lag(value, 3)),
                r  = (l1 - lo) / (hi - lo)
            ) %>%
            dplyr::ungroup()
    }
    last  <- as.Date("2021-05-31")
    all   <- ratios(data)
    train <- dplyr::filter(all, date <= last)
    test  <- dplyr::filter(all, date > last)

    fit <- parsnip::boost_tree("regression", trees = 5) %>%
        parsnip::set_engine("xgboost") %>%
        parsnip::fit(value ~ l1 + r, data = train)

    preds <- list()
    for (n_tail in c(3, 60, 1000)) {
        rec <- recursive(fit, ratios, panel_tail(train, id, n_tail), id = "id")
        expect_no_warning(preds[[as.character(n_tail)]] <- predict(rec, test)$.pred)
    }
    expect_equal(preds[["3"]], preds[["1000"]])

    # The feature is really NaN for some predictions, but not in the test data of that row
    after <- ratios(dplyr::bind_rows(train, dplyr::mutate(test, value = preds[["1000"]]))) %>%
        dplyr::filter(date > last) %>%
        dplyr::arrange(id, date)
    expect_true(any(is.nan(after$r) & !is.na(test$r)))

    one <- recursive(fit, ratios, dplyr::filter(train, id == "A"))
    expect_no_warning(fc_calibrate(fc_table(one), dplyr::filter(test, id == "A")))
    expect_warning(
        predict(recursive(fit, ratios, panel_tail(train, id, 1), id = "id"), test),
        "for id A, B used missing lags"
    )
})

test_that("a lead beyond a short horizon, a gap in the history and an absent id give no warning", {

    skip_if_not_installed("xgboost")

    # The horizon is not longer than the lead
    ahead <- function(data) {
        data %>%
            dplyr::group_by(id) %>%
            dplyr::mutate(l1 = dplyr::lag(value, 1), x2 = dplyr::lead(x, 2)) %>%
            dplyr::ungroup()
    }
    data  <- ahead(short_tail_data())
    known <- data %>% dplyr::filter(date <= short_tail_last)
    test  <- data %>% dplyr::filter(date > short_tail_last, date <= short_tail_last + 2)
    for (fit in short_tail_fits(value ~ l1 + x2, known)) {
        expect_no_warning(predict(recursive(fit, ahead, panel_tail(known, id, 8), id = "id"), test))
    }

    # The lags of a missing outcome are filled in the data, but not in `transform`
    gap    <- short_tail_data() %>% dplyr::mutate(value = ifelse(date == short_tail_last - 1, NA, value))
    filled <- short_tail_lags(gap) %>% dplyr::group_by(id) %>% tidyr::fill(l1, l2, l4) %>% dplyr::ungroup()
    known  <- filled %>% dplyr::filter(date <= short_tail_last)
    for (fit in short_tail_fits(value ~ l1 + l4, tidyr::drop_na(known))) {
        expect_no_warning(predict(
            recursive(fit, short_tail_lags, panel_tail(known, id, 8), id = "id"),
            dplyr::filter(filled, date > short_tail_last)
        ))
    }

    # The lag of series A for all ids
    lag_a <- function(data) {
        data <- dplyr::ungroup(data)
        data$a1 <- NULL
        a <- data %>% dplyr::filter(id == "A") %>% dplyr::transmute(date = date + 1, a1 = value)
        data %>%
            dplyr::left_join(a, by = "date") %>%
            dplyr::group_by(id) %>%
            dplyr::mutate(l1 = dplyr::lag(value, 1)) %>%
            dplyr::ungroup()
    }
    data  <- lag_a(short_tail_data())
    known <- data %>% dplyr::filter(date <= short_tail_last) %>% tidyr::drop_na()
    test  <- data %>% dplyr::filter(date > short_tail_last, id != "A")
    for (fit in short_tail_fits(value ~ l1 + a1, known)) {
        expect_no_warning(predict(recursive(fit, lag_a, panel_tail(known, id, 8), id = "id"), test))
    }
})

test_that("the warning covers long lags and lags that join on calendar months", {

    skip_if_not_installed("xgboost")

    spec <- parsnip::boost_tree("regression", trees = 5) %>% parsnip::set_engine("xgboost")

    long <- function(data) dplyr::mutate(data, l1 = dplyr::lag(value, 1), l900 = dplyr::lag(value, 900))
    data <- long(tibble::tibble(
        date  = as.POSIXct("2021-01-01", tz = "UTC") + 3600 * 0:1199,
        value = 100 + 10 * sin(1:1200)
    ))
    fit  <- parsnip::fit(spec, value ~ l1 + l900, data = tidyr::drop_na(data[1:1190, ]))
    expect_no_warning(predict(recursive(fit, long, data[291:1190, ]), data[1191:1200, ]))
    expect_warning(predict(recursive(fit, long, data[1091:1190, ]), data[1191:1200, ]), "used missing lags")

    year_ago <- function(data) {
        old <- dplyr::transmute(data, date = lubridate::add_with_rollback(date, lubridate::period(month = 12)), l12 = value)
        data %>%
            dplyr::select(-dplyr::any_of("l12")) %>%
            dplyr::left_join(old, by = "date") %>%
            dplyr::mutate(l1 = dplyr::lag(value, 1))
    }
    data <- year_ago(tibble::tibble(
        date  = seq(as.Date("2010-01-01"), by = "month", length.out = 96),
        value = 100 + 10 * sin(1:96)
    ))
    fit  <- parsnip::fit(spec, value ~ l1 + l12, data = tidyr::drop_na(data[1:84, ]))
    expect_no_warning(predict(recursive(fit, year_ago, data[73:84, ]), data[85:96, ]))
    expect_warning(predict(recursive(fit, year_ago, data[80:84, ]), data[85:96, ]), "used missing lags")
})

test_that("a feature that is NA for repeated predictions gives no warning with a full tail", {

    skip_if_not_installed("xgboost")

    # NA and not NaN, as cor() gives for constant values. The model has one leaf,
    # so all its predictions are equal.
    change <- function(data) {
        short_tail_lags(data) %>% dplyr::mutate(r = ifelse(l1 == l2, NA, l1 / l2))
    }
    data  <- change(short_tail_data())
    train <- data %>% dplyr::filter(date <= short_tail_last) %>% tidyr::drop_na()
    test  <- data %>% dplyr::filter(date > short_tail_last)
    fit   <- parsnip::boost_tree("regression", trees = 2, loss_reduction = 1e12) %>%
        parsnip::set_engine("xgboost") %>%
        parsnip::fit(value ~ l1 + r, data = train)

    expect_no_warning(preds <- predict(recursive(fit, change, panel_tail(train, id, 8), id = "id"), test)$.pred)
    expect_length(unique(preds), 1)
    expect_false(anyNA(test$r))
    expect_no_warning(
        predict(recursive(fit, change, dplyr::filter(train, id == "A")), dplyr::filter(test, id == "A"))
    )
})

test_that("the warning covers recipes that replace the lags by other columns", {

    skip_if_not_installed("xgboost")

    train <- short_tail_train()
    full  <- panel_tail(train, id, 8)
    no_c  <- dplyr::filter(full, id != "C")
    base  <- recipes::recipe(value ~ l1 + l4 + x, train)
    recs  <- list(
        pca      = base %>% recipes::step_normalize(l1, l4) %>% recipes::step_pca(l1, l4, num_comp = 2),
        interact = base %>% recipes::step_interact(~ l1:l4) %>% recipes::step_rm(l4),
        mutate   = base %>% recipes::step_mutate(d = l1 - l4) %>% recipes::step_rm(l4),
        spline   = base %>% recipes::step_ns(l4, deg_free = 3),
        impute   = base %>% recipes::step_impute_mean(l4)
    )

    for (rec in recs) {
        wflw <- workflows::workflow() %>%
            workflows::add_recipe(rec) %>%
            workflows::add_model(parsnip::boost_tree("regression", trees = 30) %>% parsnip::set_engine("xgboost")) %>%
            parsnip::fit(train)
        for (new in list(short_tail_future(), short_tail_test())) {
            expect_no_warning(predict(recursive(wflw, short_tail_lags, full, id = "id"), new))
            expect_warning(
                predict(recursive(wflw, short_tail_lags, no_c, id = "id"), new),
                "for id C used missing lags, because `train_tail` has too few rows for l4\\."
            )
        }
    }

    # Also for a single series
    one <- dplyr::filter(short_tail_future(), id == "C")
    for (rec in recs[c("pca", "interact", "mutate", "impute")]) {
        wflw <- workflows::workflow() %>%
            workflows::add_recipe(rec) %>%
            workflows::add_model(parsnip::boost_tree("regression", trees = 30) %>% parsnip::set_engine("xgboost")) %>%
            parsnip::fit(train)
        expect_warning(predict(recursive(wflw, short_tail_lags, utils::tail(train, 1)), one), "used missing lags")
        expect_no_warning(predict(recursive(wflw, short_tail_lags, utils::tail(train, 4)), one))
    }
})

test_that("the warning covers NaN lags and a transform that removes old rows", {

    skip_if_not_installed("xgboost")

    # The mean of the known values is NaN when there are none
    means <- function(data) {
        short_tail_lags(data) %>%
            dplyr::group_by(id) %>%
            dplyr::mutate(r = rowMeans(cbind(dplyr::lag(value, 3), dplyr::lag(value, 4)), na.rm = TRUE)) %>%
            dplyr::ungroup()
    }
    data  <- means(short_tail_data())
    train <- dplyr::filter(data, date <= short_tail_last)
    test  <- dplyr::filter(data, date > short_tail_last)
    full  <- panel_tail(train, id, 4)
    for (fit in short_tail_fits(value ~ l1 + r, tidyr::drop_na(train))) {
        expect_no_warning(predict(recursive(fit, means, full, id = "id"), test))
        expect_warning(
            predict(recursive(fit, means, dplyr::filter(full, id != "C"), id = "id"), test),
            "for id C used missing lags"
        )
    }

    old   <- function(data) dplyr::filter(short_tail_lags(data), !is.na(l1))
    train <- dplyr::filter(short_tail_train(), id == "C")
    one   <- dplyr::filter(short_tail_test(), id == "C")
    for (fit in short_tail_fits(value ~ l1 + l4, train)) {
        expect_warning(predict(recursive(fit, old, utils::tail(train, 1)), one), "used missing lags")
        expect_no_warning(predict(recursive(fit, old, utils::tail(train, 5)), one))
    }
})

test_that("a sparse predictor and a lead of an id without a tail give no warning", {

    skip_if_not_installed("xgboost")

    # A lead as long as the horizon
    ahead <- function(data) {
        data %>%
            dplyr::group_by(id) %>%
            dplyr::mutate(l1 = dplyr::lag(value, 1), x2 = dplyr::lead(x, 2)) %>%
            dplyr::ungroup()
    }
    data  <- ahead(short_tail_data())
    train <- dplyr::filter(data, date <= short_tail_last)
    no_c  <- dplyr::filter(panel_tail(train, id, 8), id != "C")
    test  <- dplyr::filter(data, date > short_tail_last, date <= short_tail_last + 2)
    for (fit in short_tail_fits(value ~ l1 + x2, train)) {
        expect_no_warning(predict(recursive(fit, ahead, no_c, id = "id"), test))
    }

    # Lags of a predictor that is known on some days only
    sparse <- function(data) {
        data %>%
            dplyr::group_by(id) %>%
            dplyr::mutate(l1 = dplyr::lag(value, 1), x3 = dplyr::lag(x, 3)) %>%
            dplyr::ungroup()
    }
    data  <- short_tail_data() %>% dplyr::mutate(x = ifelse(as.numeric(date) %% 5 == 0, x, NA)) %>% sparse()
    train <- dplyr::filter(data, date <= short_tail_last)
    test  <- dplyr::filter(data, date > short_tail_last)
    for (fit in short_tail_fits(value ~ l1 + x3, train)) {
        expect_no_warning(predict(recursive(fit, sparse, panel_tail(train, id, 3), id = "id"), test))
    }
})

test_that("the made-up older rows keep the step of the dates", {

    days <- as.Date("2021-03-10") + 7 * 0:4
    expect_equal(earlier_dates(days, 3), as.Date("2021-03-10") - 7 * 3:1)
    expect_equal(
        earlier_dates(as.Date(c("2021-03-31", "2021-04-30", "2021-05-31")), 3),
        as.Date(c("2020-12-31", "2021-01-31", "2021-02-28"))
    )
    expect_equal(earlier_dates(as.Date(c("2021-01-01", "2021-04-01")), 2), as.Date(c("2020-07-01", "2020-10-01")))
    hours <- as.POSIXct("2021-01-01", tz = "UTC") + 3600 * 0:4
    expect_equal(earlier_dates(hours, 2), hours[1] - 3600 * 2:1)
})
