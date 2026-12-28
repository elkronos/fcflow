# A recipe that sorts by the outcome can move rows with equal predictors. The
# actual values, dates and ids stay on their rows.

oo_tbl <- withr::with_seed(3, dplyr::bind_rows(
    tibble::tibble(id = "a", date = as.Date("2022-01-01") + 0:49, value = 100 + round(stats::rnorm(50, 0, 5), 3)),
    tibble::tibble(id = "b", date = as.Date("2022-01-01") + 0:49, value = 104 + round(stats::rnorm(50, 0, 20), 3))
)) %>%
    dplyr::mutate(id = factor(id), promo = rep(c(0, 1), 50))
oo_train <- dplyr::filter(oo_tbl, date < as.Date("2022-02-10"))
oo_test  <- dplyr::filter(oo_tbl, date >= as.Date("2022-02-10"))

oo_fit <- function(rec) {
    workflows::workflow() %>%
        workflows::add_recipe(rec) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        parsnip::fit(oo_train)
}
oo_calibrate <- function(wflw, new_data = oo_test) {
    suppressWarnings(suppressMessages(fc_calibrate(fc_table(wflw), new_data, id = "id")))
}
oo_value <- function(id, date) oo_tbl$value[match(paste(id, date), paste(oo_tbl$id, oo_tbl$date))]

test_that("rows that a recipe sorts by the outcome keep their actual values, dates and ids", {

    rec  <- recipes::recipe(value ~ promo, oo_train)
    mae  <- fc_accuracy(oo_calibrate(oo_fit(rec)), acc_by_id = TRUE)$mae
    recs <- list(
        rising     = rec %>% recipes::step_arrange(promo, value, skip = FALSE),
        falling    = rec %>% recipes::step_arrange(promo, dplyr::desc(value), skip = FALSE),
        slice      = rec %>% recipes::step_slice(order(promo, value), skip = FALSE),
        # The row numbers are all on one side of the limit
        limit      = rec %>% recipes::step_arrange(promo, value > 100, skip = FALSE),
        # As far from the mean from below as from above
        distance   = rec %>% recipes::step_arrange(promo, abs(value - mean(value)), skip = FALSE),
        logarithm  = rec %>% recipes::step_mutate(value = log(value)) %>%
            recipes::step_arrange(promo, value, skip = FALSE)
    )
    for (nm in names(recs)) {
        wflw <- oo_fit(recs[[nm]])
        back <- if (nm == "logarithm") exp else identity
        cal  <- oo_calibrate(wflw)
        rows <- cal$.calibration_data[[1]]
        expect_equal(nrow(rows), 20, info = nm)
        expect_equal(back(rows$.actual), oo_value(rows$id, rows$date), info = nm)
        if (nm != "logarithm") expect_equal(fc_accuracy(cal, acc_by_id = TRUE)$mae, mae, info = nm)

        fcast <- suppressWarnings(fc_forecast(
            fc_table(wflw), new_data = oo_test, actual_data = oo_tbl, keep_data = TRUE
        ))
        expect_equal(fcast$.index, fcast$date, info = nm)
        actual <- fcast[fcast$.key == "actual", ]
        expect_equal(nrow(actual), 100, info = nm)
        expect_equal(back(actual$.value), actual$value, info = nm)
        expect_equal(actual$value, oo_value(actual$id, actual$date), info = nm)
        pred   <- fcast[fcast$.key == "prediction", ]
        expect_equal(lengths(lapply(split(pred$.value, pred$promo), function(x) unique(round(x, 8)))), c(`0` = 1, `1` = 1))
    }
})

test_that("rows that a recipe drops and sorts by the outcome keep theirs", {

    wflw <- oo_fit(
        recipes::recipe(value ~ promo, oo_train) %>%
            recipes::step_filter(value > -1000, dplyr::row_number() > 3, skip = FALSE) %>%
            recipes::step_arrange(promo, value, skip = FALSE)
    )
    fcast  <- suppressWarnings(fc_forecast(fc_table(wflw), new_data = oo_test, keep_data = TRUE))
    sorted <- dplyr::arrange(oo_test[-(1:3), ], promo, value)
    expect_equal(fcast$date, sorted$date)
    expect_equal(fcast$id, sorted$id)
    expect_equal(fcast$.index, sorted$date)
})

test_that("rows with equal predictors that a recipe shuffles are not matched", {

    train <- dplyr::mutate(oo_train, promo = 1)
    wflw  <- workflows::workflow() %>%
        workflows::add_recipe(
            recipes::recipe(value ~ promo, train) %>% recipes::step_slice(sample(dplyr::n()), skip = FALSE)
        ) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        parsnip::fit(train)
    # sample() can give the same order after one more random number
    new_data <- dplyr::mutate(oo_test, promo = 1)
    for (seed in 1:15) {
        withr::with_seed(seed, expect_error(
            fc_forecast(fc_table(wflw), new_data = new_data),
            "combining processed data with timestamps",
            info = seed
        ))
    }
    withr::with_seed(5, utils::capture.output(expect_error(
        oo_calibrate(wflw, new_data), "All models failed calibration"
    )))
})

test_that("rows that a recipe sorts by other columns are matched as before", {

    rec  <- recipes::recipe(value ~ promo + id, oo_train)
    recs <- list(
        other   = rec %>% recipes::step_arrange(promo, id, skip = FALSE),
        falling = rec %>% recipes::step_arrange(dplyr::desc(id), skip = FALSE),
        # Column by column, which a column of row numbers does not show
        columns = rec %>% recipes::step_mutate(value = rev(value), promo = rev(promo)) %>%
            recipes::step_arrange(dplyr::desc(id), skip = FALSE)
    )
    for (nm in names(recs)) {
        rows <- oo_calibrate(oo_fit(recs[[nm]]))$.calibration_data[[1]]
        expect_equal(rows$.actual, oo_value(rows$id, rows$date), info = nm)
    }
})
