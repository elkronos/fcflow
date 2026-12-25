# Forecasts of workflows stay on the rows of new_data they belong to.
#
# The outcome is an exact line per series, so each prediction tells its row.

rm_dates <- as.Date("2020-01-01") + 0:59
rm_tbl   <- tibble::tibble(date = rm_dates, x = as.numeric(1:60), z = rep(1:3, 20), value = 10 * (1:60))
rm_train <- rm_tbl[1:40, ]
rm_test  <- rm_tbl[41:60, ]

rm_panel <- dplyr::bind_rows(
    tibble::tibble(id = "a", date = rm_dates, value = 10 * (1:60)),
    tibble::tibble(id = "b", date = rm_dates, value = 1000 + 10 * (1:60))
) %>%
    dplyr::mutate(flag = 0, x = 1) %>%
    dplyr::arrange(date, id)
rm_panel_train <- dplyr::filter(rm_panel, date <  rm_dates[41])
rm_panel_test  <- dplyr::filter(rm_panel, date >= rm_dates[41])

rm_fit <- function(rec, data) {
    suppressWarnings(
        workflows::workflow() %>%
            workflows::add_recipe(rec) %>%
            workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
            parsnip::fit(data)
    )
}
rm_value_at <- function(dates) 10 * (as.numeric(dates - rm_dates[1]) + 1)
rm_forecast <- function(wflw, new_data, ...) suppressWarnings(fc_forecast(fc_table(wflw), new_data = new_data, ...))
rm_drop_date <- function(rec) {
    rec %>% recipes::step_mutate(t = as.numeric(date)) %>% recipes::step_rm(date)
}

test_that("rows dropped by a filter are not taken for rows with missing values", {

    wflw <- rm_fit(
        recipes::recipe(value ~ date + x + z, rm_train) %>%
            recipes::step_filter(z != 3, skip = FALSE) %>%
            recipes::step_rm(x, z) %>%
            rm_drop_date(),
        rm_train
    )
    # As many missing values as filtered rows, in other rows
    new_data <- rm_test
    new_data$x[utils::tail(which(new_data$z != 3), sum(new_data$z == 3))] <- NA

    fcast <- rm_forecast(wflw, new_data, keep_data = TRUE)
    expect_equal(fcast$date, new_data$date[new_data$z != 3])
    expect_equal(fcast$.index, fcast$date)
    expect_equal(fcast$.value, rm_value_at(fcast$.index))
})

test_that("rows dropped for a missing lag are not taken for rows with missing values", {

    wflw <- rm_fit(
        recipes::recipe(value ~ date + x, rm_train) %>%
            recipes::step_lag(x, lag = 1) %>%
            recipes::step_naomit(lag_1_x, skip = FALSE) %>%
            recipes::step_rm(x, lag_1_x) %>%
            rm_drop_date(),
        rm_train
    )
    new_data <- rm_test
    new_data$x[20] <- NA

    fcast <- rm_forecast(wflw, new_data)
    expect_equal(fcast$.index, new_data$date[-1])
    expect_equal(fcast$.value, rm_value_at(fcast$.index))
})

test_that("rows sorted by step_ts_pad() keep their dates and ids without the date", {

    wflw <- rm_fit(
        recipes::recipe(value ~ date, rm_train) %>%
            timetk::step_ts_pad(date, by = "day", skip = FALSE) %>%
            rm_drop_date(),
        rm_train
    )
    fcast <- rm_forecast(wflw, rm_test[20:1, ], actual_data = rm_test[20:1, ])
    expect_equal(nrow(fcast), 40)
    expect_equal(fcast$.value, rm_value_at(fcast$.index))

    # The recipe interleaves a panel in id order
    wflw <- rm_fit(
        recipes::recipe(value ~ date + id, rm_panel_train) %>%
            timetk::step_ts_pad(date, by = "day", skip = FALSE) %>%
            recipes::step_dummy(id) %>%
            rm_drop_date(),
        rm_panel_train
    )
    new_data <- dplyr::arrange(rm_panel_test, id, date) %>%
        dplyr::mutate(value = value + ifelse(id == "b", 100, 1))
    acc <- fc_table(wflw) %>% fc_calibrate(new_data, id = "id") %>% fc_accuracy(acc_by_id = TRUE)
    expect_equal(acc$mae[acc$id == "a"], 1)
    expect_equal(acc$mae[acc$id == "b"], 100)
})

test_that("panel rows that share dates keep their ids when a recipe drops one", {

    wflw <- rm_fit(
        recipes::recipe(value ~ date + id + flag + x, rm_panel_train) %>%
            recipes::step_filter(flag == 0, skip = FALSE) %>%
            recipes::step_rm(flag, x) %>%
            recipes::step_mutate(t = as.numeric(date)) %>%
            recipes::step_dummy(id),
        rm_panel_train
    )
    # Series a loses the row of the date on which series b has a missing value
    new_data <- rm_panel_test
    on_date  <- new_data$date == rm_dates[45]
    new_data$flag[on_date & new_data$id == "a"] <- 1
    new_data$x[on_date & new_data$id == "b"]    <- NA

    fcast <- rm_forecast(wflw, new_data, keep_data = TRUE)
    expect_equal(nrow(fcast), 39)
    expect_equal(fcast$.value, fcast$value)
    expect_equal(fcast$id[fcast$.index == rm_dates[45]], "b")
})

test_that("reordered panel rows with predictors from the outcome do not swap ids", {

    rec <- recipes::recipe(value ~ date + id, rm_panel_train) %>%
        recipes::step_arrange(date, dplyr::desc(id), skip = FALSE) %>%
        recipes::step_mutate(high = as.numeric(value > 800), t = as.numeric(date)) %>%
        recipes::step_dummy(id)
    wflw <- rm_fit(rec, rm_panel_train)

    expect_error(rm_forecast(wflw, rm_panel_test, keep_data = TRUE), "could not match the forecast rows")
    utils::capture.output(expect_error(
        suppressWarnings(suppressMessages(fc_calibrate(fc_table(wflw), rm_panel_test, id = "id"))),
        "All models failed"
    ))

    # Rows in the order of the recipe are not moved
    sorted <- dplyr::arrange(rm_panel_test, date, dplyr::desc(id))
    fcast  <- rm_forecast(wflw, sorted, keep_data = TRUE)
    expect_equal(fcast$.value, fcast$value)
    expect_equal(fcast$id, sorted$id)
})

test_that("recipes that leave the rows in place still forecast", {

    # A step of another package, which the package does not know
    bake_plus <- function(object, new_data, ...) {
        new_data$plus <- new_data$x + 1
        new_data
    }
    registerS3method("prep", "step_rm_plus", function(x, training, info = NULL, ...) {
        x$trained <- TRUE
        x
    }, envir = asNamespace("recipes"))
    registerS3method("bake", "step_rm_plus", bake_plus, envir = asNamespace("recipes"))
    add_plus <- function(rec) {
        recipes::add_step(rec, recipes::step(
            subclass = "rm_plus", role = "predictor", trained = FALSE, skip = FALSE, id = "plus"
        ))
    }
    base <- recipes::recipe(value ~ date + x, rm_train)
    new_data <- rm_test
    new_data$x[3] <- NA

    recs <- list(
        unknown         = base %>% add_plus(),
        # The outcome changes the predictors, and gives no row numbers
        unknown_outcome = base %>% add_plus() %>%
            recipes::step_mutate(high = as.numeric(value > 500), value = cos(value)),
        select          = suppressWarnings(base %>% add_plus() %>% recipes::step_select(value, date, x)),
        naomit          = base %>% recipes::step_naomit(x, skip = FALSE),
        naomit_outcome  = base %>% recipes::step_mutate(high = as.numeric(value > 500)) %>%
            recipes::step_naomit(x, skip = FALSE),
        noise           = base %>% recipes::step_mutate(noise = stats::rnorm(dplyr::n())),
        noise_naomit    = base %>% recipes::step_mutate(noise = stats::rnorm(dplyr::n())) %>%
            recipes::step_naomit(x, skip = FALSE)
    )
    for (nm in names(recs)) {
        wflw  <- rm_fit(rm_drop_date(recs[[nm]]), rm_train)
        fcast <- rm_forecast(wflw, new_data)
        rows  <- if (grepl("naomit", nm)) -3 else 1:20
        expect_equal(fcast$.index, new_data$date[rows], info = nm)
    }

    # Rows added by step_ts_pad(), with the date as a predictor
    wflw <- rm_fit(
        recipes::recipe(value ~ date, rm_train) %>% timetk::step_ts_pad(date, by = "day", skip = FALSE),
        rm_train
    )
    fcast <- rm_forecast(wflw, rm_test[-3, ])
    expect_equal(fcast$.index, rm_test$date)
    expect_equal(fcast$.value, rm_test$value)
})

test_that("calibration pairs rows that a recipe shuffles", {

    # The actual and the prediction rows are drawn in different orders
    withr::local_seed(1)
    wflw <- rm_fit(
        recipes::recipe(value ~ date, rm_train) %>% recipes::step_sample(size = 40, skip = FALSE),
        rm_train
    )
    cal <- suppressWarnings(fc_calibrate(fc_table(wflw), rm_test))$.calibration_data[[1]]
    expect_setequal(cal$date, rm_test$date)
    expect_equal(cal$.actual, rm_value_at(cal$date))
    expect_equal(cal$.residuals, rep(0, 20))
})

test_that("matching rows does not draw random numbers", {

    wflw <- rm_fit(
        recipes::recipe(value ~ date + z, rm_train) %>%
            recipes::step_mutate(noise = stats::rnorm(dplyr::n())) %>%
            recipes::step_filter(z != 3, skip = FALSE),
        rm_train
    )
    withr::local_seed(1)
    expect_equal(nrow(rm_forecast(wflw, rm_test)), 13)
    after <- stats::runif(1)

    # The recipe itself draws them once
    set.seed(1)
    stats::rnorm(20)
    expect_equal(after, stats::runif(1))
})

test_that("rows that a recipe sorts and floors are not matched to the first date of the month", {

    # The lag of the outcome gives no row numbers, and the floored dates repeat
    rec <- recipes::recipe(value ~ date, rm_train) %>%
        recipes::step_mutate(t = as.numeric(date)) %>%
        recipes::step_arrange(dplyr::desc(date), skip = FALSE) %>%
        recipes::step_mutate(date = lubridate::floor_date(date, "month")) %>%
        recipes::step_lag(value, lag = 5) %>%
        recipes::step_naomit(lag_5_value, skip = TRUE)
    wflw <- rm_fit(rec, rm_train)
    expect_error(rm_forecast(wflw, rm_tbl, keep_data = TRUE), "could not match the forecast rows")

    # Dates that repeat because the rows do are matched
    wflw <- rm_fit(
        recipes::recipe(value ~ date, rm_train) %>%
            recipes::step_slice(1:20, 1:5, skip = FALSE) %>%
            recipes::step_mutate(high = as.numeric(value > 500)),
        rm_train
    )
    fcast <- rm_forecast(wflw, rm_test, keep_data = TRUE)
    expect_equal(fcast$date, rm_test$date[c(1:20, 1:5)])
    expect_equal(fcast$.index, fcast$date)
})

test_that("actual rows that cannot be matched are not labelled by position", {

    # Each series has its own scale, so the outcome does not carry row numbers
    scaled <- function(id, value) value / ifelse(id == "a", 200, 1213)
    rec <- recipes::recipe(value ~ date + id, rm_panel_train) %>%
        recipes::step_mutate(value = value / ifelse(id == "a", 200, 1213)) %>%
        recipes::step_arrange(id, date, skip = FALSE)
    new_data <- tibble::tibble(date = max(rm_dates) + 1, id = c("a", "b"))
    true_date <- function(value) {
        rm_panel$date[match(round(value, 8), round(scaled(rm_panel$id, rm_panel$value), 8))]
    }

    # The date is a predictor: each actual row has its own date
    wflw   <- rm_fit(rec, rm_panel_train)
    fcast  <- rm_forecast(wflw, new_data, actual_data = rm_panel)
    actual <- fcast[fcast$.key == "actual", ]
    expect_equal(nrow(actual), nrow(rm_panel))
    expect_equal(actual$.index, true_date(actual$.value))

    # The other columns of the actual rows are not known
    expect_warning(
        fcast <- fc_forecast(fc_table(wflw), new_data = new_data, actual_data = rm_panel, keep_data = TRUE),
        "Could not reconcile actual data"
    )
    expect_equal(as.character(fcast$.key), rep("prediction", 2))
    expect_equal(fcast$id, new_data$id)

    # No date, and rows already in the order of the recipe
    wflw <- rm_fit(rm_drop_date(rec), rm_panel_train)
    expect_warning(
        fcast <- fc_forecast(fc_table(wflw), new_data = new_data, actual_data = rm_panel),
        "Could not reconcile actual data"
    )
    expect_equal(as.character(fcast$.key), rep("prediction", 2))
    sorted <- dplyr::arrange(rm_panel, id, date)
    fcast  <- rm_forecast(wflw, new_data, actual_data = sorted, keep_data = TRUE)
    actual <- fcast[fcast$.key == "actual", ]
    expect_equal(actual$.index, sorted$date)
    expect_equal(actual$id, sorted$id)
})

test_that("actual rows keep their dates when a recipe floors the date in place", {

    # The outcome carries no row numbers through a lag or a scale per series
    floor_date <- function(rec, unit) {
        rec %>%
            recipes::step_mutate(t = as.numeric(date)) %>%
            recipes::step_mutate(date = lubridate::floor_date(date, !!unit))
    }
    add_lag <- function(rec) {
        rec %>%
            recipes::step_lag(value, lag = 20) %>%
            recipes::step_naomit(lag_20_value, skip = TRUE)
    }
    rec  <- recipes::recipe(value ~ date, rm_train)
    recs <- list(
        lagged = rec %>% floor_date("month") %>% add_lag(),
        # A step that can move rows, but does not
        sorted = rec %>% recipes::step_arrange(date, skip = FALSE) %>% floor_date("month") %>% add_lag()
    )
    for (nm in names(recs)) for (keep in c(FALSE, TRUE)) {
        wflw   <- rm_fit(recs[[nm]], rm_train)
        fcast  <- rm_forecast(wflw, rm_test, actual_data = rm_tbl, keep_data = keep)
        actual <- fcast[fcast$.key == "actual", ]
        expect_equal(actual$.index, rm_tbl$date, info = nm)
        expect_equal(actual$.value, rm_tbl$value, info = nm)
        if (keep) expect_equal(actual$date, rm_tbl$date, info = nm)
    }

    scaled <- recipes::recipe(value ~ date + id, rm_panel_train) %>%
        recipes::step_mutate(value = value / ifelse(id == "a", 200, 1213)) %>%
        floor_date("week")
    wflw   <- rm_fit(scaled, rm_panel_train)
    fcast  <- rm_forecast(wflw, rm_panel_test, actual_data = rm_panel)
    actual <- fcast[fcast$.key == "actual", ]
    expect_equal(actual$.index, rm_panel$date)
    expect_equal(actual$.value, rm_panel$value / ifelse(rm_panel$id == "a", 200, 1213))
})
