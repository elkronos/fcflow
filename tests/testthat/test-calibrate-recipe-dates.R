# In-sample calibration when the recipe changes the date column in place

month_starts <- seq(as.Date("2018-01-01"), by = "month", length.out = 36)
panel_at <- function(dates) {
    withr::with_seed(1, dplyr::bind_rows(
        tibble::tibble(id = "A", date = dates, value = 100 + cumsum(rnorm(length(dates)))),
        tibble::tibble(id = "B", date = dates, value = 500 + cumsum(rnorm(length(dates))))
    ))
}
month_ends <- panel_at(lubridate::ceiling_date(month_starts, "month") - 1)

fit_dates <- function(spec, data, expr = NULL, sort = FALSE) {
    rec <- recipes::recipe(value ~ ., data)
    if (!is.null(expr)) rec <- recipes::step_mutate(rec, date = !!expr)
    if (sort) rec <- recipes::step_arrange(rec, id, dplyr::desc(date))
    fit(workflows::workflow() %>% workflows::add_recipe(rec) %>% workflows::add_model(spec), data)
}
to_floor   <- quote(lubridate::floor_date(date, "month"))
to_ceiling <- quote(lubridate::ceiling_date(date + 1, "month"))
cal_of     <- function(wf, new_data, id = "id") {
    tbl <- suppressMessages(fc_calibrate(fc_table(wf), new_data, id = id))
    list(type = tbl$.type, data = tbl$.calibration_data[[1]])
}

specs <- list(
    naive  = naive_reg(id = "id") %>% set_engine("naive"),
    snaive = naive_reg(id = "id", seasonal_period = 12) %>% set_engine("snaive"),
    window = window_reg(id = "id", window_size = 3) %>%
        set_engine("window_function", window_function = mean)
)

test_that("grouped baselines find their fitted values when the recipe changes the dates", {
    for (nm in names(specs)) {
        plain <- cal_of(fit_dates(specs[[nm]], month_ends), month_ends)
        for (expr in list(to_floor, to_ceiling)) {
            cal <- cal_of(fit_dates(specs[[nm]], month_ends, expr), month_ends)
            expect_equal(cal$type, "Fitted", info = nm)
            expect_equal(cal$data$.actual, month_ends$value, info = nm)
            expect_equal(cal$data$.prediction, plain$data$.prediction, info = nm)
            expect_equal(cal$data$id, month_ends$id, info = nm)
        }
    }
    # The naive error is the mean absolute change of each series
    oracle <- mean(abs(unlist(tapply(month_ends$value, month_ends$id, diff))))
    acc <- fc_calibrate(fc_table(fit_dates(specs$naive, month_ends, to_floor)), month_ends) %>%
        fc_accuracy(metric_set = yardstick::metric_set(yardstick::mae))
    expect_equal(acc$mae, oracle)
})

test_that("the dates of a changed and sorted recipe stay with their rows", {
    cal   <- cal_of(fit_dates(specs$naive, month_ends, to_floor, sort = TRUE), month_ends)$data
    key   <- paste(month_ends$id, lubridate::floor_date(month_ends$date, "month"))
    rows  <- match(paste(cal$id, cal$date), key)
    expect_equal(cal$.actual, month_ends$value[rows])
    # sorted in reverse date order, the "fitted" value is that of the row before
    expect_equal(sum(is.na(cal$.prediction)), 2)
})

test_that("a test set after the training data is not taken as in-sample", {
    data  <- panel_at(month_starts)
    train <- dplyr::filter(data, date <= as.Date("2020-06-01"))
    test  <- dplyr::filter(data, date > as.Date("2020-06-01"))
    last  <- rep(train$value[train$date == max(train$date)], each = 6)
    for (expr in list(to_floor, to_ceiling)) {
        cal <- cal_of(fit_dates(specs$naive, train, expr), test)
        expect_equal(cal$type, "Test")
        expect_equal(cal$data$.prediction, last)
        expect_equal(cal$data$.actual, test$value)
    }
    # A test set with rows on both sides of the end of the training data
    cal <- cal_of(fit_dates(specs$naive, train, to_ceiling), data)$data
    expect_equal(cal$.actual, data$value)
    expect_equal(cal$.prediction[data$date > as.Date("2020-06-01")], last)
    lagged <- unlist(tapply(data$value, data$id, dplyr::lag), use.names = FALSE)
    inside <- data$date <= as.Date("2020-06-01")
    expect_equal(cal$.prediction[inside], lagged[inside])
})

weeks    <- panel_at(seq(as.Date("2020-01-06"), by = "week", length.out = 40))
lag_of   <- function(data) unlist(tapply(data$value, data$id, dplyr::lag), use.names = FALSE)
# A workflow whose recipe was made with other data, as for resamples: the dates
# of the training rows before the recipe are then not known
fit_other <- function(spec, data, expr) {
    rec <- recipes::recipe(value ~ ., data[c(1:3, nrow(data)), ]) %>% recipes::step_mutate(date = !!expr)
    fit(workflows::workflow() %>% workflows::add_recipe(rec) %>% workflows::add_model(spec), data)
}

test_that("rows that get the same date in the recipe keep their own values", {
    lags <- lag_of(weeks)
    rev  <- rev(seq_len(nrow(weeks)))
    for (fitter in list(fit_dates, fit_other)) {
        wf <- fitter(specs$naive, weeks, to_floor)
        expect_no_warning(cal <- cal_of(wf, weeks))
        expect_equal(cal$type, "Fitted")
        expect_equal(cal$data$.actual, weeks$value)
        expect_equal(cal$data$.prediction, lags)
        # The order of new_data does not matter
        expect_no_warning(cal <- cal_of(wf, weeks[rev, ])$data)
        expect_equal(cal$.actual, weeks$value[rev])
        expect_equal(cal$.prediction, lags[rev])
    }

    # Some of the rows of a month, also of the last one
    for (rows in list(36, 40, c(20, 37:40, 78))) {
        cal <- cal_of(fit_dates(specs$naive, weeks, to_floor), weeks[rows, ])
        expect_equal(cal$type, "Fitted")
        expect_equal(cal$data$.actual, weeks$value[rows])
        expect_equal(cal$data$.prediction, lags[rows])
    }
    expect_warning(
        part <- cal_of(wf, weeks[36, ])$data,
        "had several for the same series and date", class = "fc_no_fitted_value"
    )
    expect_true(is.na(part$.prediction))
})

test_that("a refit on unsorted data keeps the values of rows with the same date", {
    shuffled <- weeks[withr::with_seed(1, sample(nrow(weeks))), ]
    first    <- dplyr::filter(shuffled, date < as.Date("2020-08-01"))
    refit    <- suppressWarnings(suppressMessages(fc_refit(fc_table(fit_dates(specs$naive, first, to_floor)), shuffled)))
    wf       <- refit$.model[[1]]

    expect_no_warning(cal <- cal_of(wf, shuffled))
    expect_equal(cal$type, "Fitted")
    expect_equal(cal$data$.actual, shuffled$value)
    expect_equal(cal$data$.prediction, wf$fit$fit$fit$data$.fitted)
    # In another order, the rows of a month cannot be told apart
    expect_warning(cal <- cal_of(wf, weeks)$data, class = "fc_no_fitted_value")
    expect_equal(cal$.actual, weeks$value)
    several <- duplicated(cal[c("id", "date")]) | duplicated(cal[c("id", "date")], fromLast = TRUE)
    expect_true(all(is.na(cal$.prediction[several])))
    fitted <- wf$fit$fit$fit$data$.fitted[match(paste(weeks$id, weeks$date), paste(shuffled$id, shuffled$date))]
    expect_equal(cal$.prediction[!several], fitted[!several])
})

test_that("a test set that starts in the last training period is not in-sample", {
    hours <- panel_at(as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:99)
    cases <- list(
        list(weeks, as.Date("2020-09-07"), to_floor),
        list(weeks, as.Date("2020-09-14"), to_floor),
        list(weeks, as.Date("2020-09-07"), to_ceiling),
        list(panel_at(as.Date("2024-01-01") + 0:59), as.Date("2024-02-07"), quote(lubridate::floor_date(date, "week"))),
        list(hours, as.POSIXct("2024-01-03 11:00", tz = "UTC"), quote(lubridate::floor_date(date, "day")))
    )
    for (case in cases) {
        data  <- case[[1]]
        after <- data$date > case[[2]]
        train <- data[!after, ]
        last  <- rep(train$value[train$date == case[[2]]], each = sum(after) / 2)
        lags  <- lag_of(train)
        for (fitter in list(fit_dates, fit_other)) {
            expect_no_warning(cal <- cal_of(fitter(specs$naive, train, case[[3]]), data[after, ]))
            expect_equal(cal$type, "Test")
            expect_equal(cal$data$.actual, data$value[after])
            expect_equal(cal$data$.prediction, last)

            # Together with the training data
            expect_no_warning(cal <- cal_of(fitter(specs$naive, train, case[[3]]), data)$data)
            expect_equal(cal$.actual, data$value)
            expect_equal(cal$.prediction[!after], lags)
            expect_equal(cal$.prediction[after], last)
        }
    }
})

test_that("single series find their fitted values when the recipe changes the dates", {
    one  <- dplyr::filter(month_ends, id == "A") %>% dplyr::select(date, value)
    spec <- naive_reg() %>% set_engine("naive")
    for (expr in list(to_floor, to_ceiling)) {
        wf <- fit_dates(spec, one, expr)
        expect_no_warning(cal <- cal_of(wf, one, id = NULL))
        expect_equal(cal$type, "Fitted")
        expect_equal(cal$data$.actual, one$value)
        expect_equal(cal$data$.prediction, dplyr::lag(one$value))
        # Every one of these dates is also a changed date of the training data
        cal <- cal_of(wf, dplyr::slice(one, 5:20), id = NULL)
        expect_equal(cal$data$.actual, one$value[5:20])
        expect_equal(cal$data$.prediction, one$value[4:19])
    }
    # The first test month after the training data, which ceiling_date() stores
    # as the last training date
    first <- dplyr::filter(panel_at(month_starts), id == "A") %>% dplyr::select(date, value)
    cal   <- cal_of(fit_dates(spec, first[1:30, ], to_ceiling), first[31, ], id = NULL)
    expect_equal(cal$type, "Test")
    expect_equal(cal$data$.actual, first$value[31])
})

# Rows of 28 days: each month has one row of a series, but the first row after the
# training data is in the same month as the last training row
days28   <- panel_at(as.Date("2024-01-29") + 28 * 0:14)
is_after <- days28$date > as.Date("2024-12-20")

test_that("a row after the training data in its last month is not in-sample", {
    train <- days28[!is_after, ]
    test  <- days28[is_after, ]
    last  <- rep(train$value[train$date == max(train$date)], each = 3)
    lags  <- lag_of(train)
    for (fitter in list(fit_dates, fit_other)) {
        wf <- fitter(specs$naive, train, to_floor)
        expect_no_warning(cal <- cal_of(wf, test))
        expect_equal(cal$type, "Test")
        expect_equal(cal$data$.actual, test$value)
        expect_equal(cal$data$.prediction, last)

        # With all or some of the training data
        for (from in c("2024-01-01", "2024-08-01")) {
            rows <- days28$date >= as.Date(from)
            expect_no_warning(cal <- cal_of(wf, days28[rows, ])$data)
            expect_equal(cal$.actual, days28$value[rows])
            expect_equal(cal$.prediction[is_after[rows]], last)
            expect_equal(cal$.prediction[!is_after[rows]], lags[train$date >= as.Date(from)])
        }
        # In-sample rows only
        rows <- train$date >= as.Date("2024-08-01")
        cal  <- cal_of(wf, train[rows, ])
        expect_equal(cal$type, "Fitted")
        expect_equal(cal$data$.prediction, lags[rows])
    }
})

test_that("a single series does not take such a row as in-sample", {
    one   <- dplyr::filter(days28, id == "A") %>% dplyr::select(date, value)
    after <- one$date > as.Date("2024-12-20")
    lags  <- dplyr::lag(one$value)
    for (fitter in list(fit_dates, fit_other)) {
        wf  <- fitter(naive_reg() %>% set_engine("naive"), one[!after, ], to_floor)
        cal <- suppressWarnings(cal_of(wf, one[after, ][1, ], id = NULL))
        expect_equal(cal$type, "Test")
        expect_equal(cal$data$.actual, one$value[after][1])
        expect_equal(cal$data$.prediction, one$value[sum(!after)])

        for (rows in list(which(!after), 5:sum(!after))) {
            expect_no_warning(cal <- cal_of(wf, one[rows, ], id = NULL))
            expect_equal(cal$type, "Fitted")
            expect_equal(cal$data$.actual, one$value[rows])
            expect_equal(cal$data$.prediction, lags[rows])
        }
    }
})

test_that("a second half of a month is not taken as the first half", {
    daily <- dplyr::filter(panel_at(as.Date("2024-01-01") + 0:29), id == "A") %>% dplyr::select(date, value)
    for (fitter in list(fit_dates, fit_other)) {
        wf  <- fitter(naive_reg() %>% set_engine("naive"), daily[1:15, ], to_floor)
        cal <- suppressWarnings(cal_of(wf, daily[16:30, ], id = NULL))
        expect_equal(cal$type, "Test")
        expect_equal(cal$data$.actual, daily$value[16:30])
        expect_equal(cal$data$.prediction, rep(daily$value[15], 15))
    }
})
