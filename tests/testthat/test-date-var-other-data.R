# The checks of `date_var` leave data that is not a data frame to the other checks, so the
# errors for it are the same as in a call without them.

set.seed(1)
od_data <- tibble::tibble(
    date  = seq(as.Date("2020-01-01"), by = "month", length.out = 48),
    x     = rnorm(48),
    value = 100 + 10 * sin(2 * pi * (1:48) / 12) + rnorm(48)
)
od_lags  <- function(data) dplyr::mutate(data, l1 = dplyr::lag(value, 1))
od_train <- tidyr::drop_na(od_lags(od_data))
od_lm    <- parsnip::linear_reg() %>% parsnip::set_engine("lm")
od_fit   <- parsnip::fit(od_lm, value ~ l1 + x, od_train)
od_wflw  <- workflows::workflow() %>%
    workflows::add_formula(value ~ l1 + x) %>%
    workflows::add_model(od_lm) %>%
    parsnip::fit(od_train)

test_that("recursive() keeps its errors when `train_tail` is not a data frame", {
    last <- tail(od_data, 1)
    for (train_tail in list(NULL, as.matrix(last[c("value", "x")]), 1:3, as.list(last))) {
        for (date_var in list(NULL, "date")) {
            expect_error(recursive(od_fit, od_lags, train_tail, date_var = date_var), "`data` should be a data.frame", fixed = TRUE)
        }
    }
    expect_error(recursive(od_wflw, od_lags, NULL), "`n` must be a single number, not `NULL`", fixed = TRUE)
})

test_that("recursive() still checks a grouped `train_tail` for the named date", {
    grouped <- dplyr::group_by(tail(od_data, 2), x)
    expect_s3_class(recursive(od_fit, od_lags, grouped, date_var = "date"), "recursive")
    expect_error(recursive(od_fit, od_lags, grouped, date_var = "x"), class = "fc_date_var_not_a_date")
    expect_error(recursive(od_fit, od_lags, grouped, date_var = "dat"), class = "fc_date_var_not_found")
})

test_that("fc_forecast(h) keeps its error when `actual_data` is not a data frame", {
    tbl <- fc_table(parsnip::fit(od_lm, value ~ x + date, od_data))
    for (actual_data in list(ts(1:24), as.matrix(1:3), "a", list(1))) {
        for (date_var in list(NULL, "date")) {
            expect_error(
                suppressMessages(fc_forecast(tbl, h = 3, actual_data = actual_data, date_var = date_var)),
                "Forecast requires 'new_data', '.calibration_data', or 'actual_data'", fixed = TRUE
            )
        }
    }
})

test_that("fc_forecast(h) keeps its error when the object is not a Model Table", {
    for (object in list("a", 1, list(1), od_fit)) {
        for (actual_data in list(od_data, 1:3)) {
            expect_error(fc_forecast(object, h = 3, actual_data = actual_data), "Received an object of class")
        }
    }
    expect_no_warning(expect_error(fc_forecast(od_data, h = 3, actual_data = od_data), "Received an object of class"))
})

test_that("without a named date the check does not look at the data", {
    expect_null(check_named_dates(list(od_fit, NULL), stop("looked at the data"), "new_data"))
})
