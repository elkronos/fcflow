# Ids and outcomes that are named like a column of the calibration data or the forecast

rn_data <- withr::with_seed(1, tibble::tibble(
    date   = rep(seq(as.Date("2018-01-01"), by = "month", length.out = 36), each = 2),
    series = rep(c("A", "B"), 36),
    value  = ifelse(series == "A", 1, 1000) * (1 + rnorm(72) / 100)
))
rn_lm   <- linear_reg() %>% set_engine("lm")
# A workflow that sorts the rows by series, or a model with the formula interface
rn_fit <- function(data, id, y, sorted = TRUE) {
    if (!sorted) return(fit(rn_lm, reformulate(c("date", id), y), data = data))
    rec <- recipes::recipe(reformulate(c("date", id), y), data) %>%
        recipes::step_arrange(!!rlang::sym(id), date)
    workflows::workflow() %>% workflows::add_recipe(rec) %>% workflows::add_model(rn_lm) %>% fit(data)
}
rn_cal <- function(id = "series", y = "value", sorted = TRUE) {
    data <- stats::setNames(rn_data, c("date", id, y))
    fit  <- rn_fit(data[1:48, ], id, y, sorted)
    list(test = data[49:72, ], cal = fc_calibrate(fc_table(fit), data[49:72, ], id = id))
}
widths <- function(x, id, ...) {
    fcast <- fc_forecast(x$cal, new_data = x$test, conf_by_id = TRUE, ...)
    c(tapply(fcast$.conf_hi - fcast$.value, fcast[[id]], mean))
}
rn_mae <- yardstick::metric_set(yardstick::mae)

test_that("an id named like a forecast column stays with its rows", {
    reference <- rn_cal()
    acc       <- fc_accuracy(reference$cal, metric_set = rn_mae, acc_by_id = TRUE)$mae
    for (sorted in c(TRUE, FALSE)) {
        for (id in c(".index", ".key", ".value", ".conf_lo", ".conf_hi", ".model_id", ".model_desc", ".nested.col")) {
            x   <- rn_cal(id, sorted = sorted)
            cal <- x$cal$.calibration_data[[1]]
            expect_equal(names(cal), c("date", ".actual", ".prediction", ".residuals", id))
            expect_equal(cal[[id]], ifelse(cal$.actual > 100, "B", "A"), info = id)

            expect_no_warning(found <- widths(x, paste0("data", id)))
            expect_equal(found, widths(reference, "series"), info = id)

            if (id %in% c(".model_id", ".model_desc", ".nested.col")) {
                expect_error(fc_accuracy(x$cal, metric_set = rn_mae, acc_by_id = TRUE), "does not work with an `id` named", info = id)
                expect_equal(nrow(fc_accuracy(x$cal, metric_set = rn_mae)), 1)
            } else {
                expect_equal(fc_accuracy(x$cal, metric_set = rn_mae, acc_by_id = TRUE)$mae, acc, info = id)
            }
        }
    }
    # The forecast of the calibration data, and with keep_data
    x <- rn_cal(".index")
    expect_equal(unique(fc_forecast(x$cal, conf_by_id = TRUE)$data.index), c("A", "B"))
    expect_warning(widths(x, "data.index", keep_data = TRUE), class = "fc_kept_data_renamed")
})

test_that("an id named like a calibration column is an error", {
    for (id in c(".actual", ".prediction", ".residuals")) {
        expect_error(rn_cal(id), "cannot be named", info = id)
    }
})

test_that("an outcome named like the row key or the index keeps its values", {
    for (y in c(".index", ".key", ".value", ".pred")) {
        for (sorted in c(TRUE, FALSE)) {
            x    <- rn_cal(y = y, sorted = sorted)
            cal  <- x$cal$.calibration_data[[1]]
            rows <- match(paste(cal$series, cal$date), paste(x$test$series, x$test$date))
            expect_equal(cal$.actual, x$test[[y]][rows], info = y)
            fcast <- fc_forecast(x$cal, new_data = x$test, actual_data = x$test)
            expect_equal(sort(fcast$.value[fcast$.key == "actual"]), sort(x$test[[y]]), info = y)
        }
    }
    # A transformation in the formula
    data <- dplyr::rename(rn_data, .index = value)
    fit  <- fit(rn_lm, log(.index) ~ date + series, data = data[1:48, ])
    cal  <- fc_calibrate(fc_table(fit), data[49:72, ])$.calibration_data[[1]]
    expect_equal(cal$.actual, log(data$.index[49:72]))
})
