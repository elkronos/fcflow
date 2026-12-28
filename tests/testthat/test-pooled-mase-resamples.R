# The warning about pooled MASE looks at every resample

pm_dates <- seq(as.Date("2020-01-01"), by = "month", length.out = 48)
pm_series <- function(id, level, months) {
    tibble::tibble(id = id, date = pm_dates[months], value = level + sin(months))
}
# Resamples that end after months 30, 36 and 42, and test three months each
pm_calibrate <- function(data, reverse = FALSE, id = "id") {
    splits <- lapply(c(30, 36, 42), function(k) {
        rsample::make_splits(list(
            analysis   = which(data$date <= pm_dates[k]),
            assessment = which(data$date > pm_dates[k] & data$date <= pm_dates[k + 3])
        ), data)
    })
    if (reverse) splits <- rev(splits)
    fit <- fit(linear_reg() %>% set_engine("lm"), value ~ date, data = data)
    suppressWarnings(fc_calibrate(fc_table(fit), rsample::manual_rset(splits, paste0("S", 1:3)), id = id))
}
pm_mase <- yardstick::metric_set(yardstick::mase)

test_that("several series in any resample give the pooled MASE warning", {
    withr::local_options(rlib_warning_verbosity = "verbose")
    first  <- pm_series("A", 100, 1:48)
    late   <- dplyr::bind_rows(first, pm_series("B", 10000, 34:48))
    ended  <- dplyr::bind_rows(first, pm_series("B", 10000, 1:36))
    for (data in list(late, ended)) for (reverse in c(FALSE, TRUE)) for (id in list("id", NULL)) {
        cal <- pm_calibrate(data, reverse, id)
        expect_warning(fc_accuracy(cal, metric_set = pm_mase), "holds several time series")
    }
    # An id that holds several series in the later resamples only
    coarse <- dplyr::mutate(late, id = "all")
    expect_warning(
        fc_accuracy(pm_calibrate(coarse), metric_set = pm_mase, acc_by_id = TRUE),
        "holds several time series"
    )
    # One series, and one series per id. The resamples can overlap.
    expect_no_warning(fc_accuracy(pm_calibrate(first), metric_set = pm_mase))
    expect_no_warning(fc_accuracy(pm_calibrate(late), metric_set = pm_mase, acc_by_id = TRUE))
    follow <- dplyr::bind_rows(pm_series("A", 100, 1:36), pm_series("B", 100, 37:48))
    expect_no_warning(fc_accuracy(pm_calibrate(follow), metric_set = pm_mase))
})
