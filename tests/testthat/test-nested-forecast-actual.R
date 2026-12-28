# fc_nested_forecast(h = , include_actual = FALSE)

nested_na <- function(dates, n_test) {
    set.seed(1)
    d   <- tibble::tibble(id = rep(c("a", "b"), each = length(dates)), date = rep(dates, 2))
    d   <- dplyr::mutate(d, value = 100 + seq_along(date) + stats::rnorm(dplyr::n()))
    rec <- recipes::recipe(value ~ date, d) %>%
        recipes::step_mutate(num = as.numeric(date)) %>%
        recipes::step_rm(date)
    wf  <- workflows::workflow(rec, parsnip::set_engine(parsnip::linear_reg(), "lm"))
    suppressWarnings(suppressMessages(
        extend_timeseries(d, id, date, n_test) %>%
            nest_timeseries(id, n_test) %>%
            split_nested_timeseries(n_test) %>%
            fc_nested_fit(wf, control = control_nested_fit(verbose = FALSE)) %>%
            fc_nested_refit(control = control_nested_refit(verbose = FALSE))
    ))
}

test_that("include_actual = FALSE gives the predictions of TRUE", {
    days <- as.Date("2024-01-01") + 0:140
    days <- days[!format(days, "%u") %in% c("6", "7")]
    for (n_test in 1:2) {
        fit <- nested_na(days, n_test)
        for (cores in if (n_test == 2) 1:2 else 1) {
            run <- function(actual) {
                control <- control_nested_forecast(verbose = FALSE, allow_par = cores > 1, cores = cores)
                suppressWarnings(suppressMessages(fc_nested_forecast(fit, h = 3, include_actual = actual, control = control)))
            }
            with_actual <- run(TRUE)
            predictions <- run(FALSE)
            expect_equal(unique(as.character(predictions$.key)), "prediction")
            expect_equal(predictions$.index, rep(max(days) + 1:3, 2))
            expect_equal(
                drop_time(predictions),
                drop_time(dplyr::filter(with_actual, .key == "prediction"))
            )
        }
    }
})
