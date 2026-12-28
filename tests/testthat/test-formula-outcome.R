# Workflows with a formula that transforms the outcome

d_fo <- tibble::tibble(
    date  = seq(as.Date("2015-01-01"), by = "month", length.out = 48),
    value = exp(1 + 0.02 * 1:48 + 0.1 * sin(1:48)),
    base  = 5 + cos(1:48)
)
train_fo <- d_fo[1:36, ]
lm_fo    <- parsnip::set_engine(parsnip::linear_reg(), "lm")
fit_fo   <- function(formula, data = train_fo) {
    parsnip::fit(workflows::add_model(workflows::add_formula(workflows::workflow(), formula), lm_fo), data)
}
values_fo <- function(fc) fc$.value[fc$.key == "prediction"]

test_that("a workflow with a transformed outcome forecasts data without the outcome", {
    formulas <- list(
        value ~ date, log(value) ~ date, sqrt(value) ~ date, log1p(value) ~ date, log(value + base) ~ date,
        # These do not take the placeholder
        sqrt(20 - value) ~ date, log_interval_vec(value, limit_lower = 0, limit_upper = 20) ~ date
    )
    log_interval_vec <- timetk::log_interval_vec
    new <- d_fo[37:48, "date"]
    for (formula in formulas) {
        wf    <- suppressMessages(fit_fo(formula))
        model <- fc_table(wf)
        want  <- predict(wf, new)$.pred

        expect_no_warning(fc <- suppressMessages(fc_forecast(model, new_data = new)))
        expect_equal(values_fo(fc), want)
        fc <- suppressMessages(fc_forecast(model, h = 12, actual_data = train_fo))
        expect_equal(values_fo(fc), want)
        expect_equal(sum(fc$.key == "actual"), 36)
    }

    # One of the two outcome variables is there
    fc <- suppressMessages(fc_forecast(fc_table(fit_fo(log(value + base) ~ date)), new_data = d_fo[37:48, c("date", "base")]))
    expect_equal(values_fo(fc), predict(fit_fo(log(value + base) ~ date), new)$.pred)
})

test_that("a transformed outcome works with `h` after calibration and refit", {
    wf  <- fit_fo(log(value) ~ date)
    cal <- suppressMessages(fc_calibrate(fc_table(wf), d_fo[37:48, ]))
    fc  <- suppressMessages(fc_forecast(cal, h = 6, actual_data = d_fo))
    new <- tibble::tibble(date = seq(as.Date("2019-01-01"), by = "month", length.out = 6))
    expect_equal(values_fo(fc), predict(wf, new)$.pred)
    refit <- suppressMessages(fc_refit(cal, d_fo))
    fc    <- suppressMessages(fc_forecast(refit, h = 6, actual_data = d_fo))
    expect_equal(values_fo(fc), predict(fit_fo(log(value) ~ date, d_fo), new)$.pred)
})

test_that("predictors from the outcome are still found", {
    wf <- fit_fo(log(value) ~ date + dplyr::lag(value))
    expect_error(
        suppressMessages(fc_forecast(fc_table(wf), new_data = d_fo[37:48, "date"])),
        "computes predictors from the outcome"
    )
})

test_that("a recursive model does not take lags from the placeholder", {
    lags <- function(data) dplyr::mutate(data, lag1 = dplyr::lag(value, 1))
    wf   <- fit_fo(log(value) ~ lag1 + date, tidyr::drop_na(lags(train_fo)))
    rec  <- suppressWarnings(recursive(wf, lags, train_tail = utils::tail(train_fo, 1)))
    run  <- function(new) suppressWarnings(suppressMessages(fc_forecast(fc_table(rec), new_data = new)))
    new  <- dplyr::mutate(d_fo[37:40, ], value = NA_real_)
    full <- lags(dplyr::bind_rows(train_fo[36, ], new))[-1, ]
    expect_equal(values_fo(run(full[c("date", "lag1")])), values_fo(run(full)))
})
