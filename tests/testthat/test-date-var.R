# `date_var` names the date column of a model. Forecast, actual and calibration rows, `h`,
# refits and resamples all use the dates of this column.

library(recipes)

set.seed(1)
dv_data <- tibble::tibble(
    loaded = as.Date("2023-01-01") + sample(300, 80),
    date   = as.Date("2020-01-15") + 0:79,
    value  = 10 * (1:80) + rnorm(80),
    text   = format(date)
)
dv_train <- dv_data[1:50, ]
dv_test  <- dv_data[51:60, ]
dv_lm    <- parsnip::linear_reg() %>% parsnip::set_engine("lm")

# lm() warns about the derived date, which adds nothing to the trend
quietly <- function(x) suppressMessages(withCallingHandlers(x, warning = function(w) {
    if (grepl("rank-deficient", conditionMessage(w))) invokeRestart("muffleWarning")
}))
dv_fit <- function(rec, data = dv_train, spec = dv_lm) {
    workflows::workflow() %>% workflows::add_recipe(rec) %>% workflows::add_model(spec) %>% parsnip::fit(data)
}

# The derived date takes the place of `date`, which the recipe removes
due_recipe <- function(data = dv_train) {
    recipe(value ~ date, data) %>%
        step_mutate(trend = as.numeric(date), due = date + 30) %>%
        step_rm(date)
}
# The unrelated date is the only one left
loaded_recipe <- function(data = dv_train) {
    recipe(value ~ loaded + date, data) %>% step_mutate(date = as.numeric(date))
}
month_recipe <- function(data = dv_train) {
    recipe(value ~ date, data) %>%
        step_mutate(trend = as.numeric(date), month = lubridate::floor_date(date, "month")) %>%
        step_rm(date)
}

index_of <- function(fc, key = "prediction") fc$.index[fc$.key == key]

test_that("forecast, actual and calibration rows get the named date of the data", {
    for (rec in list(due_recipe(), loaded_recipe())) {
        tbl <- fc_table(dv_fit(rec), date_var = "date")
        cal <- quietly(fc_calibrate(tbl, dv_test))
        expect_identical(names(cal$.calibration_data[[1]])[1], "date")
        expect_identical(cal$.calibration_data[[1]]$date, dv_test$date)
        expect_identical(fc_residuals(cal)$.index, dv_test$date)

        fc <- quietly(fc_forecast(cal, new_data = dv_test, actual_data = dv_data))
        expect_identical(index_of(fc), dv_test$date)
        expect_identical(index_of(fc, "actual"), dv_data$date)
        expect_true(all(is.finite(fc$.conf_lo[fc$.key == "prediction"])))
    }
})

test_that("`date_var` does not change the predictions", {
    fit  <- dv_fit(due_recipe())
    with <- quietly(fc_forecast(fc_table(fit, date_var = "date"), new_data = dv_test))
    without <- suppressWarnings(fc_forecast(fc_table(fit), new_data = dv_test))
    expect_identical(with$.value, without$.value)
    expect_identical(without$.index, dv_test$date + 30)
})

test_that("naming the date that is used anyway changes nothing", {
    steps <- list(
        identity,
        function(rec) step_mutate(rec, date = as.numeric(date)),
        function(rec) step_log(rec, value)
    )
    for (change in steps) {
        fit <- dv_fit(change(recipe(value ~ date, dv_train)))
        run <- function(tbl) {
            cal <- suppressWarnings(fc_calibrate(tbl, dv_test))
            as.data.frame(suppressWarnings(
                fc_forecast(cal, new_data = dv_test, actual_data = dv_data[-1], keep_data = TRUE)
            ))
        }
        expect_equal(run(fc_table(fit, date_var = "date")), run(fc_table(fit)))
    }
})

test_that("`h` extends the named date, and each date goes through the recipe once", {
    tbl <- fc_table(dv_fit(due_recipe()), date_var = "date")
    cal <- quietly(fc_calibrate(tbl, dv_test))
    nxt <- quietly(fc_forecast(tbl, new_data = dv_data[61:65, ]))

    fc  <- quietly(fc_forecast(cal, h = 5, actual_data = dv_data[1:60, ]))
    expect_identical(index_of(fc), dv_data$date[61:65])
    expect_equal(index_of(fc, "actual"), dv_data$date[1:60])
    expect_equal(fc$.value[fc$.key == "prediction"], nxt$.value)

    # Without calibration, `h` extends the actual data
    fc2 <- quietly(fc_forecast(tbl, h = 5, actual_data = dv_data[1:60, ]))
    expect_identical(index_of(fc2), dv_data$date[61:65])
    expect_equal(fc2$.value[fc2$.key == "prediction"], nxt$.value)

    # Without new data, the calibration data is forecast
    expect_identical(index_of(quietly(fc_forecast(cal))), dv_test$date)
})

test_that("`date_var` can name a date that the recipe makes", {
    month <- function(x) lubridate::floor_date(x, "month")
    tbl   <- fc_table(dv_fit(month_recipe()), date_var = "month")
    cal   <- quietly(fc_calibrate(tbl, dv_test))
    fc    <- quietly(fc_forecast(cal, new_data = dv_test, actual_data = dv_data))
    expect_identical(cal$.calibration_data[[1]][[1]], month(dv_test$date))
    expect_identical(index_of(fc), month(dv_test$date))
    expect_identical(index_of(fc, "actual"), month(dv_data$date))

    # `h` extends the dates that the month comes from
    nxt <- quietly(fc_forecast(tbl, new_data = dv_data[61:65, ]))
    fc  <- quietly(fc_forecast(cal, h = 5))
    expect_equal(fc$.value, nxt$.value)
    expect_identical(fc$.index, month(dv_data$date[61:65]))
})

test_that("a date built from text dates the actual rows too, instead of an unrelated date", {
    rec <- recipe(value ~ loaded + text, dv_train) %>%
        step_mutate(text = as.Date(text), trend = as.numeric(text)) %>%
        step_rm(loaded)
    dat <- dv_data[c("loaded", "text", "value")]
    tbl <- fc_table(dv_fit(rec), date_var = "text")
    fc  <- quietly(fc_forecast(tbl, new_data = dat[51:60, ], actual_data = dat))
    expect_identical(index_of(fc), dv_test$date)
    expect_identical(index_of(fc, "actual"), dv_data$date)
    expect_error(quietly(fc_forecast(tbl, h = 3, actual_data = dat)), "cannot extend the dates")

    # Also when the data has no date column at all
    dat <- dv_data[c("text", "value")]
    rec <- recipe(value ~ text, dat[1:50, ]) %>% step_mutate(text = as.Date(text))
    cal <- fc_calibrate(fc_table(dv_fit(rec, dat[1:50, ])), dat[51:60, ], date_var = "text")
    fc  <- fc_forecast(cal, new_data = dat[51:60, ], actual_data = dat)
    expect_identical(index_of(fc), dv_test$date)
    expect_identical(index_of(fc, "actual"), dv_data$date)
})

test_that("rows that the recipe reorders or removes keep their named dates", {
    dat   <- dv_data
    dat$x <- sin(1:80)
    dat$x[c(3, 54)] <- NA
    rec <- recipe(value ~ date + x, dat[1:50, ]) %>%
        step_mutate(trend = as.numeric(date), due = date + 30) %>%
        step_rm(date) %>%
        step_arrange(dplyr::desc(trend), skip = FALSE) %>%
        step_naomit(all_predictors(), skip = FALSE)
    fc <- quietly(fc_forecast(
        fc_table(dv_fit(rec, dat[1:50, ]), date_var = "date"),
        new_data = dat[51:60, ], actual_data = dat, keep_data = TRUE
    ))
    expect_identical(fc$.index, fc$date)
    expect_setequal(as.character(index_of(fc)), as.character(dat$date[setdiff(51:60, 54)]))
    # The predictions belong to these dates
    pred <- fc[fc$.key == "prediction", ]
    expect_lt(max(abs(pred$.value - dat$value[match(pred$.index, dat$date)])), 5)
})

test_that("models without a recipe can show another date than they use", {
    fit <- parsnip::fit(dv_lm, value ~ date, dv_train)
    fc  <- fc_forecast(fc_table(fit, date_var = "loaded"), new_data = dv_test, actual_data = dv_data)
    expect_identical(index_of(fc), dv_test$loaded)
    expect_identical(index_of(fc, "actual"), dv_data$loaded)

    # The dates that the model uses still tell which rows are training rows
    arima <- arima_reg(non_seasonal_differences = 1) %>% parsnip::set_engine("arima")
    tbl   <- fc_table(suppressMessages(parsnip::fit(arima, value ~ date, dv_train)), date_var = "loaded")
    expect_identical(fc_calibrate(tbl, dv_train)$.type, "Fitted")
    expect_identical(fc_calibrate(tbl, dv_test)$.type, "Test")
    expect_no_warning(fc_forecast(tbl, new_data = dv_test))
})

test_that("each model keeps its own name in tables, files and refits", {
    fit   <- dv_fit(due_recipe())
    named <- function(tbl) purrr::map(tbl$.model, attr, "fc_date_var")
    tbl   <- combine_fc_tables(fc_table(fit, date_var = "date"), fc_table(fit, date_var = "due"), fc_table(fit))
    expect_identical(named(tbl), list("date", "due", NULL))
    expect_identical(named(dplyr::filter(tbl, .model_id == 2)), list("due"))

    file <- withr::local_tempfile()
    saveRDS(tbl, file)
    expect_identical(named(readRDS(file)), list("date", "due", NULL))

    refit <- quietly(suppressWarnings(fc_refit(tbl, dv_data[1:60, ])))
    expect_identical(named(refit), list("date", "due", NULL))
    fc <- suppressWarnings(fc_forecast(refit, new_data = dv_data[61:62, ], actual_data = dv_data))
    expect_identical(index_of(fc), dv_data$date[61:62] + c(0, 0, 30, 30, 30, 30))

    # A later name replaces the first one
    expect_identical(named(quietly(fc_calibrate(tbl[1:2, ], dv_test, date_var = "date"))), list("date", "date"))
    expect_identical(named(quietly(fc_refit(tbl[1:2, ], dv_test, date_var = "date"))), list("date", "date"))

    # Only `date_var` adds the attribute
    expect_identical(fc_table(fit)$.model[[1]], fit)
    expect_identical(fc_table(fit, date_var = "date")$.model_desc, fc_table(fit)$.model_desc)
})

test_that("a refit remembers the range of the named dates", {
    cal   <- quietly(fc_calibrate(fc_table(dv_fit(due_recipe()), date_var = "date"), dv_test))
    refit <- quietly(fc_refit(cal, dv_data[1:60, ]))
    fc    <- quietly(fc_forecast(refit, h = 3))
    expect_identical(fc$.index, dv_data$date[61:63])
    expect_warning(quietly(fc_calibrate(refit, dv_test)), "refit")
})

test_that("a name given after the calibration does not mix dates", {
    # The calibration data kept the dates before the recipe
    cal <- suppressWarnings(fc_calibrate(fc_table(dv_fit(due_recipe())), dv_test))
    fc  <- quietly(fc_forecast(cal, h = 3, date_var = "date"))
    expect_identical(fc$.index, dv_data$date[61:63])

    # Here it has those of another column
    cal <- suppressWarnings(fc_calibrate(fc_table(dv_fit(loaded_recipe())), dv_test))
    expect_error(fc_forecast(cal, h = 3, date_var = "date"), class = "fc_date_var_calibration")
})

test_that("resamples use the named date of each model", {
    resamples <- rsample::rolling_origin(dv_data[1:60, ], initial = 30, assess = 3, skip = 5)
    due   <- fc_table(dv_fit(due_recipe()), date_var = "date")
    month <- fc_table(dv_fit(month_recipe()), date_var = "month")
    cal   <- quietly(fc_calibrate(suppressMessages(combine_fc_tables(due, month)), resamples))
    held  <- purrr::map(resamples$splits, rsample::assessment)
    dates <- do.call(c, purrr::map(held, "date"))
    expect_identical(cal$.calibration_data[[1]]$date, dates)
    expect_identical(cal$.calibration_data[[2]][[1]], lubridate::floor_date(dates, "month"))
    expect_identical(cal$.calibration_data[[1]]$.horizon, rep(1:3, length(held)))

    # `h` starts after the latest resample, also when several share a month
    fc <- quietly(fc_forecast(cal, h = 3, conf_method = "normal_by_horizon"))
    expect_identical(fc$.index[fc$.model_id == 1], max(dates) + 1:3)
    nxt <- dv_data[dv_data$date %in% (max(dates) + 1:3), ]
    expect_equal(
        fc$.value[fc$.model_id == 2],
        quietly(fc_forecast(month, new_data = nxt))$.value
    )
})

test_that("grouped baselines and intervals by id use the named date", {
    set.seed(2)
    panel <- purrr::map_dfr(c("a", "b"), function(id) {
        tibble::tibble(id = id, date = dv_data$date + 3 * (id == "b"), value = 100 + 10 * (1:80) + rnorm(80))
    })
    row   <- rep(1:80, 2)
    train <- panel[row <= 50, ]
    test  <- panel[row %in% 51:60, ]
    rec   <- recipe(value ~ date + id, train) %>% step_mutate(due = date + 30) %>% step_rm(date)
    specs <- list(
        naive_reg(id = "id") %>% parsnip::set_engine("naive"),
        naive_reg(id = "id", seasonal_period = 7) %>% parsnip::set_engine("snaive"),
        window_reg(id = "id", window_size = 4) %>% parsnip::set_engine("window_function", window_function = mean)
    )
    for (spec in specs) {
        fit <- suppressMessages(dv_fit(rec, train, spec))
        cal <- quietly(fc_calibrate(fc_table(fit, date_var = "date"), test, id = "id"))
        old <- suppressWarnings(fc_calibrate(fc_table(fit), test, id = "id"))
        expect_identical(cal$.calibration_data[[1]]$date, test$date)
        expect_identical(cal$.calibration_data[[1]]$id, test$id)
        expect_identical(cal$.calibration_data[[1]]$.prediction, old$.calibration_data[[1]]$.prediction)
        expect_identical(cal$.type, old$.type)

        fc <- quietly(fc_forecast(cal, new_data = test, actual_data = panel, conf_by_id = TRUE))
        expect_identical(index_of(fc), test$date)
        expect_true(all(is.finite(fc$.conf_lo[fc$.key == "prediction"])))
    }
})

test_that("workflow sets, nested tables and recursive models take `date_var`", {
    skip_if_not_installed("workflowsets")
    set <- workflowsets::workflow_set(list(due = due_recipe()), list(lm = dv_lm))
    tbl <- suppressMessages(fc_fit_workflowset(set, dv_train, date_var = "date"))
    expect_identical(quietly(fc_forecast(tbl, new_data = dv_test))$.index, dv_test$date)
    expect_error(fc_fit_workflowset(set, dv_train, date_var = "dat"), class = "fc_date_var_not_found")

    nested <- dplyr::bind_rows(a = dv_data, b = dv_data, .id = "id") %>%
        dplyr::select(id, date, value) %>%
        extend_timeseries(id, date, .length_future = 5) %>%
        nest_timeseries(id, .length_future = 5) %>%
        split_nested_timeseries(.length_test = 8)
    wflw <- workflows::workflow() %>%
        workflows::add_recipe(due_recipe(nested$.actual_data[[1]])) %>%
        workflows::add_model(dv_lm)
    control <- control_nested_fit(verbose = FALSE)
    fit <- quietly(fc_nested_fit(nested, wflw, control = control, date_var = "date"))
    fc  <- extract_nested_test_forecast(fit)
    expect_identical(unique(index_of(fc)), dv_data$date[73:80])
    refit <- quietly(fc_nested_refit(fit, control = control_nested_refit(verbose = FALSE)))
    fc    <- extract_nested_future_forecast(refit)
    expect_identical(unique(index_of(fc)), dv_data$date[80] + 1:5)
    expect_error(fc_nested_fit(nested, wflw, control = control, date_var = "dat"), class = "fc_date_var_not_found")

    lags <- function(data) dplyr::mutate(data, lag2 = dplyr::lag(value, 2))
    full <- lags(dv_data[c("loaded", "date", "value")])
    trn  <- full[3:50, ]
    fit  <- dv_fit(recipe(value ~ ., trn) %>% step_rm(loaded, date), trn)
    rec  <- recursive(fit, transform = lags, train_tail = utils::tail(trn, 5), date_var = "date")
    new  <- full[51:55, ]
    new$value <- NA
    new$lag2[3:5] <- NA
    expect_identical(quietly(fc_forecast(fc_table(rec), new_data = new))$.index, new$date)
    refit <- quietly(fc_refit(fc_table(rec), full[3:60, ]))
    expect_identical(attr(refit$.model[[1]], "fc_date_var"), "date")
    expect_error(
        recursive(fit, transform = lags, train_tail = utils::tail(trn, 5), date_var = "dat"),
        class = "fc_date_var_not_found"
    )
})

test_that("a wrong `date_var` stops with the date columns of the data", {
    fit <- dv_fit(due_recipe())
    tbl <- fc_table(fit)
    for (bad in list(1, c("date", "due"), NA_character_, "")) {
        expect_error(fc_table(fit, date_var = bad), "must be one quoted column name")
        expect_error(as_fc_table(list(fit), date_var = bad), "must be one quoted column name")
        expect_error(fc_calibrate(tbl, dv_test, date_var = bad), "must be one quoted column name")
        expect_error(fc_forecast(tbl, new_data = dv_test, date_var = bad), "must be one quoted column name")
        expect_error(fc_refit(tbl, dv_test, date_var = bad), "must be one quoted column name")
    }
    expect_error(fc_calibrate(tbl, dv_test, date_var = date), "must be one quoted column name")
    expect_error(fc_calibrate(tbl, dv_test, date_var = no_such_name), "must be one quoted column name")

    expect_error(fc_calibrate(tbl, dv_test, date_var = "dat"), "\"loaded\" and \"date\"", class = "fc_date_var_not_found")
    expect_error(fc_forecast(tbl, new_data = dv_test, date_var = "dat"), class = "fc_date_var_not_found")
    expect_error(fc_refit(tbl, dv_test, date_var = "dat"), class = "fc_date_var_not_found")
    expect_error(fc_calibrate(tbl, dv_test, date_var = "value"), "double", class = "fc_date_var_not_found")
    # fc_table() has no data to check the name with
    expect_error(fc_calibrate(fc_table(fit, date_var = "dat"), dv_test), class = "fc_date_var_not_found")
})

test_that("functions that calibrate new data pass `date_var` on", {
    tbl <- fc_table(dv_fit(due_recipe()))
    expect_identical(quietly(fc_residuals(tbl, dv_test, date_var = "date"))$.index, dv_test$date)
    expect_no_warning(quietly(fc_accuracy(tbl, dv_test, date_var = "date")))
    expect_no_warning(quietly(fc_residuals_test(tbl, dv_test, date_var = "date")))
})
