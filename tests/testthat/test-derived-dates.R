# The first date column after the recipe is the date of the forecast rows, also when
# the recipe derived it

dd_tbl   <- tibble::tibble(date = as.Date("2020-01-15") + 0:59, value = 10 * (1:60))
dd_train <- dd_tbl[1:40, ]
dd_test  <- dd_tbl[41:60, ]

dd_fit <- function(rec, spec = parsnip::linear_reg() %>% parsnip::set_engine("lm")) {
    suppressMessages(
        workflows::workflow() %>%
            workflows::add_recipe(rec) %>%
            workflows::add_model(spec) %>%
            parsnip::fit(dd_train)
    )
}
dd_dates <- function(wflw) {
    fcast <- suppressWarnings(fc_forecast(fc_table(wflw), new_data = dd_test, actual_data = dd_tbl))
    expect_equal(fcast$.index[fcast$.key == "actual"], dd_tbl$date)
    fcast$.index[fcast$.key == "prediction"]
}
dd_rec <- recipes::recipe(value ~ date, dd_train)

test_that("forecast and calibration rows have the first date after the recipe", {

    recs <- list(
        shifted = dd_rec %>%
            recipes::step_mutate(t = as.numeric(date), due = date + 30) %>%
            recipes::step_rm(date),
        month   = dd_rec %>%
            recipes::step_mutate(t = as.numeric(date), month = lubridate::floor_date(date, "month")) %>%
            recipes::step_rm(date),
        id_role = dd_rec %>%
            recipes::step_mutate(t = as.numeric(date), due = date + 30, role = "predictor") %>%
            recipes::update_role(date, new_role = "ID"),
        renamed = dd_rec %>% recipes::step_rename(ds = date),
        # The date itself is still a predictor
        both    = dd_rec %>% recipes::step_mutate(due = date + 30, .before = 1)
    )
    dates <- list(
        shifted = dd_test$date + 30,
        month   = lubridate::floor_date(dd_test$date, "month"),
        id_role = dd_test$date + 30,
        renamed = dd_test$date,
        both    = dd_test$date
    )
    for (nm in names(recs)) {
        wflw <- dd_fit(recs[[nm]])
        expect_equal(dd_dates(wflw), dates[[nm]], info = nm)
        cal <- suppressWarnings(fc_calibrate(fc_table(wflw), dd_test))$.calibration_data[[1]]
        expect_equal(cal$date, dates[[nm]], info = nm)
        expect_equal(cal$.actual, dd_test$value, info = nm)
    }

    # Rows that the recipe drops
    wflw <- dd_fit(
        dd_rec %>%
            recipes::step_mutate(t = as.numeric(date), due = date + 30) %>%
            recipes::step_filter(t != !!as.numeric(dd_test$date[3]), skip = FALSE) %>%
            recipes::step_rm(date)
    )
    expect_equal(fc_forecast(fc_table(wflw), new_data = dd_test)$.index, dd_test$date[-3] + 30)

    # The same with a formula
    wflw <- workflows::workflow() %>%
        workflows::add_formula(value ~ lubridate::floor_date(date, "month")) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        parsnip::fit(dd_train)
    expect_equal(dd_dates(wflw), dd_test$date)
})

test_that("a model that forecasts by position compares its own dates", {

    wflw <- dd_fit(
        dd_rec %>% recipes::step_mutate(due = date + 30) %>% recipes::step_rm(date),
        arima_reg(non_seasonal_differences = 1) %>% parsnip::set_engine("arima")
    )
    # The model was trained on `due`, up to 30 days after the last date
    expect_no_warning(fcast <- fc_forecast(fc_table(wflw), new_data = dd_test), class = "fc_forecast_dates")
    expect_equal(fcast$.index, dd_test$date + 30)
    expect_warning(
        fc_forecast(fc_table(wflw), new_data = dd_test[20:1, ]),
        class = "fc_forecast_dates"
    )
})

test_that("a date that a recipe creates is used when the data has none", {

    months <- seq(as.Date("2015-01-01"), by = "month", length.out = 60)
    tbl    <- tibble::tibble(month = format(months, "%Y-%m"), year = lubridate::year(months),
                             mon = lubridate::month(months), value = 10 * (1:60))
    recs <- list(
        text    = recipes::recipe(value ~ month, tbl[1:48, ]) %>%
            recipes::step_mutate(date = as.Date(paste0(month, "-01"))) %>%
            recipes::step_rm(month),
        columns = recipes::recipe(value ~ year + mon, tbl[1:48, ]) %>%
            recipes::step_mutate(date = lubridate::make_date(year, mon)) %>%
            recipes::step_rm(year, mon)
    )
    specs <- list(
        parsnip::linear_reg() %>% parsnip::set_engine("lm"),
        arima_reg(non_seasonal_differences = 1) %>% parsnip::set_engine("arima")
    )
    new_data <- dplyr::select(tbl[49:60, ], -value)
    for (nm in names(recs)) for (spec in specs) {
        wflw <- suppressMessages(
            workflows::workflow() %>%
                workflows::add_recipe(recs[[nm]]) %>%
                workflows::add_model(spec) %>%
                parsnip::fit(tbl[1:48, ])
        )
        fcast <- fc_forecast(fc_table(wflw), new_data = new_data)
        expect_equal(fcast$.index, months[49:60], info = nm)
        expect_equal(fcast$.value, predict(wflw, new_data)$.pred, info = nm)
    }
})
