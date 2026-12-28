# The first date column after the recipe is the date of the forecast and calibration
# rows, also when the recipe builds it or gives a date with an ID role another name

cd_date   <- as.Date("2020-01-15") + 0:59
cd_loaded <- as.Date("2023-06-01") + 2 * (1:60)
cd_lm     <- parsnip::linear_reg() %>% parsnip::set_engine("lm")
cd_snaive <- naive_reg(seasonal_period = 7) %>% parsnip::set_engine("snaive")

cd_fit <- function(rec, data, spec = cd_lm) {
    suppressWarnings(suppressMessages(
        workflows::workflow() %>%
            workflows::add_recipe(rec) %>%
            workflows::add_model(spec) %>%
            parsnip::fit(data)
    ))
}
# Forecast, calibration, in-sample calibration and forecast after a refit
cd_expect_dates <- function(rec, tbl, dates, info, spec = cd_lm) {
    train <- tbl[1:40, ]
    test  <- tbl[41:60, ]
    quiet <- function(x) suppressWarnings(suppressMessages(x))
    tbl_1 <- fc_table(cd_fit(rec, train, spec))
    expect_equal(quiet(fc_forecast(tbl_1, new_data = test))$.index, dates[41:60], info = info)
    calib <- quiet(fc_calibrate(tbl_1, test))$.calibration_data[[1]]
    expect_equal(calib[[1]], dates[41:60], info = info)
    expect_equal(calib$.actual, test$value, info = info)
    calib <- quiet(fc_calibrate(tbl_1, train))$.calibration_data[[1]]
    expect_equal(calib[[1]], dates[1:40], info = info)
    expect_equal(calib$.actual, train$value, info = info)
    refit <- quiet(fc_refit(tbl_1, tbl[1:50, ]))
    expect_equal(quiet(fc_forecast(refit, new_data = tbl[51:60, ]))$.index, dates[51:60], info = info)
}

test_that("a date that a recipe builds from text or numbers is the date of the rows", {

    tbl <- tibble::tibble(
        txt = format(cd_date), loaded = cd_loaded, year = lubridate::year(cd_date),
        month = lubridate::month(cd_date), day = lubridate::mday(cd_date), value = 10 * (1:60)
    )
    train <- tbl[1:40, ]
    text  <- function(rec) rec %>% recipes::step_mutate(date = as.Date(txt)) %>% recipes::step_rm(txt)
    recs  <- list(
        text    = text(recipes::recipe(value ~ txt, train)),
        columns = recipes::recipe(value ~ year + month + day, train) %>%
            recipes::step_mutate(date = lubridate::make_date(year, month, day)) %>%
            recipes::step_rm(year, month, day),
        id_role = recipes::recipe(value ~ txt + loaded, train) %>%
            recipes::update_role(loaded, new_role = "ID") %>%
            text()
    )
    for (nm in names(recs)) for (spec in list(cd_lm, cd_snaive)) {
        cd_expect_dates(recs[[nm]], tbl, cd_date, nm, spec)
    }
})

test_that("a date-time that a recipe builds from a day and an hour is the date of the rows", {

    tbl <- tibble::tibble(day = rep(cd_date[1:5], each = 12), hour = rep(2 * (0:11), 5), value = 10 * (1:60))
    rec <- recipes::recipe(value ~ day + hour, tbl[1:40, ]) %>%
        recipes::step_mutate(time = as.POSIXct(day, tz = "UTC") + hour * 3600) %>%
        recipes::step_rm(day, hour)
    times <- as.POSIXct("2020-01-15", tz = "UTC") + 7200 * (0:59)
    for (spec in list(cd_lm, cd_snaive)) cd_expect_dates(rec, tbl, times, "day and hour", spec)
})

test_that("a grouped model finds its training rows by a date that the recipe builds", {

    tbl <- tidyr::expand_grid(id = c("a", "b"), n = 1:60) %>%
        dplyr::mutate(txt = format(cd_date[n]), day = cd_date[(n - 1) %/% 12 + 1], hour = 2 * ((n - 1) %% 12),
                      loaded = as.Date("2023-06-01"), value = n * ifelse(id == "a", 1, 100))
    train <- dplyr::filter(tbl, n <= 40)
    test  <- dplyr::filter(tbl, n > 30)
    recs  <- list(
        # All rows were loaded on one day
        text = recipes::recipe(value ~ txt + id, train) %>%
            recipes::step_mutate(date = as.Date(txt)) %>%
            recipes::step_rm(txt),
        # The first new rows are on the last training day
        hour = recipes::recipe(value ~ day + hour + id, train) %>%
            recipes::step_mutate(time = as.POSIXct(day, tz = "UTC") + hour * 3600) %>%
            recipes::step_rm(day, hour)
    )
    dates <- list(text = cd_date[test$n], hour = as.POSIXct("2020-01-15", tz = "UTC") + 7200 * (test$n - 1))
    for (nm in names(recs)) {
        spec  <- naive_reg(id = "id", seasonal_period = 7) %>% parsnip::set_engine("snaive")
        calib <- suppressWarnings(fc_calibrate(fc_table(cd_fit(recs[[nm]], train, spec)), test, id = "id"))
        calib <- calib$.calibration_data[[1]]
        expect_equal(calib[[1]], dates[[nm]], info = nm)
        expect_equal(calib$.actual, test$value, info = nm)
        # The last value of the same position in the season: within the training data
        # one season before, and later the last one of the training data
        before <- ifelse(test$n <= 40, test$n - 7, 40 - (47 - test$n) %% 7)
        expect_equal(calib$.prediction, before * ifelse(test$id == "a", 1, 100), info = nm)
    }
})

test_that("a grouped model calibrates new rows of a series that it does not know", {

    # The recipe gives an unknown id the value NA
    tbl <- tidyr::expand_grid(n = 1:60, id = c("a", "b", "c")) %>%
        dplyr::mutate(time = as.POSIXct(cd_date[n], tz = "UTC"), txt = format(cd_date[n]), loaded = cd_loaded[n],
                      value = n * unname(c(a = 1, b = 10, c = 100)[id]))
    build <- list(
        converted = function(data) recipes::recipe(value ~ time + id, data) %>%
            recipes::step_mutate(time = as.Date(time)),
        text      = function(data) recipes::recipe(value ~ txt + loaded + id, data) %>%
            recipes::update_role(loaded, new_role = "ID") %>%
            recipes::step_mutate(date = as.Date(txt)) %>%
            recipes::step_rm(txt)
    )
    specs <- list(
        naive  = naive_reg(id = "id") %>% parsnip::set_engine("naive"),
        snaive = naive_reg(id = "id", seasonal_period = 7) %>% parsnip::set_engine("snaive"),
        window = window_reg(id = "id", window_size = 7) %>%
            parsnip::set_engine("window_function", window_function = ~ mean(.x))
    )
    last <- list(naive = function(n) 40, snaive = function(n) 40 - (47 - n) %% 7, window = function(n) 37)
    # The third series is not in the training data, or its id is missing in both
    for (missing in c(FALSE, TRUE)) for (rec in names(build)) for (spec in names(specs)) {
        info  <- paste(rec, spec, missing)
        data  <- if (missing) dplyr::mutate(tbl, id = dplyr::na_if(id, "c")) else tbl
        train <- dplyr::filter(data, n <= 40, missing | id != "c")
        test  <- dplyr::filter(data, n > 40)
        tbl_1 <- fc_table(cd_fit(build[[rec]](train), train, specs[[spec]]))
        calib <- suppressWarnings(suppressMessages(fc_calibrate(tbl_1, test, id = "id")))$.calibration_data[[1]]
        expect_equal(as.Date(calib[[1]]), cd_date[test$n], info = info)
        expect_equal(calib$.actual, test$value, info = info)
        known <- which(test$id %in% c("a", "b"))
        expect_equal(
            calib$.prediction[known],
            (last[[spec]](test$n) * ifelse(test$id == "a", 1, 10))[known],
            info = info
        )
    }
})

test_that("rows that a recipe adds have their dates when it renames a date with an ID role", {

    tbl <- tibble::tibble(date = cd_date, value = 10 * (1:60))
    rec <- recipes::recipe(value ~ date, tbl[1:40, ]) %>%
        timetk::step_ts_pad(date, by = "day", skip = FALSE) %>%
        recipes::step_mutate(t = as.numeric(date)) %>%
        recipes::update_role(date, new_role = "ID")
    recs <- list(
        renamed   = rec %>% recipes::step_rename(ds = date),
        converted = rec %>% recipes::step_mutate(ds = as.POSIXct(format(date), tz = "UTC"))
    )
    for (nm in names(recs)) {
        fcast <- suppressWarnings(fc_forecast(
            fc_table(cd_fit(recs[[nm]], tbl[1:40, ])), new_data = tbl[41:60, "date"][-c(3, 9), ]
        ))
        expect_equal(as.Date(fcast$.index), cd_date[41:60], info = nm)
        expect_equal(fcast$.value, tbl$value[41:60], info = nm)
    }
})

test_that("a renamed date with an ID role is the date of the rows next to an earlier date column", {

    tbl  <- tibble::tibble(loaded = cd_loaded, date = cd_date, value = 10 * (1:60))
    both <- recipes::recipe(value ~ loaded + date, tbl[1:40, ]) %>%
        recipes::update_role(loaded, date, new_role = "ID")
    one  <- recipes::recipe(value ~ date, tbl[1:40, ]) %>% recipes::update_role(date, new_role = "ID")
    recs <- list(both = both, one = one)
    for (nm in names(recs)) {
        rec <- recs[[nm]] %>% recipes::step_mutate(t = as.numeric(date))
        cd_expect_dates(rec %>% recipes::step_rename(ds = date), tbl, cd_date, nm)
        times <- as.POSIXct(format(cd_date), tz = "UTC")
        cd_expect_dates(rec %>% recipes::step_mutate(ds = as.POSIXct(format(date), tz = "UTC")), tbl, times, nm)
    }
})
