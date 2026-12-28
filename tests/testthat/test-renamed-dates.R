# A date that a recipe renames is still the date of the row, also of rows that
# the recipe adds. So is a date that it changes or derives, when it comes first.

rd_tbl   <- tibble::tibble(date = as.Date("2020-01-15") + 0:59, value = 10 * (1:60))
rd_train <- rd_tbl[1:40, ]
rd_test  <- rd_tbl[41:60, ]
rd_rec   <- recipes::recipe(value ~ date, rd_train)
rd_pad   <- rd_rec %>% timetk::step_ts_pad(date, by = "day", skip = FALSE)

rd_fit <- function(rec, data = rd_train) {
    workflows::workflow() %>%
        workflows::add_recipe(rec) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        parsnip::fit(data)
}
rd_forecast <- function(rec, new_data) {
    suppressWarnings(fc_forecast(fc_table(rd_fit(rec)), new_data = new_data))
}

test_that("rows that a recipe adds have their dates when it renames the date", {

    recs <- list(
        same      = rd_pad,
        renamed   = rd_pad %>% recipes::step_rename(ds = date),
        twice     = rd_pad %>% recipes::step_rename(d1 = date) %>% recipes::step_rename(ds = d1),
        text      = rd_pad %>% recipes::step_rename(ds = "date"),
        by_name   = rd_pad %>% recipes::step_rename_at(date, fn = function(x) paste0(x, "_1")),
        copied    = rd_pad %>% recipes::step_mutate(ds = date, role = "predictor") %>% recipes::step_rm(date),
        helper    = rd_pad %>% recipes::step_mutate(tmp = as.Date(date), date = tmp) %>% recipes::step_rm(tmp),
        # Another date comes first
        two_dates = rd_pad %>%
            recipes::step_mutate(due = date + 30, .before = 1) %>%
            recipes::step_rename(ds = date)
    )
    for (nm in names(recs)) {
        fcast <- rd_forecast(recs[[nm]], rd_test[-3, ])
        expect_equal(fcast$.index, rd_test$date, info = nm)
        expect_equal(fcast$.value, rd_test$value, info = nm)
        expect_equal(rd_forecast(recs[[nm]], rd_test)$.index, rd_test$date, info = nm)
    }
})

test_that("a renamed date is found when the recipe adds rows and drops others", {

    tbl    <- dplyr::mutate(rd_tbl, x = sin(seq_len(60)))
    train  <- tbl[1:40, ]
    pad    <- recipes::recipe(value ~ date + x, train) %>% timetk::step_ts_pad(date, by = "day", skip = FALSE)
    lagged <- pad %>%
        recipes::step_impute_mean(x) %>%
        recipes::step_lag(x, lag = 1) %>%
        recipes::step_naomit(recipes::all_predictors(), skip = FALSE)
    week   <- pad %>%
        recipes::step_rm(x) %>%
        recipes::step_filter(!lubridate::wday(date) %in% c(1, 7), skip = FALSE)
    dates  <- rd_test$date
    cases  <- list(
        lagged  = list(lagged %>% recipes::step_rename(ds = date), dates[-1]),
        week    = list(week %>% recipes::step_rename(ds = date), dates[!lubridate::wday(dates) %in% c(1, 7)]),
        first   = list(
            rd_rec %>%
                recipes::step_rename(ds = date) %>%
                timetk::step_ts_pad(ds, by = "day", skip = FALSE) %>%
                recipes::step_filter(dplyr::row_number() > 1, skip = FALSE),
            dates[-1]
        ),
        sorted  = list(
            week %>%
                recipes::step_rename(ds = date) %>%
                recipes::step_arrange(dplyr::desc(ds), skip = FALSE),
            rev(dates[!lubridate::wday(dates) %in% c(1, 7)])
        ),
        # Which rows it draws is random
        drawn   = list(
            week %>% recipes::step_sample(size = 10, skip = FALSE) %>% recipes::step_rename(ds = date),
            NULL
        )
    )
    for (nm in names(cases)) {
        wflw  <- rd_fit(cases[[nm]][[1]], train)
        fcast <- suppressWarnings(fc_forecast(fc_table(wflw), new_data = tbl[41:60, ][-3, ]))
        if (nm == "drawn") expect_equal(nrow(fcast), 10) else expect_equal(fcast$.index, cases[[nm]][[2]], info = nm)
        expect_equal(fcast$.value, rd_tbl$value[match(fcast$.index, rd_tbl$date)], info = nm)
    }

    # A gap in the actual data. The added and the dropped row leave their number the same.
    fcast  <- suppressWarnings(fc_forecast(
        fc_table(rd_fit(cases$lagged[[1]], train)), new_data = tbl[41:60, ], actual_data = train[-10, ]
    ))
    actual <- fcast[fcast$.key == "actual", ]
    expect_equal(actual$.index, train$date[-1])
    expect_equal(actual$.value, replace(train$value, 10, NA)[-1])

    # Changed dates
    for (rec in list(lagged, week)) {
        rec <- rec %>% recipes::step_rename(ds = date) %>% recipes::step_mutate(ds = ds + 7)
        fcast <- suppressWarnings(fc_forecast(fc_table(rd_fit(rec, train)), new_data = tbl[41:60, ][-3, ]))
        expect_equal(fcast$.value, rd_tbl$value[match(fcast$.index - 7, rd_tbl$date)])
    }
})

test_that("a derived date that comes first is the date of the rows", {

    recs <- list(
        derived = rd_pad %>%
            recipes::step_mutate(due = date + 30, role = "predictor") %>%
            recipes::step_rm(date),
        changed = rd_pad %>%
            recipes::step_rename(ds = date) %>%
            recipes::step_mutate(ds = ds + 30),
        across  = rd_pad %>%
            recipes::step_rename(ds = date) %>%
            recipes::step_mutate(dplyr::across(ds, ~ .x + 30)),
        renamed = rd_pad %>%
            recipes::step_mutate(due = date + 30, role = "predictor") %>%
            recipes::step_rm(date) %>%
            recipes::step_rename(ds = due)
    )
    for (nm in names(recs)) {
        expect_equal(rd_forecast(recs[[nm]], rd_test[-3, ])$.index, rd_test$date + 30, info = nm)
        expect_equal(rd_forecast(recs[[nm]], rd_test)$.index, rd_test$date + 30, info = nm)
    }

    # Under the name of the date
    swapped <- rd_rec %>%
        recipes::step_mutate(due = date + 30, role = "predictor") %>%
        recipes::step_rename(date = due, before = date)
    fcast <- rd_forecast(swapped, rd_test)
    expect_equal(fcast$.index, rd_test$date)
    expect_equal(fcast$.value, rd_test$value)
})

test_that("actual rows that cannot be matched take their renamed date", {

    panel <- dplyr::bind_rows(
        dplyr::mutate(rd_tbl, id = "a"),
        dplyr::mutate(rd_tbl, id = "b", value = value + 1000)
    ) %>%
        dplyr::arrange(date, id)
    # The outcome of each series has its own scale and gives no row numbers
    rec <- recipes::recipe(value ~ date + id, panel) %>%
        recipes::step_mutate(value = value / ifelse(id == "a", 200, 1213)) %>%
        recipes::step_arrange(id, date, skip = FALSE) %>%
        recipes::step_rename(ds = date)
    new_data <- tibble::tibble(date = max(rd_tbl$date) + 1, id = c("a", "b"))
    fcast  <- suppressWarnings(fc_forecast(fc_table(rd_fit(rec, panel)), new_data = new_data, actual_data = panel))
    actual <- fcast[fcast$.key == "actual", ]
    expect_equal(actual$.index, rep(rd_tbl$date, 2))
    expect_equal(actual$.value, c(rd_tbl$value / 200, (rd_tbl$value + 1000) / 1213))
})

test_that("a renamed date stays the date of the row next to another date of the data", {

    tbl   <- dplyr::mutate(rd_tbl, launch = as.Date("2019-01-01") + rep(0:1, 30))
    train <- tbl[1:40, ]
    test  <- tbl[41:60, ]
    rec   <- recipes::recipe(value ~ date + launch, train)
    recs  <- list(
        renamed = rec %>% recipes::step_rename(ds = date),
        pronoun = rec %>% recipes::step_rename(ds = .data$date),
        chosen  = rec %>% recipes::step_rename(ds = dplyr::all_of("date")),
        by_name = rec %>% recipes::step_rename_at(date, fn = toupper),
        # Changed under its new name: the actual rows keep the dates of the data
        changed = rec %>% recipes::step_rename(ds = date) %>% recipes::step_mutate(ds = ds + 30),
        across  = rec %>% recipes::step_rename(ds = date) %>%
            recipes::step_mutate(dplyr::across(ds, ~ .x + 30)),
        where   = rec %>% recipes::step_mutate(t = as.numeric(date)) %>%
            recipes::step_rename(ds = date) %>%
            recipes::step_mutate(dplyr::across(dplyr::where(lubridate::is.Date), ~ lubridate::floor_date(.x, "week"))),
        # A helper column assigned to the date
        helper  = rec %>%
            recipes::step_mutate(tmp = as.Date(date), date = tmp) %>%
            recipes::step_rm(tmp),
        select  = rec %>%
            recipes::step_mutate(tmp = as.Date(date)) %>%
            recipes::step_select(value, date = tmp, launch),
        chg_at  = rec %>% recipes::step_rename(ds = date) %>% recipes::step_mutate_at(ds, fn = function(x) x + 30),
        second  = recipes::recipe(value ~ launch + date, train) %>%
            recipes::step_rm(launch) %>%
            recipes::step_rename(ds = date)
    )
    changes <- list(
        changed = function(date) date + 30,
        across  = function(date) date + 30,
        where   = function(date) lubridate::floor_date(date, "week"),
        chg_at  = function(date) date + 30
    )
    for (nm in names(recs)) {
        change <- changes[[nm]] %||% identity
        tbl_1  <- fc_table(rd_fit(recs[[nm]], train))
        fcast  <- suppressWarnings(fc_forecast(tbl_1, new_data = test, actual_data = train))
        expect_equal(fcast$.index, c(train$date, change(test$date)), info = nm)
        expect_equal(fcast$.value, tbl$value, info = nm)
        calib <- suppressWarnings(fc_calibrate(tbl_1, test))$.calibration_data[[1]]
        expect_equal(calib[["date"]], change(test$date), info = nm)
    }

    # Rows that the recipe adds
    padded <- rec %>%
        timetk::step_ts_pad(date, by = "day", skip = FALSE) %>%
        recipes::step_mutate(launch = as.Date("2019-01-01")) %>%
        recipes::step_rename(ds = date)
    fcast <- suppressWarnings(fc_forecast(fc_table(rd_fit(padded, train)), new_data = test[-3, ]))
    expect_equal(fcast$.index, test$date)
})

test_that("step_rename_at() can clean names that are not syntactic", {

    tbl <- dplyr::mutate(rd_tbl, `unit price` = sin(seq_len(60)))
    names(tbl)[1] <- "my date"
    for (fn in list(make.names, ~ gsub(" ", "_", .))) {
        rec   <- recipes::recipe(value ~ ., tbl[1:40, ]) %>%
            recipes::step_rename_at(recipes::all_predictors(), fn = fn)
        tbl_1 <- fc_table(rd_fit(rec, tbl[1:40, ]))
        fcast <- fc_forecast(tbl_1, new_data = tbl[41:60, ])
        expect_equal(fcast$.index, rd_test$date)
        expect_equal(fcast$.value, rd_test$value)
        calib <- fc_calibrate(tbl_1, tbl[41:60, ])$.calibration_data[[1]]
        expect_equal(calib[["my date"]], rd_test$date)
    }
})

test_that("a renamed date that across() changes in a panel is the date of the row", {

    panel <- dplyr::bind_rows(
        dplyr::mutate(rd_tbl, id = "a"),
        dplyr::mutate(rd_tbl, id = "b", value = value + 1000)
    ) %>%
        dplyr::arrange(date, id)
    train <- panel[1:80, ]
    test  <- panel[81:120, ]
    rec   <- recipes::recipe(value ~ date + id, train) %>%
        recipes::step_mutate(t = as.numeric(date)) %>%
        recipes::step_rename(ds = date)
    recs  <- list(
        month = rec %>% recipes::step_mutate(dplyr::across(ds, ~ lubridate::floor_date(.x, "month"))),
        shift = rec %>% recipes::step_mutate(dplyr::across(ds, ~ .x + 30)),
        # One series keeps its dates
        lead  = rec %>% recipes::step_mutate(ds = ds + ifelse(id == "a", 0, 10))
    )
    dates <- list(
        month = lubridate::floor_date(test$date, "month"),
        shift = test$date + 30,
        lead  = test$date + ifelse(test$id == "a", 0, 10)
    )
    for (nm in names(recs)) {
        tbl_1 <- fc_table(rd_fit(recs[[nm]], train))
        fcast <- suppressWarnings(fc_forecast(tbl_1, new_data = test))
        expect_equal(fcast$.index, dates[[nm]], info = nm)
        calib <- suppressWarnings(fc_calibrate(tbl_1, test, id = "id"))$.calibration_data[[1]]
        expect_equal(calib$date, dates[[nm]], info = nm)
    }
})
