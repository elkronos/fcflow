# Without `date_var`, one warning per call tells that the date of the rows is a guess. Runs
# where the date is right must not give it.

library(recipes)

set.seed(1)
dg_data <- tibble::tibble(
    loaded = as.Date("2023-01-01") + sample(300, 80),
    date   = as.Date("2020-01-15") + 0:79,
    value  = 10 * (1:80) + rnorm(80),
    text   = format(date)
)
dg_lm <- parsnip::linear_reg() %>% parsnip::set_engine("lm")

# A fitted workflow: `steps` changes a recipe for the first 50 rows
dg_fit <- function(formula, steps = identity, data = dg_data, spec = dg_lm) {
    train <- data[1:50, ]
    workflows::workflow() %>%
        workflows::add_recipe(steps(recipe(formula, train))) %>%
        workflows::add_model(spec) %>%
        parsnip::fit(train)
}

# The warnings about the date column that `expr` gives
guesses <- function(expr) {
    found <- character()
    suppressMessages(withCallingHandlers(expr, warning = function(w) {
        if (inherits(w, "fc_date_column_guessed")) found <<- c(found, conditionMessage(w))
        invokeRestart("muffleWarning")
    }))
    found
}

expect_silent_date <- function(fit, data = dg_data, id = NULL) {
    tbl <- fc_table(fit)
    expect_length(guesses(fc_calibrate(tbl, data[51:60, ], id = id)), 0)
    expect_length(guesses(fc_calibrate(tbl, data[1:50, ], id = id)), 0)
    expect_length(guesses(fc_forecast(tbl, new_data = data[51:60, ], actual_data = data)), 0)
    expect_length(guesses(fc_forecast(tbl, new_data = data[51:52, ])), 0)
}

due <- function(rec) rec %>% step_mutate(trend = as.numeric(date), due = date + 30) %>% step_rm(date)

test_that("a date that the recipe makes gives one warning with the models and columns", {
    fit <- dg_fit(value ~ date, due)
    tbl <- fc_table(fit, dg_fit(value ~ date), fit)
    for (msg in list(
        guesses(cal <- fc_calibrate(tbl, dg_data[51:60, ])),
        guesses(fc_forecast(tbl, new_data = dg_data[51:60, ], actual_data = dg_data)),
        guesses(fc_forecast(cal, h = 3)),
        guesses(fc_calibrate(tbl, rsample::rolling_origin(dg_data[1:60, ], initial = 30, assess = 5, skip = 9)))
    )) {
        expect_length(msg, 1)
        expect_match(msg, "Models 1, 3: ")
        expect_match(msg, "`due`")
        expect_match(msg, "date_var = \"date\"", fixed = TRUE)
    }

    # The derived date first, and `date` with an ID role
    id_role <- function(rec) {
        rec %>% step_mutate(due = date + 30, role = "predictor") %>% update_role(date, new_role = "ID")
    }
    expect_length(guesses(fc_calibrate(fc_table(dg_fit(value ~ date, id_role)), dg_data[51:60, ])), 1)
})

test_that("an irregular date gives a warning when another date is regular", {
    for (steps in list(
        function(rec) step_mutate(rec, date = as.numeric(date)),
        function(rec) step_rename(rec, ds = date),
        function(rec) step_rm(rec, date)
    )) {
        tbl <- fc_table(dg_fit(value ~ loaded + date, steps))
        msg <- guesses(fc_calibrate(tbl, dg_data[51:60, ]))
        expect_length(msg, 1)
        expect_match(msg, "`loaded`, which has no regular time step", fixed = TRUE)
        expect_length(guesses(fc_forecast(tbl, new_data = dg_data[51:52, ])), 1)
    }
})

test_that("`date_var` settles the choice, for either column", {
    for (name in c("date", "due")) {
        tbl <- fc_table(dg_fit(value ~ date, due), date_var = name)
        expect_length(guesses(cal <- fc_calibrate(tbl, dg_data[51:60, ])), 0)
        expect_length(guesses(fc_forecast(cal, new_data = dg_data[51:60, ], actual_data = dg_data)), 0)
        expect_length(guesses(fc_forecast(cal, h = 3)), 0)
    }
    tbl <- fc_table(dg_fit(value ~ loaded + date, function(rec) step_rm(rec, date)), date_var = "loaded")
    expect_length(guesses(fc_calibrate(tbl, dg_data[51:60, ])), 0)
})

test_that("a nested fit gives one warning for all series", {
    nested <- dplyr::bind_rows(a = dg_data, b = dg_data, .id = "id") %>%
        dplyr::select(id, date, value) %>%
        extend_timeseries(id, date, .length_future = 5) %>%
        nest_timeseries(id, .length_future = 5) %>%
        split_nested_timeseries(.length_test = 8)
    wflw <- workflows::workflow() %>%
        workflows::add_recipe(due(recipe(value ~ date, nested$.actual_data[[1]]))) %>%
        workflows::add_model(dg_lm)
    control <- control_nested_fit(verbose = FALSE)
    msg <- guesses(fc_nested_fit(nested, wflw, control = control))
    expect_length(msg, 1)
    expect_match(msg, "Ids: 2")
    expect_length(guesses(fc_nested_fit(nested, wflw, control = control, date_var = "date")), 0)
})

test_that("recipes that keep the date of the rows give no warning", {
    month <- function(x) lubridate::floor_date(x, "month")
    expect_silent_date(dg_fit(value ~ date))
    expect_silent_date(dg_fit(value ~ date, function(rec) step_mutate(rec, date = month(date))))
    expect_silent_date(dg_fit(value ~ date, function(rec) step_mutate(rec, date = date + 7)))
    expect_silent_date(dg_fit(value ~ date, function(rec) step_rename(rec, ds = date)))
    expect_silent_date(dg_fit(value ~ date, function(rec) rec %>% step_mutate(ds = date) %>% step_rm(date)))
    expect_silent_date(dg_fit(value ~ date, function(rec) rec %>% step_mutate(due = date + 30)))
    expect_silent_date(dg_fit(value ~ date, function(rec) {
        rec %>% timetk::step_timeseries_signature(date) %>% step_rm(date) %>% step_zv(all_predictors()) %>%
            step_dummy(all_nominal_predictors())
    }))

    # An unrelated date that is not used
    expect_silent_date(dg_fit(value ~ date + loaded, function(rec) update_role(rec, loaded, new_role = "ID")))
    expect_silent_date(dg_fit(value ~ date + loaded, function(rec) step_rm(rec, loaded)))
})

test_that("a date built from text gives no warning when it is the date of the actual rows", {
    # The recipe replaces `date` by the same date, read from text
    from_text <- function(rec) rec %>% step_rm(date) %>% step_mutate(day = as.Date(text)) %>% step_rm(text)
    expect_silent_date(dg_fit(value ~ date + text, from_text))
})

test_that("the same date in another class or time zone gives no warning", {
    day  <- as.POSIXct("2020-01-15", tz = "UTC") + 86400 * 0:79
    hour <- as.POSIXct("2020-01-15", tz = "America/New_York") + 3600 * 0:79
    to_date <- function(rec) rec %>% step_mutate(day = as.Date(date)) %>% step_rm(date)
    to_zone <- function(rec) {
        rec %>% step_mutate(local = lubridate::with_tz(date, "Asia/Tokyo")) %>% step_rm(date)
    }
    dat <- dplyr::mutate(dg_data, date = day)
    expect_silent_date(dg_fit(value ~ date, to_date, dat), dat)
    dat <- dplyr::mutate(dg_data, date = hour)
    expect_silent_date(dg_fit(value ~ date, to_zone, dat), dat)
    expect_silent_date(dg_fit(value ~ date, data = dat), dat)
    # The day of an hour is another date
    expect_length(guesses(fc_calibrate(fc_table(dg_fit(value ~ date, to_date, dat)), dat[51:60, ])), 1)
})

test_that("ordinary series and panels give no warning", {
    set.seed(3)
    days      <- as.Date("2020-01-01") + 0:200
    business  <- days[lubridate::wday(days) %in% 2:6][1:80]
    irregular <- as.Date("2020-01-01") + cumsum(sample(1:40, 80, TRUE))
    months    <- seq(as.Date("2010-01-31") + 1, by = "month", length.out = 80)
    for (dates in list(business, irregular, months)) {
        dat <- dplyr::mutate(dg_data, date = dates)
        expect_silent_date(dg_fit(value ~ date, data = dat), dat)
        # A second date that is irregular as well, or made from the first one
        dat$other <- dates + 2
        expect_silent_date(dg_fit(value ~ date + other, data = dat), dat)
        dat$other <- lubridate::floor_date(dates, "month")
        expect_silent_date(dg_fit(value ~ date + other, data = dat), dat)
    }

    panel <- tibble::tibble(
        id = rep(c("a", "b"), 40), date = rep(irregular[1:40], each = 2), value = 1:80 + rnorm(80)
    )
    expect_silent_date(dg_fit(value ~ date + id, data = panel), panel, id = "id")
    panel$date <- rep(as.Date("2020-01-01") + 0:39, each = 2)
    expect_silent_date(dg_fit(value ~ date + id, data = panel), panel, id = "id")
})

test_that("an irregular date that is used gives no warning for a second, regular date", {
    set.seed(4)
    irregular <- as.Date("2020-01-01") + cumsum(sample(1:9, 80, TRUE))
    dat       <- dplyr::mutate(dg_data, date = irregular, loaded = as.Date("2023-01-01") + 0:79)
    id_role   <- function(rec) update_role(rec, loaded, new_role = "ID")
    removed   <- function(rec) step_rm(rec, loaded)
    newest    <- function(data) dplyr::arrange(data, dplyr::desc(date))
    for (steps in list(identity, id_role, removed)) {
        expect_silent_date(dg_fit(value ~ date + loaded, steps, dat), dat)
        fit <- dg_fit(value ~ date + loaded, steps, newest(dat))
        expect_length(guesses(fc_calibrate(fc_table(fit), newest(dat)[51:60, ])), 0)
    }

    # The same dates in all series, with one launch date for each series
    days  <- as.Date("2020-01-01") + 0:300
    days  <- days[lubridate::wday(days) %in% c(2, 4, 6)]
    panel <- function(n_series, n_dates) {
        tidyr::expand_grid(series = seq_len(n_series), date = days[seq_len(n_dates)]) %>%
            dplyr::mutate(
                store  = factor(paste0("s", series)),
                launch = seq(as.Date("2015-01-01"), by = "month", length.out = n_series)[series],
                value  = series + seq_along(date) + rnorm(dplyr::n())
            ) %>%
            dplyr::select(-series)
    }
    launch_id <- function(rec) update_role(rec, launch, new_role = "ID")
    launch_rm <- function(rec) step_rm(rec, launch)
    for (dat in list(panel(6, 60), panel(30, 4))) {
        for (dat in list(dat, dplyr::arrange(dat, date), dplyr::arrange(dat, launch, dplyr::desc(date)))) {
            for (steps in list(identity, launch_id, launch_rm)) {
                fit <- workflows::workflow() %>%
                    workflows::add_recipe(steps(recipe(value ~ ., dat))) %>%
                    workflows::add_model(dg_lm) %>%
                    parsnip::fit(dat)
                expect_length(guesses(fc_calibrate(fc_table(fit), dat, id = "store")), 0)
                expect_length(guesses(suppressWarnings(fc_forecast(fc_table(fit), new_data = dat, actual_data = dat))), 0)
            }
        }
    }
})

test_that("a launch date that is used gives a warning when the recipe removes the real date", {
    panel <- tidyr::expand_grid(store = c("a", "b", "c", "d", "e"), date = as.Date("2020-01-01") + 0:29) %>%
        dplyr::mutate(
            launch = as.Date("2019-01-01") + c(0, 31, 200, 210, 340)[match(store, unique(store))],
            value  = seq_along(date) + rnorm(150)
        )
    for (dat in list(panel, dplyr::arrange(panel, date), dplyr::filter(panel, store == "a"))) {
        fit <- workflows::workflow() %>%
            workflows::add_recipe(recipe(value ~ date + launch + store, dat) %>%
                step_mutate(trend = as.numeric(date)) %>% step_rm(date, store)) %>%
            workflows::add_model(dg_lm) %>%
            parsnip::fit(dat)
        msg <- guesses(fc_calibrate(fc_table(fit), dat))
        expect_length(msg, 1)
        expect_match(msg, "`launch`, which has no regular time step", fixed = TRUE)
    }
})
