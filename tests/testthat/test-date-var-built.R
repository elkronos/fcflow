# `date_var` can name a date that the recipe builds from text. An unrelated date column, or
# none at all, must not decide which rows are training rows.

library(recipes)

set.seed(1)
db_one <- tibble::tibble(
    loaded = as.Date("2023-01-01") + sample(300, 60),
    text   = format(as.Date("2020-01-15") + 0:59),
    value  = 10 * (1:60) + rnorm(60)
)
db_panel <- dplyr::bind_rows(a = db_one, b = dplyr::mutate(db_one, value = 2 * value), .id = "id")
db_row   <- rep(1:60, 2)

# The recipe gets the columns `vars`, and `day` holds the dates of `text`
db_fit <- function(data, spec, vars, day = as.Date) {
    rec <- recipe(data[c("value", vars)], roles = c("outcome", rep("predictor", length(vars))), vars = c("value", vars)) %>%
        step_mutate(day = (!!day)(text)) %>%
        step_rm(dplyr::any_of(c("text", "loaded")))
    suppressMessages(
        workflows::workflow() %>% workflows::add_recipe(rec) %>% workflows::add_model(spec) %>% parsnip::fit(data)
    )
}
# The same model of plain dates, which shows what to expect
db_plain <- function(data, spec, vars, day = as.Date) {
    data <- dplyr::mutate(data, day = day(text))
    list(
        fit  = suppressMessages(
            workflows::workflow() %>%
                workflows::add_recipe(recipe(data[c("value", vars, "day")]) %>%
                    update_role(value, new_role = "outcome") %>%
                    update_role(dplyr::all_of(c(vars, "day")), new_role = "predictor")) %>%
                workflows::add_model(spec) %>% parsnip::fit(data)
        ),
        data = data
    )
}
cal_data <- function(cal) as.data.frame(lapply(cal$.calibration_data[[1]], identity))

db_arima <- arima_reg(non_seasonal_differences = 1) %>% parsnip::set_engine("arima")
db_groups <- list(
    naive_reg(id = "id") %>% parsnip::set_engine("naive"),
    naive_reg(id = "id", seasonal_period = 7) %>% parsnip::set_engine("snaive"),
    window_reg(id = "id", window_size = 4) %>% parsnip::set_engine("window_function", window_function = mean)
)

test_that("a single series is calibrated like one with plain dates", {
    plain <- db_plain(db_one[1:50, ], db_arima, character())
    for (columns in list(names(db_one), c("text", "value"))) {
        for (vars in list("text", intersect(c("text", "loaded"), columns))) {
            dat <- db_one[columns]
            tbl <- fc_table(db_fit(dat[1:50, ], db_arima, vars), date_var = "day")
            # Training rows (also the last one alone), later rows, and rows out of order
            for (rows in list(41:50, 50, c(45, 41, 50), 51:60)) {
                expect_no_warning(cal <- fc_calibrate(tbl, dat[rows, ]))
                old <- fc_calibrate(fc_table(plain$fit), dplyr::mutate(dat[rows, ], day = as.Date(text)), date_var = "day")
                expect_identical(cal$.type, if (max(rows) > 50) "Test" else "Fitted")
                expect_equal(cal_data(cal), cal_data(old))
            }
        }
    }
})

test_that("grouped baselines are calibrated like those with plain dates", {
    train <- db_panel[db_row <= 50, ]
    for (spec in db_groups) {
        plain <- db_plain(train, spec, "id")
        for (columns in list(names(db_panel), c("id", "text", "value"))) {
            for (vars in list(c("text", "id"), intersect(c("text", "id", "loaded"), columns))) {
                tbl <- fc_table(db_fit(train[columns], spec, vars), date_var = "day")
                for (rows in list(41:50, 50, 51:60, 46:55)) {
                    new <- db_panel[db_row %in% rows, columns]
                    cal <- suppressMessages(fc_calibrate(tbl, new, id = "id"))
                    old <- suppressMessages(fc_calibrate(
                        fc_table(plain$fit), dplyr::mutate(new, day = as.Date(text)), id = "id", date_var = "day"
                    ))
                    expect_identical(cal$.type, old$.type)
                    expect_equal(cal_data(cal), cal_data(old))
                }
            }
        }
    }
})

test_that("rows after the training data are no training rows when the built dates repeat", {
    month <- function(x) lubridate::floor_date(as.Date(x), "month")
    train <- db_panel[db_row <= 50, ]
    # The training data ends within a month (March 4)
    for (columns in list(names(db_panel), c("id", "text", "value"))) {
        tbl <- fc_table(db_fit(train[columns], db_groups[[1]], c("text", "id"), month), date_var = "day")
        cal <- suppressWarnings(fc_calibrate(tbl, db_panel[db_row %in% 51:60, columns], id = "id"))
        expect_identical(cal$.type, "Test")
        expect_equal(unique(cal$.calibration_data[[1]]$.prediction), train$value[c(50, 100)])
    }
})

test_that("a refit and resamples work with a date that the recipe builds", {
    dat <- db_panel[c("id", "text", "value")]
    tbl <- fc_table(db_fit(dat[db_row <= 40, ], db_groups[[1]], c("text", "id")), date_var = "day")
    ref <- suppressMessages(fc_refit(tbl, dat[db_row <= 50, ]))
    cal <- suppressWarnings(fc_calibrate(ref, dat[db_row %in% 45:50, ], id = "id"))
    expect_identical(cal$.type, "Fitted")
    expect_equal(cal$.calibration_data[[1]]$.prediction, dat$value[db_row %in% 44:49])

    one <- db_one[c("text", "value")]
    rs  <- rsample::rolling_origin(one, initial = 40, assess = 5, skip = 4)
    cal <- suppressMessages(fc_calibrate(fc_table(db_fit(one[1:40, ], db_arima, "text"), date_var = "day"), rs))
    expect_identical(cal$.calibration_data[[1]]$day, as.Date(one$text[unlist(purrr::map(rs$splits, rsample::complement))]))
})

test_that("`h` stops with a clear message when no date column of the data can be extended", {
    dat <- db_one[c("text", "value")]
    cal <- fc_calibrate(fc_table(db_fit(dat[1:50, ], db_arima, "text"), date_var = "day"), dat[51:60, ])
    expect_error(fc_forecast(cal, h = 3), "cannot extend the dates")
})

test_that("a name given after resamples does not extend an earlier resample", {
    dat <- dplyr::mutate(db_one, date = as.Date(text))[1:44, c("date", "value")]
    rs  <- rsample::rolling_origin(dat, initial = 32, assess = 4, skip = 3)
    end <- max(rsample::assessment(rs$splits[[nrow(rs)]])$date)
    lm  <- parsnip::linear_reg() %>% parsnip::set_engine("lm")
    fit <- function(steps) {
        workflows::workflow() %>% workflows::add_recipe(steps(recipe(value ~ date, dat))) %>%
            workflows::add_model(lm) %>% parsnip::fit(dat)
    }
    # The resamples end in the same month
    month  <- function(rec) {
        rec %>% step_mutate(t = as.numeric(date), month = lubridate::floor_date(date, "month")) %>% step_rm(date)
    }
    in_place <- function(rec) step_mutate(rec, t = as.numeric(date), date = lubridate::floor_date(date, "month"))
    for (steps in list(month, in_place)) {
        cal <- suppressWarnings(fc_calibrate(fc_table(fit(steps)), rs))
        expect_error(fc_forecast(cal, h = 4, date_var = "date"), class = "fc_date_var_calibration")
        cal <- suppressWarnings(fc_calibrate(cal, rs, date_var = "date"))
        expect_identical(suppressWarnings(fc_forecast(cal, h = 4))$.index, end + 1:4)
    }
    # Here the last resample is known
    due <- function(rec) rec %>% step_mutate(t = as.numeric(date), due = date + 30) %>% step_rm(date)
    for (steps in list(due, identity)) {
        cal <- suppressWarnings(fc_calibrate(fc_table(fit(steps)), rs))
        expect_identical(suppressWarnings(fc_forecast(cal, h = 4, date_var = "date"))$.index, end + 1:4)
    }
})

test_that("a refit method of another package keeps the name", {
    fit <- parsnip::fit(parsnip::linear_reg() %>% parsnip::set_engine("lm"), value ~ loaded, db_one)
    class(fit) <- c("db_model", class(fit))
    registerS3method("fc_model_refit", "db_model", function(object, data, ..., control = NULL) {
        parsnip::fit(parsnip::linear_reg() %>% parsnip::set_engine("lm"), value ~ loaded, data)
    }, envir = asNamespace("fcflow"))
    ref <- suppressMessages(fc_refit(fc_table(fit, date_var = "loaded"), db_one))
    expect_identical(attr(ref$.model[[1]], "fc_date_var"), "loaded")
})
