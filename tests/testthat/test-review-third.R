# Problems found in a third full review. The expected values are computed by
# hand or by the engine packages.

quiet3 <- function(expr) suppressMessages(suppressWarnings(expr))

m750_r3 <- timetk::m4_monthly %>%
    dplyr::filter(id == "M750") %>%
    dplyr::select(date, value)

mae_r3 <- yardstick::metric_set(yardstick::mae)

# CALIBRATION ----

test_that("grouped baselines calibrate the right series when the recipe sorts or removes rows", {

    d <- tidyr::expand_grid(
        date = seq(as.Date("2020-01-01"), by = "month", length.out = 24), id = c("A", "B")
    ) %>%
        dplyr::mutate(value = ifelse(id == "A", 100, 1000) + rep(1:24, each = 2))
    # B ends three months earlier, so its first new rows have dates that A trained on
    train <- dplyr::filter(d, date < as.Date("2021-07-01"), !(id == "B" & date >= as.Date("2021-04-01")))
    test  <- dplyr::anti_join(d, train, by = c("id", "date"))

    specs <- list(
        naive_reg(id = "id") %>% parsnip::set_engine("naive"),
        naive_reg(id = "id", seasonal_period = 12) %>% parsnip::set_engine("snaive"),
        window_reg(id = "id", window_size = 3) %>%
            parsnip::set_engine("window_function", window_function = mean)
    )
    # Naive: A forecasts 118 for 119:124, B 1015 for 1016:1024
    expected <- list(c(3.5, 5), c(12, 12), c(4.5, 6))

    fit_with <- function(spec, rec) {
        quiet3(workflows::workflow() %>% workflows::add_recipe(rec) %>%
                   workflows::add_model(spec) %>% parsnip::fit(train))
    }
    rec <- recipes::recipe(value ~ date + id, train)
    for (i in seq_along(specs)) {
        sorted <- fit_with(specs[[i]], rec %>% recipes::step_arrange(id, date))
        acc <- quiet3(fc_table(sorted) %>% fc_calibrate(test, id = "id") %>%
                          fc_accuracy(acc_by_id = TRUE, metric_set = mae_r3))
        expect_equal(acc$mae[match(c("A", "B"), acc$id)], expected[[i]])
    }

    # In-sample rows as well: the actual values stay with their id
    sorted <- fit_with(specs[[1]], rec %>% recipes::step_arrange(id, date))
    cal    <- quiet3(fc_calibrate(fc_table(sorted), train, id = "id"))$.calibration_data[[1]]
    joined <- dplyr::left_join(cal, train, by = c("date", "id"))
    expect_equal(joined$.actual, joined$value)

    # Removed rows, with new data that overlaps the training data
    train$x <- 1
    d$x     <- replace(rep(1, 48), c(10, 45), NA)
    dropped <- fit_with(specs[[1]], recipes::recipe(value ~ date + id + x, train) %>%
                            recipes::step_naomit(x, skip = FALSE) %>% recipes::step_rm(x))
    expect_warning(
        cal <- suppressMessages(fc_calibrate(fc_table(dropped), d, id = "id")),
        "removed 2 of 48 rows"
    )
    joined <- dplyr::left_join(cal$.calibration_data[[1]], d, by = c("date", "id"))
    expect_equal(nrow(joined), 46)
    expect_equal(joined$.actual, joined$value)
})

test_that("ids stay with their rows when new_data has a column named .index", {
    d <- tibble::tibble(
        date = rep(seq(as.Date("2020-01-01"), by = "month", length.out = 12), each = 2),
        id = rep(c("A", "B"), 12), value = ifelse(id == "A", 1, 100)
    )
    fit <- workflows::workflow() %>%
        workflows::add_recipe(recipes::recipe(value ~ date + id, d) %>% recipes::step_arrange(id, date)) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        parsnip::fit(d)
    cal <- quiet3(fc_calibrate(fc_table(fit), dplyr::mutate(d, .index = 1), id = "id"))$.calibration_data[[1]]
    expect_equal(cal$.actual, ifelse(cal$id == "A", 1, 100))
})

test_that("ids match as text whether they are integer or double", {
    d <- tidyr::expand_grid(
        date = seq(as.Date("2020-01-01"), by = "month", length.out = 12), id = c(100000L, 100001L)
    ) %>% dplyr::mutate(value = as.numeric(date) + id)
    fit <- quiet3(naive_reg(id = "id") %>% parsnip::set_engine("naive") %>% parsnip::fit(value ~ date + id, d[1:18, ]))
    expect_no_warning(
        cal <- suppressMessages(fc_calibrate(fc_table(fit), dplyr::mutate(d[19:24, ], id = as.numeric(id)), id = "id"))
    )
    expect_false(anyNA(cal$.calibration_data[[1]]$.prediction))
})

# DATES ----

test_that("a model uses its own date column when the data has two", {
    d     <- dplyr::mutate(m750_r3, loaded = as.Date("2024-01-01"), .before = 1)
    train <- utils::head(d, -12)
    test  <- utils::tail(d, 12)
    fit   <- quiet3(naive_reg() %>% parsnip::set_engine("snaive") %>% parsnip::fit(value ~ date, train))
    wf    <- quiet3(workflows::workflow() %>% workflows::add_recipe(recipes::recipe(value ~ date, train)) %>%
                        workflows::add_model(naive_reg() %>% parsnip::set_engine("snaive")) %>% parsnip::fit(train))

    fc <- quiet3(fc_forecast(fc_table(fit, wf), test, actual_data = d))
    expect_equal(fc$.index[fc$.key == "actual"], d$date)
    expect_equal(fc$.index[fc$.key == "prediction"], rep(test$date, 2))

    in_sample <- quiet3(fc_calibrate(fc_table(fit), train))
    expect_equal(in_sample$.type, "Fitted")
    # `h` without a calibration extends the model's date column
    ahead <- quiet3(fc_forecast(fc_table(fit), h = 2, actual_data = d))
    expect_equal(ahead$.index[ahead$.key == "prediction"], as.Date(c("2015-07-01", "2015-08-01")))
})

test_that("future hours across a clock change are all there", {
    hours <- function(from, n) tibble::tibble(
        date = as.POSIXct(from, tz = "America/New_York") + 3600 * seq_len(n), value = as.numeric(seq_len(n))
    )
    for (start in c("2024-03-07 23:00", "2024-10-31 23:00")) {
        d   <- hours(start, 48)
        fit <- quiet3(naive_reg() %>% parsnip::set_engine("naive") %>% parsnip::fit(value ~ date, d))
        fc  <- quiet3(fc_forecast(fc_table(fit), h = 6, actual_data = d))
        idx <- fc$.index[fc$.key == "prediction"]
        expect_equal(as.numeric(idx), as.numeric(max(d$date)) + 3600 * 1:6)

        panel <- dplyr::bind_rows(a = d, b = utils::head(d, 47), .id = "id")
        ext   <- quiet3(extend_timeseries(panel, id, date, 6))
        expect_false(anyNA(ext$date))
        expect_true(all(tapply(as.numeric(ext$date), ext$id, function(x) all(diff(sort(x)) == 3600))))
    }
})

test_that("`h` works after a test set of one or two rows", {
    after <- function(d, n) {
        fit <- quiet3(naive_reg() %>% parsnip::set_engine("naive") %>% parsnip::fit(value ~ date, utils::head(d, -n)))
        fc  <- quiet3(fc_table(fit) %>% fc_calibrate(utils::tail(d, n)) %>% fc_forecast(h = 3))
        fc$.index
    }
    expect_equal(after(m750_r3, 1), as.Date(c("2015-07-01", "2015-08-01", "2015-09-01")))

    # The last two rows are a Friday and a Monday
    days <- tibble::tibble(date = as.Date("2020-01-06") + 0:77, value = 1:78) %>%
        dplyr::filter(!lubridate::wday(date) %in% c(1, 7))
    expect_equal(after(days, 2), max(days$date) + 1:3)

    fit <- parsnip::linear_reg() %>% parsnip::set_engine("lm") %>% parsnip::fit(value ~ date, m750_r3)
    expect_error(
        quiet3(fc_table(fit) %>% fc_calibrate(utils::tail(m750_r3, 1)) %>% fc_forecast(h = 3)),
        "one date"
    )
})

test_that("a year from any month is a whole year", {
    freq <- function(from, n, by, phrase) {
        idx <- if (by == "hour") as.POSIXct(from, tz = "UTC") + 3600 * (seq_len(n) - 1)
        else seq(as.Date(from), by = by, length.out = n)
        quiet3(parse_period_from_index(tibble::tibble(date = idx), phrase))
    }
    for (month in 1:12) {
        for (n in c(12, 18, 24)) expect_equal(freq(sprintf("2023-%02d-01", month), n, "month", "1 year"), 12)
        expect_equal(freq(sprintf("2023-%02d-01", month), 6, "month", "1 year"), 6)
    }
    expect_equal(freq("2023-07-01", 4, "quarter", "1 year"), 4)
    expect_equal(freq("2023-07-06", 7, "day", "1 week"), 7)
    expect_equal(freq("2023-07-01", 365, "day", "1 year"), 365)
    expect_equal(freq("2023-07-01 13:00", 24, "hour", "1 day"), 24)
    # Yearly data has no season
    expect_equal(freq("1950-01-01", 60, "year", "auto"), 1)
    expect_equal(freq("1950-01-01", 60, "year", "5 years"), 5)
})

# ENGINES ----

test_that("auto_adam keeps the season with fixed non-seasonal orders", {
    skip_if_quick()
    skip_if_not_installed("smooth")
    ap <- tibble::tibble(
        date = seq(as.Date("1949-01-01"), by = "month", length.out = 144), value = as.numeric(AirPassengers)
    )
    spec <- adam_reg(non_seasonal_ar = 1)
    fit  <- quiet3(spec %>% parsnip::set_engine("auto_adam") %>% parsnip::fit(value ~ date, ap[1:120, ]))
    ref  <- quiet3(smooth::adam(
        data.frame(y = ap$value[1:120]), "ZXZ", lags = c(1, 12),
        orders = list(ar = c(1, 0), i = c(0, 0), ma = c(0, 0), select = FALSE)
    ))
    expect_equal(max(fit$fit$models$model_1$lags), 12)
    expect_equal(
        quiet3(predict(fit, ap[121:144, ]))$.pred,
        as.numeric(greybox::forecast(ref, h = 24)$mean), tolerance = 1e-4
    )

    expect_warning(
        suppressMessages(adam_reg(non_seasonal_ar = 1, seasonal_ar = 0, seasonal_differences = 0,
                                  seasonal_ma = 0, select_order = TRUE) %>%
                             parsnip::set_engine("adam") %>% parsnip::fit(value ~ date, ap[1:120, ])),
        class = "fc_adam_season_dropped"
    )
    expect_error(
        quiet3(adam_reg() %>% parsnip::set_engine("adam", h = 12, holdout = TRUE) %>%
                   parsnip::fit(value ~ date, ap[1:60, ])),
        "holdout"
    )
})

test_that("smooth_es takes a regressor named y and names a damped trend", {
    skip_if_quick()
    skip_if_not_installed("smooth")
    set.seed(1)
    d <- utils::tail(m750_r3, 84) %>% dplyr::mutate(x = stats::rnorm(84), y = stats::rnorm(84))
    es <- exp_smoothing(error = "additive", trend = "additive", season = "additive") %>%
        parsnip::set_engine("smooth_es")
    named_y <- quiet3(parsnip::fit(es, value ~ date + x + y, d[1:72, ]))
    named_z <- quiet3(parsnip::fit(es, value ~ date + x + z, dplyr::rename(d[1:72, ], z = y)))
    expect_equal(
        quiet3(predict(named_y, d[73:84, ]))$.pred,
        quiet3(predict(named_z, dplyr::rename(d[73:84, ], z = y)))$.pred
    )

    damped <- quiet3(parsnip::fit(parsnip::set_args(es, damping = 0.8), value ~ date, d[1:72, ]))
    expect_match(damped$fit$desc, "AAdA")
    desc <- function(...) quiet3(parsnip::fit(parsnip::set_args(es, ...), value ~ date, d[1:72, ]))$fit$desc
    expect_equal(desc(damping = "damped"), "ETS(AAdA)")
    expect_equal(desc(damping = "none"), "ETS(AAA)")
    expect_equal(desc(damping = "damped", trend = "none"), "ETS(ANA)")
    expect_error(desc(damping = "junk"), "single number")
})

test_that("adam engines warn or not about a lost season, and leave out invalid distributions", {
    skip_if_quick()
    skip_if_not_installed("smooth")
    d   <- utils::tail(m750_r3, 72)
    run <- function(spec, engine = "auto_adam", data = d, ...) {
        quiet3(parsnip::fit(parsnip::set_engine(spec, engine, ...), value ~ date, data))$fit$models$model_1
    }

    # All orders 0: nothing is dropped
    zero <- adam_reg(
        ets_model = "AAA", select_order = TRUE, non_seasonal_ar = 0, non_seasonal_differences = 0,
        non_seasonal_ma = 0, seasonal_ar = 0, seasonal_differences = 0, seasonal_ma = 0
    )
    expect_no_warning(
        suppressMessages(parsnip::fit(parsnip::set_engine(zero, "adam"), value ~ date, d)),
        class = "fc_adam_season_dropped"
    )
    # smooth drops it as well when it looks for outliers
    outliers <- adam_reg(ets_model = "AAA", non_seasonal_ar = 1, outliers_treatment = "use")
    classes  <- character()
    withCallingHandlers(
        suppressMessages(parsnip::fit(parsnip::set_engine(outliers, "adam"), value ~ date, d)),
        warning = function(w) { classes <<- c(classes, class(w)); rlang::cnd_muffle(w) }
    )
    expect_true("fc_adam_season_dropped" %in% classes)

    expect_match(run(adam_reg(ets_model = "AAA"), orders = c(1, 0, 0))$model, "ETS(AAA)", fixed = TRUE)
    expect_match(run(adam_reg(ets_model = "AAA", non_seasonal_ar = 1), lags = 12)$model, "ETS(AAA)", fixed = TRUE)

    # The gamma distribution needs positive values
    zeros <- dplyr::mutate(d, value = value - min(value))
    spec  <- adam_reg(non_seasonal_ar = 1, ets_model = "ANN", distribution = c("dgamma", "dnorm"))
    expect_equal(run(spec, data = zeros)$distribution, "dnorm")

    # A misspelled distribution is named
    expect_warning(
        suppressMessages(parsnip::fit(
            parsnip::set_engine(adam_reg(ets_model = "ANN", non_seasonal_ar = 1), "auto_adam", distribution = c("dnorm", "dtypo")),
            value ~ date, d
        )),
        "dtypo", class = "fc_adam_distribution_failed"
    )

    # adam() stops for this one, auto.adam() fits it without a season
    set.seed(5)
    counts <- dplyr::mutate(d, value = stats::rpois(72, 1) * (5 + stats::runif(72)))
    general <- adam_reg(non_seasonal_ar = 1, probability_model = "general")
    expect_no_error(run(general, data = counts))
})

test_that("half-yearly and 4-monthly data have a season, yearly data has none", {
    auto <- function(by, n) {
        d <- tibble::tibble(date = seq(as.Date("1950-01-01"), by = by, length.out = n), value = 1)
        quiet3(parse_period_from_index(d, "auto"))
    }
    expect_equal(auto("6 months", 30), 2)
    expect_equal(auto("4 months", 30), 3)
    expect_equal(auto("year", 30), 1)
    expect_equal(auto("2 years", 30), 1)
})

test_that("extend_timeseries() starts after the last date when a date is missing", {
    d <- tibble::tibble(
        id = "a", value = 1:7,
        date = c(as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:5, NA)
    )
    out <- quiet3(extend_timeseries(d, id, date, 2))
    expect_true(is.na(out$date[which(out$value == 7)]))
    expect_equal(out$date[is.na(out$value)], as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 6:7)
})

test_that("text horizons, clock times and missing ids are right for future dates", {
    ends <- seq(as.Date("2020-02-01"), by = "2 months", length.out = 12) - 1
    d    <- tibble::tibble(id = rep(c("a", NA), each = 12), date = rep(ends, 2), value = 1)
    out  <- quiet3(extend_timeseries(d, id, date, "1 year"))
    want <- seq(as.Date("2022-02-01"), by = "2 months", length.out = 6) - 1
    expect_equal(out$date[out$id %in% "a" & is.na(out$value)], want)
    expect_equal(out$date[is.na(out$id) & is.na(out$value)], want)
    expect_equal(quiet3(future_frame_h(d[1:12, "date"], "1 year"))$date, want)

    # Only the hour that does not exist moves
    ny    <- function(x) as.POSIXct(x, tz = "America/New_York", format = "%Y-%m-%d %H:%M")
    half  <- tibble::tibble(date = ny("2024-03-05 02:30") + 43200 * 0:9)
    clock <- format(quiet3(future_frame_h(half, 4))$date, "%d %H:%M")
    expect_equal(clock, c("10 03:30", "10 14:30", "11 02:30", "11 14:30"))
})

# A date of loading comes before the date of the series
load_dates_r3 <- function(d) {
    set.seed(1)
    dplyr::relocate(dplyr::mutate(d, load = as.Date("2030-01-01") + sample(500, nrow(d))), load)
}

test_that("parsnip, recursive, refit and resampled models use their date column", {
    d     <- utils::tail(m750_r3, 60)
    d2    <- load_dates_r3(d)
    lm_f  <- parsnip::linear_reg() %>% parsnip::set_engine("lm")
    fit   <- parsnip::fit(lm_f, value ~ as.numeric(date), d2[1:48, ])

    cal <- fc_calibrate(fc_table(fit), d2[49:60, ])
    expect_equal(cal$.calibration_data[[1]]$date, d$date[49:60])
    fc  <- quiet3(fc_forecast(cal, h = 2, actual_data = d2))
    expect_equal(tail(fc$.index, 2), seq(max(d$date), by = "month", length.out = 3)[2:3])

    # The refit did not use the test rows
    refit <- quiet3(fc_refit(fc_table(fit), d2[1:48, ]))
    expect_no_warning(fc_calibrate(refit, d2[49:60, ]))

    resamples <- timetk::time_series_cv(
        d2, date_var = date, initial = 36, assess = 6, skip = 6, cumulative = TRUE, slice_limit = 2
    )
    res <- quiet3(fc_calibrate(fc_table(fit), resamples))$.calibration_data[[1]]
    expect_equal(res$.horizon, rep(1:6, 2))

    lags   <- function(data) dplyr::mutate(data, lag3 = dplyr::lag(value, 3))
    train  <- lags(d2[1:54, ])[-(1:3), ]
    rec    <- recursive(parsnip::fit(lm_f, value ~ lag3, train), lags, utils::tail(d2[1:54, ], 3))
    future <- utils::tail(lags(dplyr::mutate(d2, value = replace(value, 55:60, NA))), 6)
    again  <- quiet3(fc_refit(fc_table(rec), train))$.model[[1]]
    expect_no_warning(p <- predict(rec, future))
    expect_equal(predict(again, future), p)
})

test_that("models that do not tell their date column use that of the table", {
    d2    <- load_dates_r3(utils::tail(m750_r3, 60))
    lags  <- function(data) dplyr::mutate(data, lag12 = dplyr::lag(value, 12))
    train <- lags(d2[1:48, ])[-(1:12), ]
    test  <- lags(d2)[49:60, ]
    lm_f  <- parsnip::linear_reg() %>% parsnip::set_engine("lm")
    lag   <- parsnip::fit(lm_f, value ~ lag12, train)
    rec   <- recursive(lag, lags, utils::tail(d2[1:48, ], 12))
    minus <- parsnip::fit(lm_f, value ~ . - load, train)
    ets   <- quiet3(parsnip::fit(exp_smoothing() %>% parsnip::set_engine("ets"), value ~ date, d2[1:48, ]))

    cal <- quiet3(fc_calibrate(fc_table(ets, lag, rec, minus), test))
    for (data in cal$.calibration_data) expect_equal(data[[1]], test$date)
    fc <- quiet3(fc_forecast(cal, test))
    expect_equal(fc$.index, rep(test$date, 4))
    # A recursive model alone tells as well
    expect_equal(quiet3(fc_calibrate(fc_table(rec), test))$.calibration_data[[1]]$date, test$date)
})

test_that("future dates keep the step of the series", {
    start  <- as.Date("2015-01-01")
    months <- function(by, n) seq(start, by = paste(by, "months"), length.out = n)
    series <- list(
        two_months   = months(2, 28),
        quarter_ends = months(3, 29)[-1] - 1,
        half_years   = months(6, 29)[-1] - 1,
        mid_quarter  = months(3, 28) + 14,
        two_weeks    = start + 14 * 0:27,
        ten_days     = start + 10 * 0:27,
        four_weeks   = start + 28 * 0:27,
        days         = start + 0:27
    )
    for (dates in c(series, list(as.POSIXct("2015-01-01", tz = "America/New_York") + 0))) {
        if (length(dates) == 1) dates <- as.POSIXct(format(series$two_months), tz = "America/New_York")
        d   <- tibble::tibble(id = "a", date = dates, value = as.numeric(seq_along(dates)))
        fit <- parsnip::fit(naive_reg() %>% parsnip::set_engine("naive"), value ~ date, d[1:18, ])
        fc  <- quiet3(fc_forecast(fc_calibrate(fc_table(fit), d[19:24, ]), h = 4))
        expect_equal(fc$.index, d$date[25:28])
        out <- quiet3(extend_timeseries(d[1:24, ], id, date, 4))
        expect_equal(utils::tail(out$date, 4), d$date[25:28])
    }
})

test_that("`h` gives all models of a table the same dates", {
    days <- seq(as.Date("2024-01-01"), by = "day", length.out = 60)
    days <- days[!format(days, "%u") %in% 6:7]
    d    <- tibble::tibble(date = days, value = seq_along(days) + 100)
    tbl  <- fc_table(
        parsnip::fit(naive_reg() %>% parsnip::set_engine("naive"), value ~ date, d[1:24, ]),
        parsnip::fit(parsnip::linear_reg() %>% parsnip::set_engine("lm"), value ~ as.numeric(date), d[1:24, ])
    )
    fc <- quiet3(fc_forecast(fc_calibrate(tbl, d[25:26, ]), h = 3))
    expect_equal(fc$.index, rep(d$date[27:29], 2))
})

test_that("stlm engines forecast every step with fractional periods", {
    set.seed(1)
    d <- tibble::tibble(date = as.Date("2015-01-05") + 7 * 0:259, value = 100 + 10 * sin(1:260 * 2 * pi / 52) + stats::rnorm(260))
    for (engine in c("stlm_ets", "stlm_arima")) {
        fit <- quiet3(seasonal_reg(seasonal_period_1 = 4.348, seasonal_period_2 = 52.18) %>%
                          parsnip::set_engine(engine) %>% parsnip::fit(value ~ date, d))
        expect_false(anyNA(predict(fit, tibble::tibble(date = max(d$date) + 7 * 1:120))$.pred))
    }
})

test_that("theta and croston take h as an engine argument", {
    future <- timetk::future_frame(m750_r3, .date_var = date, .length_out = 12)
    for (engine in c("theta", "croston")) {
        spec <- exp_smoothing()
        long <- quiet3(spec %>% parsnip::set_engine(engine) %>% parsnip::fit(value ~ date, m750_r3))
        few  <- quiet3(spec %>% parsnip::set_engine(engine, h = 6) %>% parsnip::fit(value ~ date, m750_r3))
        expect_equal(predict(few, future), predict(long, future))
    }
})

test_that("grid columns have the names of the arguments", {
    grid <- dials::grid_regular(ets_model(), loss(), combination_method(), use_model(), damping_smooth(), levels = 2)
    expect_named(grid, c("ets_model", "loss", "combination_method", "use_model", "damping"))
    expect_named(dials::grid_regular(seasonal_period()), "seasonal_period")
    expect_false(any(c("LASSO", "RIDGE") %in% loss()$values))
})

test_that("naive_reg() and window_reg() say when something is off", {
    expect_warning(
        suppressMessages(naive_reg() %>% parsnip::set_engine("snaive", period = 6) %>% parsnip::fit(value ~ date, m750_r3)),
        class = "fc_unused_dots"
    )
    d <- m750_r3
    d$value[nrow(d)] <- NA
    fit_window <- function(...) {
        suppressMessages(window_reg(window_size = 3) %>%
                             parsnip::set_engine("window_function", window_function = mean, ...) %>%
                             parsnip::fit_xy(d["date"], d$value))
    }
    expect_warning(fit_window(), class = "fc_window_na")
    expect_no_warning(fit <- fit_window(na.rm = TRUE))
    expect_equal(predict(fit, d[1, ])$.pred, mean(utils::tail(d$value, 3), na.rm = TRUE))
})

test_that("a regressor named intercept works with differencing", {
    set.seed(1)
    d <- m750_r3 %>% dplyr::mutate(z = stats::rnorm(dplyr::n()), intercept = z)
    spec <- arima_reg(non_seasonal_differences = 1, non_seasonal_ma = 1) %>% parsnip::set_engine("arima")
    a <- quiet3(parsnip::fit(spec, value ~ date + intercept, d))
    b <- quiet3(parsnip::fit(spec, value ~ date + z, d))
    expect_equal(predict(a, d[1:3, ]), predict(b, d[1:3, ]))
})

test_that("prophet engines return no rows for no new data", {
    skip_if_quick()
    skip_if_not_installed("prophet")
    fit <- quiet3(prophet_reg() %>% parsnip::set_engine("prophet") %>% parsnip::fit(value ~ date, m750_r3))
    expect_equal(nrow(predict(fit, m750_r3[0, ])), 0)
    skip_if_not_installed("xgboost")
    fit <- quiet3(prophet_boost(trees = 2) %>% parsnip::set_engine("prophet_xgboost") %>%
                      parsnip::fit(value ~ date + as.numeric(date), m750_r3))
    expect_equal(nrow(predict(fit, m750_r3[0, ])), 0)
})

# RECURSIVE AND NESTED ----

test_that("transform can leave out columns the model does not use", {

    lags <- function(data) data %>%
        dplyr::group_by(id) %>%
        dplyr::mutate(l1 = dplyr::lag(value), l2 = dplyr::lag(value, 2)) %>%
        dplyr::ungroup()
    few <- function(data) dplyr::select(lags(data), id, date, value, l1, l2)

    set.seed(3)
    d <- tidyr::expand_grid(id = c("b", "a"), date = seq(as.Date("2020-01-01"), by = "month", length.out = 36)) %>%
        dplyr::mutate(value = stats::rnorm(72, 10), extra = 1)
    all_rows <- lags(dplyr::mutate(d, value = replace(value, date > as.Date("2022-06-01"), NA)))
    train    <- tidyr::drop_na(all_rows)
    future   <- dplyr::filter(all_rows, date > as.Date("2022-06-01"))
    fit      <- parsnip::linear_reg() %>% parsnip::set_engine("lm") %>% parsnip::fit(value ~ l1 + l2, train)

    panel <- function(transform) recursive(fit, transform, panel_tail(train, id, 3), id = "id")
    expect_equal(predict(panel(few), future), predict(panel(lags), future))

    single <- function(transform) recursive(fit, transform, utils::tail(train[train$id == "a", ], 3))
    one    <- future[future$id == "a", ]
    expect_equal(predict(single(few), one), predict(single(lags), one))

    # Rows that cannot be matched stop
    expect_error(predict(panel(function(x) dplyr::select(few(x), -id)), future), "could not be matched")
})

test_that("infinite scores are replaced by another metric, and logs follow the rows of the table", {
    skip_if_quick()
    set.seed(1)
    d <- tidyr::expand_grid(id = c("a", "b"), date = seq(as.Date("2018-01-01"), by = "month", length.out = 48)) %>%
        dplyr::mutate(value = stats::rnorm(96, 20))
    d$value[d$id == "a" & d$date == as.Date("2021-10-01")] <- 0
    nested <- d %>% extend_timeseries(id, date, 6) %>% nest_timeseries(id, 6) %>% split_nested_timeseries(6)
    wf <- function(spec) workflows::workflow() %>% workflows::add_model(spec) %>%
        workflows::add_recipe(recipes::recipe(value ~ date, extract_nested_train_split(nested)))
    fitted <- quiet3(fc_nested_fit(
        nested,
        naive = wf(naive_reg() %>% parsnip::set_engine("naive")),
        mean  = wf(window_reg(window_size = 12) %>% parsnip::set_engine("window_function", window_function = mean)),
        control = control_nested_fit(verbose = FALSE)
    ))
    expect_warning(best <- fc_nested_select_best(fitted, "mape"), "infinite")
    report <- extract_nested_best_model_report(best)
    acc    <- dplyr::filter(extract_nested_test_accuracy(fitted), id == "a")
    expect_equal(report$.model_id[1], acc$.model_id[which.min(acc$rmse)])
    expect_false(anyNA(report$.model_id))

    # Without rmse and mae, another metric in its own direction decides
    acc <- tibble::tibble(id = "a", .model_id = 1:2, .type = "Test", mape = Inf, rsq = c(0.2, 0.9))
    set <- yardstick::metric_set(yardstick::mape, yardstick::rsq)
    expect_warning(other <- best_by_other_metric(acc, "id", "mape", set), "`rsq`")
    expect_equal(other$.model_id, 2)

    refit <- quiet3(fc_nested_refit(quiet3(fc_nested_select_best(fitted, "rmse"))))
    one   <- dplyr::filter(refit, id == "b")
    expect_equal(unique(quiet3(fc_nested_forecast(one))$id), "b")
    expect_equal(unique(extract_nested_test_accuracy(one)$id), "b")
    expect_equal(unique(extract_nested_future_forecast(one)$id), "b")
    expect_warning(fc_nested_forecast(refit, id_subset = c("b", "typo")), class = "fc_unknown_ids")
    expect_warning(suppressMessages(fc_nested_forecast(refit, h = 2, id_subset = c("b", "typo"))), class = "fc_unknown_ids")
})

# PLOT ----

test_that("a forecast of one date shows its interval", {
    fit <- parsnip::linear_reg() %>% parsnip::set_engine("lm") %>% parsnip::fit(value ~ date, utils::head(m750_r3, -12))
    fc  <- quiet3(fc_table(fit) %>% fc_calibrate(utils::tail(m750_r3, 12)) %>%
                      fc_forecast(utils::tail(m750_r3, 1), actual_data = m750_r3))
    g      <- plot_fc_forecast(fc, .interactive = FALSE)
    ranges <- Filter(function(l) inherits(l$geom, "GeomLinerange"), g$layers)
    expect_length(ranges, 1)
    drawn <- ggplot2::layer_data(g, which(purrr::map_lgl(g$layers, ~ inherits(.x$geom, "GeomLinerange"))))
    expect_equal(drawn$ymin, fc$.conf_lo[fc$.key == "prediction"])
    expect_no_error(quiet3(plot_fc_forecast(fc, .interactive = TRUE)))
})
