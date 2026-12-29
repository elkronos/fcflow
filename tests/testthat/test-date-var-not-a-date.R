# `date_var` names a column of the data that is not a date, and the recipe does not make it
# one. The error names the column and its type, and shows how to convert it.

library(recipes)

set.seed(1)
nd_data <- tibble::tibble(
    loaded = as.Date("2023-01-01") + 0:59,
    real   = as.Date("2020-01-15") + 0:59,
    date   = format(real),
    value  = 10 * (1:60) + rnorm(60)
)
nd_train <- nd_data[1:50, ]
nd_test  <- nd_data[51:60, ]
nd_lm    <- parsnip::linear_reg() %>% parsnip::set_engine("lm")

nd_wflw <- function(rec) workflows::workflow() %>% workflows::add_recipe(rec) %>% workflows::add_model(nd_lm)
nd_fit  <- function(rec, data = nd_train) suppressWarnings(parsnip::fit(nd_wflw(rec), data))
# Text goes through this recipe unchanged, with an ID role
keep_text <- function(data = nd_train) recipe(value ~ loaded + date, data) %>% update_role(date, new_role = "ID")
to_date   <- function(data = nd_train) recipe(value ~ date, data) %>% step_mutate(date = as.Date(date))

not_a_date <- function(expr) {
    conditionMessage(expect_error(suppressMessages(expr), class = "fc_date_var_not_a_date"))
}

# The message for a column `x`, named `name`
message_for <- function(x, name = "date") {
    data         <- tibble::tibble(value = as.numeric(seq_along(x)), other = value^2)
    fit          <- parsnip::fit(nd_lm, value ~ other, data)
    data[[name]] <- x
    not_a_date(fc_calibrate(fc_table(fit), data, date_var = name))
}
code_in <- function(msg) grep("<-", trimws(strsplit(msg, "\n")[[1]]), value = TRUE, fixed = TRUE)

test_that("the line for ISO dates works for text and factors, also with unusual names", {
    dates <- as.Date(c(NA, "2024-02-29", "1999-12-31"))
    text  <- format(dates)
    for (x in list(text, factor(text), factor(text, levels = c("unused", text[-1])), I(text))) {
        for (name in c("date", "my date", "a`b", "two  spaces", "if", "{x}")) {
            msg <- message_for(x, name)
            expect_match(msg, paste0("\"", name, "\" in `new_data`"), fixed = TRUE)
            data         <- data.frame(id = 1:3)
            data[[name]] <- x
            eval(parse(text = code_in(msg)))
            expect_identical(data[[name]], dates)
        }
    }
    expect_identical(code_in(message_for(text)), "data$date <- as.Date(data$date)")
    expect_identical(code_in(message_for(factor(text))), "data$date <- as.Date(data$date)")
    expect_identical(code_in(message_for(text, "my date")), "data$`my date` <- as.Date(data$`my date`)")
    expect_match(message_for(text), "text (character)", fixed = TRUE)
    expect_match(message_for(factor(text)), "a factor", fixed = TRUE)
})

test_that("text with another order of day and month is never guessed", {
    for (x in list(c("05/01/2024", "06/01/2024"), c("5.1.24", NA), "05012024", factor("05-01-2024"))) {
        msg <- message_for(x)
        expect_match(msg, "order of day and month cannot be determined")
        expect_match(msg, "lubridate::dmy()", fixed = TRUE)
        expect_match(msg, "lubridate::mdy()", fixed = TRUE)
        expect_length(code_in(msg), 0)
        expect_no_match(msg, "cannot read all")
    }
    expect_match(message_for(c("05/01/2024", "25/12/2024")), "`mdy()` cannot read all", fixed = TRUE)
    expect_match(message_for("05/01/2024 10:30"), "lubridate::dmy_hm()", fixed = TRUE)
    expect_match(message_for("05/01/2024 10:30:15"), "lubridate::dmy_hms()", fixed = TRUE)
    skip_if(!identical(month.abb, format(ISOdate(2024, 1:12, 1), "%b")), "English month names")
    expect_match(message_for(c("5 Jan 2024", "6 Feb 2024")), "lubridate::dmy()", fixed = TRUE)
})

test_that("other columns get a true message without code", {
    cases <- list(
        list(c("2024-02-28", "2024-02-30"), "1 of 2 values are not real dates.*\"2024-02-30\""),
        list(c("2024-01-05", "05/01/2024"), "1 of 2 values are not real dates.*\"05/01/2024\""),
        list(c("2024-01-05", ""), "1 of 2 values are not real dates.*\"\""),
        list(c("31/12/2024", "12/31/2024"), "mix several orders"),
        list(c("30/12/2024", "31/02/2024"), "1 of 2 values cannot be read as a date.*\"31/02/2024\""),
        list(c("2024-01-05 10:00:00", "2024-01-05 11:00:00"), "lubridate::ymd_hms\\(\\)"),
        list("2024-01-05T10:00", "lubridate::ymd_hm\\(\\)"),
        list("2024/01/05", "lubridate::ymd\\(\\)"),
        list("20240105", "lubridate::ymd\\(\\)"),
        list("2024-01", "lubridate::ym\\(\\)"),
        list("01/2024", "lubridate::my\\(\\)"),
        list(c("2024-01-05 10:00", "2024-01-05"), "not dates in one known format|not real dates"),
        list("05/01/2024 5 PM", "not dates in one known format"),
        list("5/2024/1", "not dates in one known format"),
        list(c("05/01/2024", "05/01/2024 10:30"), "not dates in one known format"),
        list(c("a", "b"), "not dates in one known format"),
        list(c(20240105, 20240106), "numbers \\(double\\).*do not tell what they count"),
        list(45000L, "numbers \\(integer\\)"),
        list(c(NA, NA), "All its values are missing"),
        list(NA_character_, "All its values are missing"),
        list(list("2024-01-05"), "of class list")
    )
    for (case in cases) {
        msg <- message_for(case[[1]])
        expect_match(msg, case[[2]])
        expect_match(msg, "date", fixed = TRUE)
        expect_length(code_in(msg), 0)
    }
})

test_that("every function that gets data gives the error", {
    tbl   <- fc_table(nd_fit(keep_text()))
    named <- fc_table(nd_fit(keep_text()), date_var = "date")
    line  <- "data$date <- as.Date(data$date)"
    for (msg in list(
        not_a_date(fc_calibrate(tbl, nd_test, date_var = "date")),
        not_a_date(fc_calibrate(named, nd_test)),
        not_a_date(fc_calibrate(tbl$.model[[1]], nd_test, date_var = "date")),
        not_a_date(fc_calibrate(tbl, rsample::rolling_origin(nd_data, initial = 30, assess = 5, skip = 9), date_var = "date")),
        not_a_date(fc_forecast(tbl, new_data = nd_test, date_var = "date")),
        not_a_date(fc_forecast(tbl, new_data = nd_test, actual_data = nd_data, date_var = "date")),
        not_a_date(fc_forecast(tbl, h = 3, actual_data = nd_data, date_var = "date")),
        not_a_date(fc_forecast(fc_calibrate(tbl, nd_test), h = 3, actual_data = nd_data, date_var = "date")),
        not_a_date(fc_refit(tbl, nd_data, date_var = "date")),
        not_a_date(fc_accuracy(tbl, nd_test, date_var = "date")),
        not_a_date(fc_residuals(tbl, nd_test, date_var = "date")),
        not_a_date(fc_residuals_test(tbl, nd_test, date_var = "date")),
        not_a_date(recursive(tbl$.model[[1]], function(data) data, nd_train, date_var = "date")),
        not_a_date(recursive(named$.model[[1]], function(data) data, nd_train))
    )) {
        expect_match(msg, line, fixed = TRUE)
        expect_match(msg, "\"loaded\" and \"real\"|\"loaded\", \"real\"")
    }
})

test_that("a workflow set and a nested fit stop before the models are fitted", {
    skip_if_not_installed("workflowsets")
    set <- workflowsets::workflow_set(preproc = list(a = keep_text(), b = to_date()), models = list(lm = nd_lm))
    msg <- not_a_date(fc_fit_workflowset(set, nd_train, date_var = "date"))
    expect_match(msg, "Models without this date: 1.", fixed = TRUE)

    # The recipe fails because the column is text
    signature <- recipe(value ~ date, nd_train) %>% timetk::step_timeseries_signature(date)
    set <- workflowsets::workflow_set(preproc = list(a = signature), models = list(lm = nd_lm))
    msg <- not_a_date(fc_fit_workflowset(set, nd_train, date_var = "date"))
    expect_match(msg, "The recipe stopped with this column")
    expect_match(msg, "data$date <- as.Date(data$date)", fixed = TRUE)

    nested <- dplyr::bind_rows(a = nd_data, b = nd_data, .id = "id") %>%
        dplyr::select(id, real, date, value) %>%
        extend_timeseries(id, real, .length_future = 5) %>%
        nest_timeseries(id, .length_future = 5) %>%
        split_nested_timeseries(.length_test = 8)
    rec  <- recipe(value ~ real + date, nested$.actual_data[[1]]) %>% update_role(date, new_role = "ID")
    nest <- function() fc_nested_fit(nested, nd_wflw(rec), control = control_nested_fit(verbose = FALSE), date_var = "date")
    expect_match(not_a_date(nest()), "data$date <- as.Date(data$date)", fixed = TRUE)

    # The dates of the second series decide too
    nested$.actual_data[[2]]$date[3] <- "2024-02-30"
    msg <- not_a_date(nest())
    expect_match(msg, "2024-02-30")
    expect_length(code_in(msg), 0)
})

test_that("a table stops when one of its models has no date, and names this model", {
    tbl <- fc_table(nd_fit(to_date()), nd_fit(keep_text()))
    msg <- not_a_date(fc_calibrate(tbl, nd_test, date_var = "date"))
    expect_match(msg, "Models without this date: 2.", fixed = TRUE)
    expect_match(not_a_date(fc_calibrate(tbl[2, ], nd_test, date_var = "date")), "does not turn it into a date")
})

test_that("a model trained on real dates needs them in new data too", {
    data <- dplyr::mutate(nd_data, date = real)
    fit  <- nd_fit(recipe(value ~ date, data[1:50, ]), data[1:50, ])
    for (call in list(
        function() fc_calibrate(fc_table(fit), nd_test, date_var = "date"),
        function() fc_refit(fc_table(fit), nd_data, date_var = "date"),
        function() fc_forecast(fc_table(fit, date_var = "date"), new_data = data[51:60, ], actual_data = nd_data)
    )) {
        msg <- not_a_date(call())
        expect_match(msg, "trained on data with real dates")
        expect_no_match(msg, "fit the models")
    }
})

test_that("a model trained on real dates with another role needs them in new data too", {
    data   <- dplyr::mutate(nd_data, date = real, x = as.numeric(1:60))
    train  <- data[1:50, ]
    with_x <- recipe(value ~ x + date, train)
    id     <- update_role(with_x, date, new_role = "ID")
    recipes <- list(
        id       = id,
        optional = update_role_requirements(id, "ID", bake = FALSE),
        no_role  = recipe(train) %>% update_role(value, new_role = "outcome") %>% update_role(x, new_role = "predictor"),
        new_date = step_mutate(id, due = date + 30, role = "other"),
        removed  = step_rm(id, date)
    )
    texts <- list(iso = format(data$real), dmy = format(data$real, "%d/%m/%Y"))
    for (rec in recipes) {
        fit <- nd_fit(rec, train)
        tbl <- fc_table(fit)
        # Real dates still work
        cal <- fc_calibrate(tbl, data[51:60, ], date_var = "date")
        expect_identical(cal$.calibration_data[[1]][[1]], data$real[51:60])

        for (format in names(texts)) {
            text  <- dplyr::mutate(data, date = texts[[format]])
            test  <- text[51:60, ]
            folds <- rsample::rolling_origin(text, initial = 40, assess = 5, skip = 5)
            for (msg in list(
                not_a_date(fc_calibrate(tbl, test, date_var = "date")),
                not_a_date(fc_calibrate(tbl, folds, date_var = "date")),
                not_a_date(fc_forecast(tbl, new_data = test, date_var = "date")),
                not_a_date(fc_forecast(tbl, new_data = data[51:60, ], actual_data = text, date_var = "date")),
                not_a_date(fc_forecast(tbl, h = 3, actual_data = text[c("x", "date", "value")], date_var = "date")),
                not_a_date(fc_refit(tbl, text, date_var = "date")),
                not_a_date(fc_accuracy(tbl, test, date_var = "date")),
                not_a_date(fc_residuals(tbl, test, date_var = "date")),
                not_a_date(recursive(fit, function(data) data, text[50, ], date_var = "date"))
            )) {
                expect_match(msg, "\"date\" in `[a-z_]+` is text \\(character\\)")
                expect_match(msg, "trained on data with real dates")
                expect_match(msg, if (format == "iso") "data$date <- as.Date(data$date)" else "lubridate::dmy()", fixed = TRUE)
                expect_no_match(msg, "fit the models")
            }
        }
    }
})

test_that("a date with an ID role that the recipe makes from text is accepted", {
    data <- dplyr::mutate(nd_data, x = as.numeric(1:60))
    rec  <- recipe(value ~ x + date, data[1:50, ]) %>%
        update_role(date, new_role = "ID") %>%
        step_mutate(date = as.Date(date), role = "ID")
    tbl  <- fc_table(nd_fit(rec, data[1:50, ]))
    cal  <- fc_calibrate(tbl, data[51:60, ], date_var = "date")
    expect_identical(cal$.calibration_data[[1]]$date, data$real[51:60])
    expect_s3_class(fc_refit(tbl, data, date_var = "date")$.model[[1]], "workflow")
})

test_that("a date that the recipe makes, and date classes, are accepted", {
    new_column <- recipe(value ~ date, nd_train) %>% step_mutate(day = as.Date(date)) %>% step_rm(date)
    tbl <- fc_table(nd_fit(to_date()))
    expect_identical(fc_calibrate(tbl, nd_test, date_var = "date")$.calibration_data[[1]]$date, nd_test$real)
    tbl <- fc_table(nd_fit(new_column))
    expect_identical(fc_calibrate(tbl, nd_test, date_var = "day")$.calibration_data[[1]][[1]], nd_test$real)
    # The text column of this recipe is no date, and the message names the one that is
    expect_match(not_a_date(fc_calibrate(tbl, nd_test, date_var = "date")), "The recipe makes the date columns \"day\"")

    months <- seq(as.Date("2015-01-01"), by = "month", length.out = 60)
    for (dates in list(as.POSIXct(nd_data$real, tz = "UTC"), zoo::as.yearmon(months))) {
        data <- dplyr::mutate(nd_data, date = dates, x = as.numeric(real))
        fit  <- parsnip::fit(nd_lm, value ~ x, data[1:50, ])
        cal  <- fc_calibrate(fc_table(fit), data[51:60, ], date_var = "date")
        expect_s3_class(cal, "fc_tbl")
    }
})

test_that("a misspelt name keeps its own error", {
    err <- expect_error(
        fc_calibrate(fc_table(nd_fit(keep_text())), nd_test, date_var = "dat"), "is not a date column of",
        class = "fc_date_var_not_found"
    )
    expect_false(inherits(err, "fc_date_var_not_a_date"))
})
