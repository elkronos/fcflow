# `date_var` names a column that the model was trained with, but that the data given lacks

suppressPackageStartupMessages({
    library(recipes)
    library(parsnip)
    library(workflows)
})

na_data <- tibble::tibble(
    loaded = as.Date("2023-01-01") + rep(0:19, 3),
    date   = as.Date("2020-01-15") + 0:59,
    text   = format(date),
    x      = as.numeric(1:60),
    value  = 10 * x + sin(x)
)
na_train <- na_data[1:50, ]
na_test  <- na_data[51:60, ]
na_quiet <- function(x) suppressWarnings(suppressMessages(x))
na_table <- function(rec, data = na_train) {
    wf <- workflow() %>% add_recipe(rec) %>% add_model(linear_reg() %>% set_engine("lm"))
    fc_table(na_quiet(fit(wf, data)))
}
without <- function(data, ...) data[setdiff(names(data), c(...))]

not_found <- function(expr, named = "date") {
    err <- expect_error(na_quiet(expr), class = "fc_date_var_not_found")
    msg <- cli::ansi_strip(conditionMessage(err))
    expect_match(msg, paste0("not a date column of `[a-z_]+`: \"", named, "\""))
    expect_match(msg, "The date columns of `[a-z_]+` are \"loaded\"")
    expect_no_match(msg, "The recipe makes the date columns")
    expect_false(inherits(err, "fc_date_var_not_a_date"))
}

expect_not_found_everywhere <- function(tbl, named, ...) {
    data  <- without(na_data, ...)
    test  <- data[51:60, ]
    folds <- rsample::rolling_origin(data, initial = 40, assess = 5, skip = 5)
    not_found(fc_calibrate(tbl, test, date_var = named), named)
    not_found(fc_calibrate(tbl, folds, date_var = named), named)
    not_found(fc_forecast(tbl, new_data = test, date_var = named), named)
    not_found(fc_forecast(tbl, new_data = na_test, actual_data = data, date_var = named), named)
    not_found(fc_forecast(tbl, h = 3, actual_data = data, date_var = named), named)
    not_found(fc_refit(tbl, data, date_var = named), named)
    not_found(fc_accuracy(tbl, test, date_var = named), named)
    not_found(fc_residuals(tbl, test, date_var = named), named)
    not_found(recursive(tbl$.model[[1]], function(data) data, data[50, ], date_var = named), named)
}

test_that("an absent date of the training data is not taken for one that the recipe makes", {
    skip_if_not_installed("rsample")
    predictor <- recipe(value ~ x + date + loaded, na_train)
    id        <- update_role(predictor, date, new_role = "ID")
    optional  <- update_role_requirements(id, "ID", bake = FALSE)
    no_role   <- recipe(na_train) %>%
        update_role(value, new_role = "outcome") %>%
        update_role(x, new_role = "predictor")
    for (rec in list(predictor, id, optional, no_role)) {
        expect_not_found_everywhere(na_table(rec), "date", "date")
    }
})

test_that("a name kept in the model gives the same error", {
    cal <- na_quiet(fc_calibrate(na_table(recipe(value ~ x + date + loaded, na_train)), na_test, date_var = "date"))
    not_found(fc_refit(cal, without(na_data, "date")))
    not_found(fc_forecast(cal, new_data = without(na_test, "date")))
})

test_that("an absent text column that the recipe converts gives the error", {
    data <- na_data
    data$date <- data$text
    rec <- recipe(value ~ date + loaded, data[1:50, ]) %>% step_mutate(date = as.Date(date))
    not_found(fc_calibrate(na_table(rec, data[1:50, ]), without(data[51:60, ], "date"), date_var = "date"))
})

test_that("a date that the recipe makes from an absent column gives the error", {
    skip_if_not_installed("rsample")
    from_date <- recipe(value ~ x + date + loaded, na_train) %>% step_mutate(due = date + 30)
    from_text <- recipe(value ~ x + text + loaded, na_train) %>% step_mutate(due = as.Date(text)) %>% step_rm(text)
    expect_not_found_everywhere(na_table(from_date), "due", "date")
    expect_not_found_everywhere(na_table(from_text), "due", "text")
})

test_that("a date that the recipe makes from the data given is accepted", {
    calibrated <- function(...) na_quiet(fc_calibrate(...))$.calibration_data[[1]][[1]]

    # A new column
    due <- na_table(recipe(value ~ x + text, na_train) %>% step_mutate(due = as.Date(text)) %>% step_rm(text))
    expect_identical(calibrated(due, na_test, date_var = "due"), na_test$date)
    expect_s3_class(na_quiet(fc_refit(due, na_data, date_var = "due"))$.model[[1]], "workflow")
    future <- na_quiet(fc_forecast(due, new_data = without(na_test, "value"), date_var = "due"))
    expect_identical(future$.index, na_test$date)

    # A column of the training data that the recipe replaces, so that new data can lack it
    replaced <- na_table(
        recipe(value ~ x + text + date, na_train) %>%
            update_role(date, new_role = "ID") %>%
            update_role(text, new_role = "source") %>%
            step_mutate(date = as.Date(text), role = "ID") %>%
            update_role_requirements("ID", bake = FALSE)
    )
    expect_identical(calibrated(replaced, without(na_test, "date"), date_var = "date"), na_test$date)

    # Another missing column keeps its own error
    err <- expect_error(na_quiet(fc_calibrate(due, without(na_test, "x"), date_var = "due")), "\"?x\"?")
    expect_false(inherits(err, "fc_date_var_not_found"))
})
