# A recipe that estimates the scale of the outcome again from the test data

os_tbl <- withr::with_seed(1, tibble::tibble(
    date  = as.Date("2015-01-01") + 0:199,
    value = 100 + 0:199 + stats::rnorm(200),
    x     = stats::runif(200, 1, 2),
    size  = rep(c(10L, 20L), 100)
))
os_train <- os_tbl[1:160, ]
os_test  <- os_tbl[161:200, ]

os_fit <- function(rec) {
    suppressWarnings(
        workflows::workflow() %>%
            workflows::add_recipe(
                rec %>% recipes::step_mutate(t = as.numeric(date)) %>% recipes::step_rm(date)
            ) %>%
            workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
            parsnip::fit(os_train)
    )
}
os_rec    <- recipes::recipe(value ~ date + x + size, os_train)
os_actual <- function(wflw, data = os_test) {
    fc_calibrate(fc_table(wflw), data)$.calibration_data[[1]]$.actual
}
os_class <- "fc_outcome_transform_estimated"

test_that("an outcome scaled with statistics of the test data is not compared with the predictions", {

    recs <- list(
        standardize = os_rec %>% recipes::step_mutate(value = timetk::standardize_vec(value, silent = TRUE)),
        max         = os_rec %>% recipes::step_mutate(value = value / max(value)),
        mean        = os_rec %>% recipes::step_mutate(value = value - mean(value)),
        two_steps   = os_rec %>% recipes::step_mutate(m = mean(value)) %>%
            recipes::step_mutate(value = value / m) %>% recipes::step_rm(m),
        across      = os_rec %>% recipes::step_mutate(dplyr::across(c(value), function(v) v / max(v))),
        renamed     = os_rec %>% recipes::step_mutate(scaled = value / max(value), role = "outcome") %>%
            recipes::step_rm(value),
        box_cox     = os_rec %>% recipes::step_mutate(value = timetk::box_cox_vec(value, silent = TRUE)),
        after_log   = os_rec %>% recipes::step_log(value) %>% recipes::step_mutate(value = value - mean(value)),
        at          = os_rec %>% recipes::step_mutate_at(value, fn = function(v) v / max(v)),
        at_formula  = os_rec %>% recipes::step_mutate_at(value, fn = ~ .x - mean(.x)),
        at_box_cox  = os_rec %>% recipes::step_mutate_at(value, fn = ~ timetk::box_cox_vec(.x, silent = TRUE)),
        dropped     = os_rec %>% recipes::step_naomit(x, skip = FALSE) %>%
            recipes::step_mutate(value = value / max(value))
    )
    for (nm in names(recs)) {
        wflw <- os_fit(recs[[nm]])
        expect_warning(actual <- os_actual(wflw), class = os_class)
        expect_true(all(is.na(actual)), info = nm)
        # The training data gives the training values again
        expect_no_warning(actual <- os_actual(wflw, os_train), class = os_class)
        expect_false(anyNA(actual), info = nm)
    }

    # The forecast itself needs no outcome. Its actual rows are NA.
    wflw   <- os_fit(recs$max)
    future <- dplyr::select(os_test, -value)
    expect_no_warning(fcast <- fc_forecast(fc_table(wflw), new_data = future))
    fit <- workflows::extract_fit_parsnip(wflw)
    expect_equal(fcast$.value, unname(predict(fit, dplyr::mutate(future, t = as.numeric(date)))$.pred))
    expect_warning(
        fcast <- fc_forecast(fc_table(wflw), new_data = future, actual_data = os_tbl),
        class = os_class
    )
    expect_true(all(is.na(fcast$.value[fcast$.key == "actual"])))
    expect_false(anyNA(fcast$.value[fcast$.key == "prediction"]))

    # Rows with missing predictors are filled for the actual rows, which are checked as well
    gap <- os_test
    gap$x[3] <- NA
    expect_warning(
        fcast <- fc_forecast(fc_table(os_fit(recs$dropped)), new_data = future, actual_data = gap),
        class = os_class
    )
    expect_true(all(is.na(fcast$.value[fcast$.key == "actual"])))
})

test_that("transforms with fixed parameters keep the actual values without a warning", {

    p <- list(mean = mean(os_train$value), sd = stats::sd(os_train$value))
    recs <- list(
        log       = list(os_rec %>% recipes::step_mutate(value = log(value)), function(d) log(d$value)),
        percent   = list(os_rec %>% recipes::step_mutate(value = value / 100), function(d) d$value / 100),
        column    = list(os_rec %>% recipes::step_mutate(value = value / x), function(d) d$value / d$x),
        integer   = list(os_rec %>% recipes::step_mutate(value = value / size), function(d) d$value / d$size),
        date      = list(
            os_rec %>% recipes::step_mutate(value = value * ifelse(date > as.Date("2015-06-20"), 2, 1)),
            function(d) d$value * ifelse(d$date > as.Date("2015-06-20"), 2, 1)
        ),
        at        = list(os_rec %>% recipes::step_mutate_at(value, fn = log), function(d) log(d$value)),
        at_all    = list(
            os_rec %>% recipes::step_mutate_at(recipes::all_outcomes(), fn = ~ log(.x)),
            function(d) log(d$value)
        ),
        at_own    = list(
            os_rec %>% recipes::step_mutate_at(value, fn = function(v) v / 1000),
            function(d) d$value / 1000
        ),
        at_other  = list(
            os_rec %>% recipes::step_mutate_at(x, fn = function(v) v / max(v)) %>% recipes::step_log(value),
            function(d) log(d$value)
        ),
        step_log  = list(os_rec %>% recipes::step_log(value), function(d) log(d$value)),
        normalize = list(os_rec %>% recipes::step_normalize(value), function(d) (d$value - p$mean) / p$sd),
        mixed     = list(
            os_rec %>% recipes::step_normalize(value) %>%
                recipes::step_mutate(value = value + 1, x = x / max(x)),
            function(d) (d$value - p$mean) / p$sd + 1
        ),
        lag       = list(
            os_rec %>% recipes::step_mutate(value = log(value)) %>%
                recipes::step_lag(x, lag = 1, default = 1),
            function(d) log(d$value)
        )
    )
    for (nm in names(recs)) {
        wflw <- os_fit(recs[[nm]][[1]])
        for (data in list(os_test, os_tbl, os_test[1:2, ], os_test[1, ])) {
            expect_no_warning(actual <- os_actual(wflw, data), class = os_class)
            expect_equal(actual, recs[[nm]][[2]](data), info = nm)
        }
    }
    for (rec in list(
        os_rec %>% recipes::step_BoxCox(value),
        os_rec %>% recipes::step_YeoJohnson(value),
        os_rec %>% recipes::step_mutate(value = log(value)) %>% timetk::step_ts_clean(value, period = 7)
    )) {
        expect_no_warning(actual <- suppressWarnings(os_actual(os_fit(rec)), classes = "simpleWarning"), class = os_class)
        expect_false(anyNA(actual))
    }
})

test_that("differences of a constant outcome are not taken for an estimated scale", {

    wflw <- os_fit(os_rec %>% recipes::step_mutate(value = value - dplyr::lag(value, default = 0)))
    flat <- dplyr::mutate(os_test, value = 5)
    expect_no_warning(actual <- os_actual(wflw, flat), class = os_class)
    expect_equal(actual, c(5, rep(0, 39)))

    # A statistic of a constant outcome still is one
    wflw <- os_fit(os_rec %>% recipes::step_mutate(value = value - mean(value)))
    expect_warning(actual <- os_actual(wflw, flat), class = os_class)
    expect_true(all(is.na(actual)))
})
