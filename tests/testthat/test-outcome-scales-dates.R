# The warning about outcome scales when one recipe changes the dates and another
# one cleans the outcome: the rows of the models are then matched without dates

sd_data  <- withr::with_seed(5, tibble::tibble(
    date  = as.Date("2018-01-01") + 0:199,
    value = round(500 + 20 * sin((0:199) * 2 * pi / 7) + rnorm(200), 2)
))
sd_data$value[c(186, 193)] <- c(900, 200)
sd_train <- sd_data[1:180, ]
sd_test  <- sd_data[181:200, ]
sd_fit   <- function(add_steps) {
    workflows::workflow() %>%
        workflows::add_recipe(add_steps(recipes::recipe(value ~ date, sd_train))) %>%
        workflows::add_model(naive_reg() %>% set_engine("naive")) %>% fit(sd_train)
}
sd_warned <- function(...) {
    cal    <- suppressWarnings(suppressMessages(fc_calibrate(fc_table(...), sd_test)))
    warned <- FALSE
    withCallingHandlers(
        fc_accuracy(cal, metric_set = yardstick::metric_set(yardstick::mae)),
        warning = function(w) {
            warned <<- warned || inherits(w, "fc_outcome_scales")
            rlang::cnd_muffle(w)
        }
    )
    warned
}
sd_floor <- function(rec) recipes::step_mutate(rec, date = lubridate::floor_date(date, "month"))
sd_clean <- function(rec) timetk::step_ts_clean(rec, value, period = 7)
sd_desc  <- function(rec) recipes::step_arrange(rec, dplyr::desc(date), skip = FALSE)
sd_log   <- function(rec) recipes::step_mutate(rec, value = log(value))

test_that("changed dates and a cleaned outcome on one scale give no warning", {
    clean <- sd_fit(function(rec) recipes::step_log(rec, value) %>% sd_clean())
    for (moved in list(
        sd_fit(function(rec) sd_floor(sd_log(rec))),
        sd_fit(function(rec) sd_desc(sd_floor(sd_log(rec)))),
        sd_fit(function(rec) sd_floor(sd_desc(sd_log(rec))))
    )) {
        expect_false(sd_warned(moved, clean))
        expect_false(sd_warned(clean, moved))
    }
})

test_that("real differences in scale still warn", {
    raw_clean <- sd_fit(sd_clean)
    for (moved in list(
        sd_fit(function(rec) sd_floor(sd_log(rec))),
        sd_fit(function(rec) sd_desc(sd_floor(sd_log(rec)))),
        sd_fit(function(rec) recipes::step_mutate(rec, value = value + 1) %>% sd_floor())
    )) {
        expect_true(sd_warned(moved, raw_clean))
        expect_true(sd_warned(raw_clean, moved))
    }
})
