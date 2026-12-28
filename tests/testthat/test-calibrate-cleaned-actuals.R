# In-sample calibration with a recipe that cleans or smooths the outcome: the
# steps give other values on another set of rows, which is no other outcome

ca_panel <- withr::with_seed(1, dplyr::bind_rows(lapply(1:2, function(i) {
    tibble::tibble(
        id = c("a", "b")[i], date = as.Date("2020-01-01") + 0:99,
        value = 1000 * i + 10 * sin(2 * pi * (0:99) / 7) + rnorm(100)
    )
})))
ca_panel$value[c(30, 72, 75, 150)] <- c(1300, 1400, 900, 2500)
ca_start  <- dplyr::filter(ca_panel, date <= as.Date("2020-03-01"))
ca_train  <- dplyr::filter(ca_panel, date <= as.Date("2020-03-20"))
ca_tail   <- dplyr::filter(ca_train, date > as.Date("2020-02-29"))
ca_steps  <- list(
    clean  = function(rec) timetk::step_ts_clean(rec, value, period = 7),
    smooth = function(rec) timetk::step_smooth(rec, value, period = 5),
    log    = function(rec) recipes::step_log(rec, value) %>% timetk::step_ts_clean(value, period = 7)
)
# The same with step_mutate(), which computes its values again from new data
ca_mutate <- list(
    clean  = function(rec) recipes::step_mutate(rec, value = timetk::ts_clean_vec(value, period = 7)),
    smooth = function(rec) recipes::step_mutate(rec, dplyr::across(value, ~ timetk::smooth_vec(.x, period = 5))),
    winsor = function(rec) recipes::step_mutate(rec, value = pmin(value, stats::quantile(value, 0.95)))
)
ca_one    <- function(data) dplyr::select(dplyr::filter(data, id == "a"), -id)
ca_fit    <- function(add_steps, data, single = FALSE) {
    spec <- (if (single) naive_reg() else naive_reg(id = "id")) %>% set_engine("naive")
    workflows::workflow() %>%
        workflows::add_recipe(add_steps(recipes::recipe(value ~ ., data))) %>%
        workflows::add_model(spec) %>% fit(data)
}
# The messages about other outcome values
ca_warnings <- function(tbl, data) {
    out <- character()
    withCallingHandlers(
        suppressMessages(fc_calibrate(tbl, data, id = if ("id" %in% names(data)) "id")),
        warning = function(w) {
            if (inherits(w, "fc_other_actuals")) out <<- c(out, conditionMessage(w))
            rlang::cnd_muffle(w)
        }
    )
    out
}
ca_quiet_table <- function(expr) suppressWarnings(suppressMessages(expr))

test_that("unchanged training rows give no warning about other outcome values", {
    all_steps <- c(ca_steps, rlang::set_names(ca_mutate, paste("mutate", names(ca_mutate))))
    for (nm in names(all_steps)) {
        tbls <- list(
            ca_quiet_table(fc_table(ca_fit(all_steps[[nm]], ca_train))),
            ca_quiet_table(fc_refit(fc_table(ca_fit(all_steps[[nm]], ca_start)), ca_train))
        )
        for (tbl in tbls) {
            expect_equal(ca_warnings(tbl, ca_tail), character(), info = nm)
            expect_equal(ca_warnings(tbl, ca_panel), character(), info = nm)
            expect_equal(ca_warnings(tbl, ca_tail[rev(seq_len(nrow(ca_tail))), ]), character(), info = nm)
        }
        tbls <- list(
            ca_quiet_table(fc_table(ca_fit(all_steps[[nm]], ca_one(ca_train), single = TRUE))),
            ca_quiet_table(fc_refit(fc_table(ca_fit(all_steps[[nm]], ca_one(ca_start), single = TRUE)), ca_one(ca_train)))
        )
        for (tbl in tbls) expect_equal(ca_warnings(tbl, ca_one(ca_tail)), character(), info = nm)
    }
})

test_that("really different outcomes still warn, with the number of rows that differ", {
    double  <- dplyr::mutate(ca_tail, value = value * 2)
    revised <- dplyr::mutate(ca_tail, value = replace(value, 5, value[5] * 3))
    for (nm in names(ca_steps)) {
        tbl <- ca_quiet_table(fc_table(ca_fit(ca_steps[[nm]], ca_train)))
        expect_match(ca_warnings(tbl, double), "40 of 40 rows", info = nm)
        expect_match(ca_warnings(tbl, revised), "1 of 40 rows", info = nm)
        expect_match(ca_warnings(tbl, dplyr::bind_rows(double, dplyr::anti_join(ca_panel, ca_train, by = c("id", "date")))), "40 of 40 rows", info = nm)
        tbl <- ca_quiet_table(fc_table(ca_fit(ca_steps[[nm]], ca_one(ca_train), single = TRUE)))
        expect_match(ca_warnings(tbl, ca_one(double)), "20 of 20 rows", info = nm)
        expect_match(ca_warnings(tbl, ca_one(revised)), "1 of 20 rows", info = nm)
    }
    for (nm in names(ca_mutate)) {
        tbl <- ca_quiet_table(fc_table(ca_fit(ca_mutate[[nm]], ca_train)))
        expect_match(ca_warnings(tbl, revised), "1 of 40 rows", info = nm)
    }
})

test_that("a value that is missing in only one of the data sets is another outcome", {
    impute <- function(rec) timetk::step_ts_impute(rec, value, period = 1)
    gaps   <- as.Date("2020-03-10") + 0:2
    holed  <- function(data) dplyr::mutate(data, value = ifelse(date %in% gaps, NA, value))
    filled <- dplyr::mutate(ca_tail, value = value + ifelse(date %in% gaps, 50, 0))
    panel  <- ca_quiet_table(fc_table(ca_fit(impute, holed(ca_train))))
    single <- ca_quiet_table(fc_table(ca_fit(impute, holed(ca_one(ca_train)), single = TRUE)))
    expect_match(ca_warnings(panel, filled), "6 of 40 rows")
    expect_match(ca_warnings(single, ca_one(filled)), "3 of 20 rows")
    expect_equal(ca_warnings(panel, holed(ca_tail)), character())
    expect_equal(ca_warnings(single, holed(ca_one(ca_tail))), character())

    full <- ca_quiet_table(fc_table(ca_fit(impute, ca_train)))
    expect_match(ca_warnings(full, holed(ca_tail)), "6 of 40 rows")
})

test_that("another column that the recipe computes the outcome from counts too", {
    priced <- function(data) dplyr::mutate(data, price = 2 + lubridate::day(date) / 10)
    ratio  <- function(rec) recipes::step_mutate(rec, value = value / price)
    for (steps in list(ratio, function(rec) ca_steps$clean(ratio(rec)))) {
        tbl   <- ca_quiet_table(fc_table(ca_fit(steps, priced(ca_train))))
        other <- dplyr::mutate(priced(ca_tail), price = price * 3)
        expect_match(ca_warnings(tbl, other), "40 of 40 rows")
        expect_equal(ca_warnings(tbl, priced(ca_tail)), character())
    }
    # Not when the outcome does not use it
    tbl <- ca_quiet_table(fc_table(ca_fit(ca_steps$clean, priced(ca_train))))
    expect_equal(ca_warnings(tbl, dplyr::mutate(priced(ca_tail), price = price * 3)), character())
})

test_that("the warning names the step when the training outcome before the recipe is not known", {
    wf  <- fit(ca_fit(ca_steps$clean, ca_start), ca_train)
    tbl <- ca_quiet_table(fc_table(wf))
    expect_match(ca_warnings(tbl, dplyr::mutate(ca_tail, value = value * 2)), "step_ts_clean() can also give", fixed = TRUE)
    expect_equal(ca_warnings(tbl, ca_train), character())
    tbl <- ca_quiet_table(fc_table(fit(ca_fit(ca_mutate$clean, ca_start), ca_train)))
    expect_match(ca_warnings(tbl, dplyr::mutate(ca_tail, value = value * 2)), "step_mutate() can also give", fixed = TRUE)
})
