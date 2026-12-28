# In-sample calibration of grouped naive, snaive and window models on a revised
# series: the actual values and the warning are those of single series

ga_panel <- timetk::m4_monthly %>%
    dplyr::filter(id %in% c("M1", "M750"), date >= as.Date("2000-01-01"), date <= as.Date("2010-12-01")) %>%
    dplyr::mutate(id = as.character(id))
ga_last  <- dplyr::filter(ga_panel, date >= as.Date("2010-01-01"))
ga_specs <- list(
    naive  = naive_reg(id = "id") %>% set_engine("naive"),
    snaive = naive_reg(id = "id", seasonal_period = 12) %>% set_engine("snaive"),
    window = window_reg(id = "id", window_size = 6) %>%
        set_engine("window_function", window_function = mean)
)
ga_cal <- function(fit, data) {
    tbl <- fc_calibrate(fc_table(fit), data, id = "id")
    tibble::add_column(tbl$.calibration_data[[1]], .type = tbl$.type)
}

test_that("grouped baselines warn about other outcome values and use the training values", {
    revised <- dplyr::mutate(ga_last, value = value * 2)
    later   <- tibble::tibble(id = "M1", date = as.Date("2011-01-01"), value = 1)
    for (nm in names(ga_specs)) {
        fit <- fit(ga_specs[[nm]], value ~ date + id, ga_panel)
        expect_no_warning(same <- ga_cal(fit, ga_last))
        expect_warning(all_in <- ga_cal(fit, revised), "24 of 24 rows", class = "fc_other_actuals")
        expect_equal(all_in, same, info = nm)

        # One later row does not change where the other rows get their values
        expect_warning(
            mixed <- ga_cal(fit, dplyr::bind_rows(revised, later)),
            "24 of the rows", class = "fc_other_actuals"
        )
        expect_equal(dplyr::select(mixed[1:24, ], -.type), dplyr::select(same, -.type), info = nm)
        expect_equal(mixed$.actual[25], 1)
        expect_equal(mixed$.type[1], "Test")
        expect_no_warning(ga_cal(fit, dplyr::bind_rows(ga_last, later)), class = "fc_other_actuals")
    }
})

test_that("the warning also comes from workflows, also when the recipe sorts the rows", {
    revised <- dplyr::mutate(ga_last, value = replace(value, 3, 1))
    rec     <- recipes::recipe(value ~ date + id, ga_panel) %>% recipes::step_log(value)
    sorted  <- recipes::step_arrange(rec, date, dplyr::desc(id))
    for (rec in list(rec, sorted)) {
        wf <- workflows::workflow() %>% workflows::add_recipe(rec) %>%
            workflows::add_model(ga_specs$naive) %>% fit(ga_panel)
        expect_warning(cal <- ga_cal(wf, revised), "1 of 24 rows", class = "fc_other_actuals")
        rows <- match(paste(cal$id, cal$date), paste(ga_last$id, ga_last$date))
        expect_equal(cal$.actual, log(ga_last$value)[rows])
        expect_no_warning(ga_cal(wf, ga_last))
    }
})

test_that("rows that the training data lacked keep the outcome of new_data", {
    missing_row <- ga_panel$id == "M1" & ga_panel$date == as.Date("2010-05-01")
    for (nm in names(ga_specs)) {
        fit <- suppressWarnings(fit(ga_specs[[nm]], value ~ date + id, ga_panel[!missing_row, ]))
        expect_warning(cal <- ga_cal(fit, ga_last), "1 of 24 rows", class = "fc_no_fitted_value")
        expect_equal(cal$.actual, ga_last$value, info = nm)
        expect_equal(which(is.na(cal$.prediction)), which(ga_last$id == "M1")[5], info = nm)
        expect_equal(cal$.type[1], "Fitted")
    }
})
