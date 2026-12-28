# Calibrated models that cannot get intervals give a warning instead of NA alone

ni_m750 <- timetk::m4_monthly %>% dplyr::filter(id == "M750") %>%
    dplyr::mutate(id = as.character(id)) %>% dplyr::select(id, date, value)
ni_train <- utils::head(ni_m750, -30)
ni_test  <- utils::tail(ni_m750, 30)
ni_next  <- dplyr::mutate(utils::tail(ni_m750, 6), date = seq(max(date) + 1, by = "month", length.out = 6), value = NULL)
ni_fit   <- fit(linear_reg() %>% set_engine("lm"), value ~ date, data = ni_train)
ni_table <- function(data, id = NULL, model_id = 1L) {
    out <- suppressWarnings(fc_calibrate(fc_table(ni_fit), data, id = id))
    dplyr::mutate(out, .model_id = model_id)
}
ni_cv <- suppressMessages(timetk::time_series_cv(
    ni_m750, date_var = date, assess = 12, skip = 6, cumulative = TRUE, slice_limit = 5
))
# Which models have intervals, by .model_id
has_intervals <- function(fcast) c(tapply(!is.na(fcast$.conf_lo), fcast$.model_id, all))

test_that("normal_by_horizon names the models calibrated on one test set", {
    for (id in list(NULL, "id")) {
        by_id <- !is.null(id)
        mixed <- list(
            dplyr::bind_rows(ni_table(ni_cv, id), ni_table(ni_test, id, 2L)),
            dplyr::bind_rows(ni_table(ni_test, id, 2L), ni_table(ni_cv, id))
        )
        for (tbl in mixed) {
            seen <- character()
            fcast <- withCallingHandlers(
                fc_forecast(tbl, new_data = ni_next, conf_method = "normal_by_horizon", conf_by_id = by_id),
                warning = function(w) {
                    seen <<- c(seen, class(w)[1])
                    if (inherits(w, "fc_no_interval_data")) expect_match(conditionMessage(w), "one test set: model 2.", fixed = TRUE)
                    rlang::cnd_muffle(w)
                }
            )
            expect_equal(seen, "fc_no_interval_data")
            expect_equal(has_intervals(fcast), c("1" = TRUE, "2" = FALSE))
            # The other methods take the test set residuals
            expect_no_warning(fcast <- fc_forecast(tbl, new_data = ni_next, conf_by_id = by_id))
            expect_equal(has_intervals(fcast), c("1" = TRUE, "2" = TRUE))
        }
    }
})

test_that("a calibration without rows gives a warning with the forecast", {
    for (method in c("conformal_default", "conformal_split")) {
        for (id in list(NULL, "id")) {
            tbl <- dplyr::bind_rows(ni_table(ni_test, id), ni_table(ni_test[0, ], id, 2L))
            for (rows in list(1:2, 2)) {
                expect_warning(
                    fcast <- fc_forecast(tbl[rows, ], new_data = ni_next, conf_method = method, conf_by_id = !is.null(id)),
                    "no rows, so intervals are NA for: model 2.", fixed = TRUE, class = "fc_no_interval_data"
                )
                expect_false(has_intervals(fcast)[["2"]])
            }
            expect_no_warning(fc_forecast(tbl[1, ], new_data = ni_next, conf_method = method, conf_by_id = !is.null(id)))
            expect_no_warning(fc_forecast(tbl[2, ], new_data = ni_next, conf_interval = NULL))
        }
    }
})
