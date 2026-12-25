# `h` does not depend on the row order of sub-daily data next to a clock change

test_that("unsorted sub-daily data gives the future dates of sorted data", {
    starts <- list(
        list("2024-10-26 23:00", "Europe/Berlin", 3600),
        list("2024-03-31 01:00", "Europe/Berlin", 3600),
        list("2024-03-31 01:45", "Europe/Berlin", 900),
        list("2024-10-27 01:30", "Europe/Berlin", 1800),
        list("2024-11-02 23:00", "America/New_York", 3600),
        list("2024-10-28 12:00", "Europe/Berlin", 3600)
    )
    for (x in starts) {
        end   <- as.POSIXct(x[[1]], tz = x[[2]])
        data  <- tibble::tibble(date = end - x[[3]] * (199:0), value = 100 + sin(1:200))
        fit   <- fit(linear_reg() %>% set_engine("lm"), value ~ as.numeric(date), data = data)
        test  <- utils::tail(data, 48)
        truth <- as.numeric(end) + x[[3]] * 1:6
        orders <- list(sorted = 1:48, reversed = 48:1, swapped = c(2:1, 3:48), last_first = c(48, 1:47))
        for (nm in names(orders)) {
            cal <- fc_calibrate(fc_table(fit), test[orders[[nm]], ])
            out <- suppressMessages(fc_forecast(cal, h = 6, conf_interval = NULL))
            expect_equal(as.numeric(out$.index), truth, info = paste(x[[1]], nm))
        }
        out <- suppressMessages(fc_forecast(fc_table(fit), h = 6, actual_data = data[200:1, ]))
        expect_equal(as.numeric(out$.index[out$.key == "prediction"]), truth)
        longer <- extend_timeseries(dplyr::mutate(data[200:1, ], id = "A"), id, date, .length_future = 6)
        expect_equal(sort(as.numeric(longer$date[is.na(longer$value)])), truth)
    }
})
