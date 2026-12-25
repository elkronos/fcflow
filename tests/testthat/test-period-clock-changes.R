# Seasonal periods of series that pass a clock change

rows_per <- function(idx, phrase = "auto") {
    suppressMessages(parse_period_from_index(tibble::tibble(date = idx), phrase))
}

test_that("a fixed interval keeps its period over a clock change", {
    for (start in c("2023-10-27", "2023-10-28", "2023-03-24", "2023-03-25")) for (hours in c(0.25, 0.5, 1, 2, 3, 4, 6, 8)) {
        for (phase in seq(0, ceiling(hours) - 1)) {
            idx <- as.POSIXct(start, tz = "Europe/Berlin") + 3600 * (phase + hours * seq(0, 21 * 24 / hours - 1))
            expect_equal(rows_per(idx[seq_len(72 / hours)], "1 day"), 24 / hours)
            expect_equal(rows_per(idx, "1 week"), 168 / hours)
        }
    }
})

test_that("readings at local clock times keep their period over a clock change", {
    for (start in c("2023-10-27", "2023-03-24")) for (by in c(4, 6, 12)) {
        days <- rep(as.Date(start) + 0:3, each = 24 / by)
        idx  <- as.POSIXct(paste(days, sprintf("%02d:00", seq(0, 23, by))), tz = "Europe/Berlin")
        expect_equal(rows_per(idx, "1 day"), 24 / by)
    }
    # 02:00 does not exist on the day of the change
    idx <- as.POSIXct("2023-03-20", tz = "Europe/Berlin") + 7200 * 0:95
    idx <- idx[idx < as.POSIXct("2023-03-26", tz = "Europe/Berlin")]
    idx <- c(idx, as.POSIXct(paste("2023-03-26", sprintf("%02d:00", c(0, 3, 2 * 2:11))), tz = "Europe/Berlin"), idx[1:12] + 86400 * 7 - 3600)
    expect_equal(rows_per(idx, "1 week"), 84)
})

test_that("hours that a series never has do not move over a clock change", {
    for (start in c("2023-03-20", "2023-10-23")) {
        idx <- as.POSIXct(start, tz = "Europe/Berlin") + 3600 * 0:239
        idx <- idx[as.POSIXlt(idx)$hour < 21]
        expect_equal(rows_per(idx, "1 day"), 21)
        expect_equal(rows_per(idx, "1 week"), 147)
    }
})

test_that("complete months at local midnight keep a year of 12", {
    for (tz in c("Europe/Berlin", "America/New_York")) for (month in c(1:3, 7, 11)) {
        months <- seq(as.Date(sprintf("2018-%02d-01", month)), by = "month", length.out = 36)
        idx    <- as.POSIXct(paste(months), tz = tz)
        for (n in c(12, 14:24, 36)) expect_equal(rows_per(idx[seq_len(n)], "1 year"), 12)
        expect_equal(rows_per(idx, "auto"), 12)
    }
})
