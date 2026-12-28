# nest_timeseries() and split_nested_timeseries() with rows in any order

d_ro   <- tibble::tibble(id = "a", date = as.Date("2020-01-01") + 0:19, value = as.numeric(1:20))
d_ro   <- dplyr::bind_rows(d_ro, dplyr::mutate(d_ro, id = "b", value = value + 100))
new_ro <- tidyr::crossing(id = c("a", "b"), date = as.Date("2020-01-21") + 0:3)
prep_ro <- function(data, ...) split_nested_timeseries(nest_timeseries(data, id, 4, ...), 4)

test_that("the most recent rows are used when the rows are not in date order", {
    want <- prep_ro(dplyr::bind_rows(d_ro, new_ro), 10)
    expect_equal(want$.actual_data[[1]]$date, d_ro$date[11:20])

    all <- dplyr::bind_rows(d_ro, new_ro)
    set.seed(1)
    orders <- list(
        dplyr::bind_rows(dplyr::arrange(d_ro, id, dplyr::desc(date)), new_ro),
        dplyr::arrange(all, id, dplyr::desc(date)),
        dplyr::arrange(all, dplyr::desc(date)),
        all[c(1, 1 + sample(nrow(all) - 1)), ]
    )
    for (data in orders) {
        got <- prep_ro(data, 10)
        expect_equal(got[order(got$id), ], want, ignore_attr = "row.names")
    }

    # Only series b is not in order, in date-times
    zoned <- dplyr::mutate(all, date = as.POSIXct(paste(date, "06:00"), tz = "America/New_York"))
    mixed <- zoned[c(which(all$id == "a"), rev(which(all$id == "b"))), ]
    expect_equal(prep_ro(mixed), prep_ro(zoned))
})

test_that("sorted data are nested as before", {
    # By date, with ties and a missing date
    data <- dplyr::arrange(dplyr::bind_rows(d_ro, new_ro), date)
    expect_identical(sort_series_by_date(list(data), list(series_number(data$id)))[[1]], data)
    ties <- tibble::tibble(date = as.Date("2020-01-01") + c(0, 0, NA, 1), value = 1:4)
    expect_identical(sort_series_by_date(list(ties)), list(ties))

    ties <- tibble::tibble(date = as.Date("2020-01-01") + c(1, 1, NA, 0), value = 1:4)
    expect_equal(sort_series_by_date(list(ties))[[1]]$value, c(3, 4, 1, 2))
})

test_that("data with several date columns are not sorted by the wrong one", {
    loaded <- dplyr::mutate(dplyr::bind_rows(d_ro, new_ro), loaded = as.Date("2021-01-01") - dplyr::row_number(), .before = 1)
    expect_no_warning(out <- prep_ro(loaded), class = "fc_series_not_sorted")
    expect_equal(out$.future_data[[1]]$date, new_ro$date[1:4])

    # The same load date in all rows does not count
    once <- dplyr::mutate(dplyr::bind_rows(d_ro, new_ro), loaded = as.Date("2021-01-01"), .before = 1)
    expect_equal(prep_ro(once[rev(seq_len(nrow(once))), ])$.future_data[[1]]$date, new_ro$date[1:4])

    set.seed(2)
    expect_warning(
        nest_timeseries(loaded[sample(nrow(loaded)), ], id, 4),
        "not in the order of any date column", class = "fc_series_not_sorted"
    )
})

test_that("data with a second date made from the first are sorted", {
    all   <- dplyr::bind_rows(d_ro, new_ro)
    all   <- dplyr::mutate(all, week = as.Date(cut(date, "week")), .after = 1)
    all$next_day <- all$date + 1
    want  <- prep_ro(all)
    set.seed(3)
    expect_no_warning(got <- prep_ro(all[c(1, 1 + sample(nrow(all) - 1)), ]), class = "fc_series_not_sorted")
    expect_equal(got[order(got$id), ], want, ignore_attr = "row.names")
    # Only one series is not in order
    expect_equal(prep_ro(all[c(which(all$id == "a"), rev(which(all$id == "b"))), ]), want)
})

test_that("a message names the date columns that contradict each other", {
    all <- dplyr::arrange(dplyr::bind_rows(d_ro, new_ro), id, dplyr::desc(date))
    all <- dplyr::mutate(all, loaded = as.Date("2021-01-01") + dplyr::row_number())
    all$value[all$date > as.Date("2020-01-20")] <- NA
    all$value[all$date < as.Date("2020-01-05")] <- NA
    expect_message(out <- nest_timeseries(all, id, 4), "order of `loaded`, but not of `date`", class = "fc_series_order")
    # Once for all series
    notes <- 0
    withCallingHandlers(split_nested_timeseries(out, 4), fc_series_order = function(m) {
        notes <<- notes + 1
        rlang::cnd_muffle(m)
    })
    expect_equal(notes, 1)
    expect_no_message(nest_timeseries(dplyr::bind_rows(d_ro, new_ro), id, 4), class = "fc_series_order")
})

test_that("data nested by hand are sorted before the split", {
    nested <- tidyr::nest(dplyr::arrange(d_ro, dplyr::desc(date)), .actual_data = -id)
    out    <- split_nested_timeseries(nested, .length_test = 4)
    expect_equal(extract_nested_test_split(out)$date, d_ro$date[17:20])
    expect_equal(extract_nested_train_split(out)$date, d_ro$date[1:16])
})
