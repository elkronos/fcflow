# In-sample calibration after fc_refit() when the recipe changes the dates. The
# recipe keeps the data that it was made with, not the refit data.

rd_panel <- withr::with_seed(3, dplyr::bind_rows(lapply(1:2, function(i) {
    tibble::tibble(
        id = c("a", "b")[i], date = as.Date("2020-01-01") + 0:99, x = rnorm(100),
        value = round(1000 * i + cumsum(rnorm(100)), 3)
    )
})))
rd_first <- dplyr::filter(rd_panel, date <= as.Date("2020-02-29"))
rd_train <- dplyr::filter(rd_panel, date <= as.Date("2020-04-04"))
rd_late  <- dplyr::filter(rd_panel, date > as.Date("2020-04-02"))
rd_naive <- naive_reg(id = "id") %>% set_engine("naive")

rd_fit <- function(change, spec = rd_naive, data = rd_first) {
    rec <- recipes::recipe(value ~ ., data) %>%
        recipes::step_mutate(date = lubridate::floor_date(date, "month"))
    workflows::workflow() %>% workflows::add_recipe(change(rec)) %>% workflows::add_model(spec) %>% fit(data)
}
rd_refit <- function(wf, data = rd_train) suppressWarnings(suppressMessages(fc_refit(fc_table(wf), data)))
# The calibration data without the warning about refit data
rd_cal <- function(tbl, data, id = "id") {
    withCallingHandlers(
        fc_calibrate(tbl, data, id = id)$.calibration_data[[1]],
        warning = function(w) if (grepl("fall within the data passed", conditionMessage(w))) rlang::cnd_muffle(w)
    )
}
rd_desc <- function(...) function(rec) recipes::step_arrange(rec, dplyr::desc(date), ...)

# The value of the row before, and of the last training row after the training data
rd_lagged <- function(data) {
    out <- data %>% dplyr::group_by(id) %>%
        dplyr::mutate(p = dplyr::lag(value), last = value[date == as.Date("2020-04-04")]) %>% dplyr::ungroup()
    ifelse(out$date > as.Date("2020-04-04"), out$last, out$p)
}
rd_expect <- function(data) {
    expected <- dplyr::mutate(rd_panel, p = rd_lagged(rd_panel))
    dplyr::semi_join(expected, data, by = c("id", "date"))
}

test_that("training rows in the last changed date get their fitted values after a refit", {
    changes <- list(
        identity, rd_desc(skip = FALSE), rd_desc(skip = TRUE),
        function(rec) recipes::step_rename(rec, ds = date) %>% recipes::step_arrange(dplyr::desc(ds), skip = FALSE)
    )
    for (change in changes) {
        refit <- rd_refit(rd_fit(change))
        for (data in list(
            dplyr::filter(rd_train, date > as.Date("2020-04-02")),
            rd_late,
            dplyr::filter(rd_panel, date > as.Date("2020-04-04")),
            dplyr::filter(rd_panel, date > as.Date("2020-02-19"))
        )) {
            expect_no_warning(cal <- rd_cal(refit, data))
            expected <- rd_expect(data)
            # Sorted in reverse, the row before the first one of a month is in another month
            rows <- match(paste(cal$id, cal$.actual), paste(expected$id, expected$value))
            day1 <- lubridate::day(expected$date)[rows] == 1
            expect_false(anyNA(rows))
            expect_equal(cal$.prediction[!day1], expected$p[rows][!day1])
        }
    }
})

test_that("the order of the refit data does not matter", {
    shuffled <- rd_train[withr::with_seed(1, sample(nrow(rd_train))), ]
    refit    <- rd_refit(rd_fit(rd_desc(skip = FALSE)), shuffled)
    stored   <- refit$.model[[1]]$fit$fit$fit$data
    expect_no_warning(cal <- rd_cal(refit, rd_late))
    after    <- match(cal$.actual, rd_late$value[rd_late$date > as.Date("2020-04-04")])
    expect_equal(cal$.prediction[is.na(after)], stored$.fitted[match(cal$.actual[is.na(after)], stored$.actual)])
    expect_equal(dplyr::n_distinct(cal$.prediction[!is.na(after)]), 2)
})

test_that("a workflow fitted on other data than its recipe warns about possible training rows", {
    for (change in list(identity, rd_desc(skip = FALSE))) {
        wf <- fit(rd_fit(change), rd_train)
        for (data in list(rd_late, dplyr::filter(rd_train, date > as.Date("2020-04-02")))) {
            expect_warning(
                rd_cal(suppressMessages(fc_table(wf)), data),
                paste(nrow(data), "of", nrow(data), "rows"), class = "fc_possible_training_rows"
            )
        }
        expect_no_warning(cal <- rd_cal(suppressMessages(fc_table(wf)), dplyr::filter(rd_panel, date > as.Date("2020-04-04"))))
        expect_equal(dplyr::n_distinct(cal$.prediction), 2)
    }
})

test_that("new rows whose outcome equals a training value by chance give no warning", {
    late <- dplyr::filter(rd_panel, date > as.Date("2020-04-04"))
    for (values in list(rep(c(1, 2, 3, 2, 1), length.out = 200), withr::with_seed(1, rpois(200, 2)), rep(5, 200))) {
        counts <- function(data) dplyr::mutate(data, value = values[match(paste(id, date), paste(rd_panel$id, rd_panel$date))])
        for (made in list(head(rd_train), rd_panel, rd_train[withr::with_seed(1, sample(nrow(rd_train))), ])) {
            wf <- fit(rd_fit(identity, data = counts(made)), counts(rd_train))
            expect_no_warning(rd_cal(suppressMessages(fc_table(wf)), counts(late)), class = "fc_possible_training_rows")
        }
    }
    # Many series: some new outcomes are in the training data, but not most of them
    many <- withr::with_seed(1, tidyr::expand_grid(id = sprintf("s%02d", 1:40), date = unique(rd_panel$date)) %>%
        dplyr::mutate(x = 0, value = rpois(dplyr::n(), 100)))
    wf   <- fit(rd_fit(identity, data = head(many)), dplyr::filter(many, date <= as.Date("2020-04-04")))
    expect_no_warning(
        rd_cal(suppressMessages(fc_table(wf)), dplyr::filter(many, date > as.Date("2020-04-04"))),
        class = "fc_possible_training_rows"
    )
})

test_that("a single series gets its fitted value after a refit", {
    one   <- tibble::tibble(date = as.Date("2024-01-29") + 28 * 0:14, value = withr::with_seed(1, round(rnorm(15), 4)))
    wf    <- rd_fit(identity, naive_reg() %>% set_engine("naive"), one[1:8, ])
    last  <- one[one$date == as.Date("2024-12-02"), ]
    refit <- rd_refit(wf, dplyr::filter(one, date <= last$date))
    expect_no_warning(cal <- rd_cal(refit, last, id = NULL))
    expect_equal(cal$.prediction, one$value[which(one$date == last$date) - 1])
    after <- one[which(one$date == last$date) + 1, ]
    cal   <- suppressWarnings(rd_cal(refit, after, id = NULL), classes = "fc_forecast_dates")
    expect_equal(cal$.prediction, last$value)
    bare <- suppressMessages(fc_table(fit(wf, dplyr::filter(one, date <= last$date))))
    expect_warning(
        suppressWarnings(rd_cal(bare, last, id = NULL), classes = "fc_forecast_dates"),
        class = "fc_possible_training_rows"
    )
})

test_that("the refit data is found in combined tables and kept only when it is needed", {
    first  <- rd_refit(rd_fit(identity), dplyr::filter(rd_train, date < as.Date("2020-04-03")))
    both   <- suppressMessages(combine_fc_tables(first, rd_refit(rd_fit(rd_desc(skip = FALSE)))))
    cal    <- suppressWarnings(fc_calibrate(both, rd_late, id = "id"))$.calibration_data
    last   <- function(cal) dplyr::n_distinct(cal$.prediction)
    expect_equal(purrr::map_int(cal, last), c(2, 6))

    kept  <- function(wf) attr(rd_refit(wf), "fc_refit")$training_rows
    expect_equal(kept(rd_fit(identity)), rd_train)
    rec   <- recipes::recipe(value ~ ., rd_first) %>% recipes::step_log(value)
    plain <- workflows::workflow() %>% workflows::add_recipe(rec) %>% workflows::add_model(rd_naive) %>% fit(rd_first)
    expect_null(kept(plain))
    expect_null(kept(rd_fit(identity, linear_reg() %>% set_engine("lm"))))
})

test_that("resamples with whole-number outcomes give no warning about training rows", {
    counts <- dplyr::mutate(rd_panel, value = rep(1:3, length.out = 200))
    wf     <- rd_fit(identity, data = counts)
    cv     <- suppressMessages(timetk::time_series_cv(
        counts, date_var = date, assess = 5, skip = 5, initial = 60, cumulative = TRUE, slice_limit = 2
    ))
    expect_no_warning(fc_calibrate(suppressMessages(fc_table(wf)), cv, id = "id"), class = "fc_possible_training_rows")
})

test_that("training rows get their fitted values when the recipe drops rows by their outcome", {
    counts <- dplyr::mutate(rd_panel, value = withr::with_seed(5, rpois(200, 40)))
    counts$value[c(20, 95, 170)] <- NA
    train  <- dplyr::filter(counts, date <= as.Date("2020-04-04"))
    first  <- dplyr::filter(counts, date <= as.Date("2020-02-29"))
    drops  <- list(
        list(function(rec) recipes::step_naomit(rec, recipes::all_outcomes(), skip = TRUE), function(v) !is.na(v)),
        list(function(rec) recipes::step_filter(rec, value < 45), function(v) !is.na(v) & v < 45)
    )
    for (drop in drops) for (sorted in c(FALSE, TRUE)) {
        change <- function(rec) {
            rec <- drop[[1]](rec)
            if (sorted) recipes::step_arrange(rec, dplyr::desc(date), skip = FALSE) else rec
        }
        kept     <- dplyr::filter(train, drop[[2]](value))
        expected <- kept %>% dplyr::group_by(id) %>%
            dplyr::mutate(p = dplyr::lag(value), final = dplyr::last(value)) %>% dplyr::ungroup()
        finals   <- dplyr::distinct(expected, id, final)
        for (tbl in list(rd_refit(rd_fit(change, data = first), train), suppressMessages(fc_table(rd_fit(change, data = train))))) {
            # From the second row of the month: sorted, the first one follows another month
            last <- expected %>% dplyr::filter(date >= as.Date("2020-04-01")) %>%
                dplyr::group_by(id) %>% dplyr::slice(-1) %>% dplyr::ungroup()
            expect_no_warning(cal <- rd_cal(tbl, dplyr::select(last, -p, -final)))
            expect_equal(sort(paste(cal$id, cal$.actual, cal$.prediction)), sort(paste(last$id, last$value, last$p)))

            new <- dplyr::filter(counts, date > as.Date("2020-04-04"))
            expect_no_warning(cal <- rd_cal(tbl, new))
            expect_equal(cal$.prediction, finals$final[match(cal$id, finals$id)])
        }
    }
})

test_that("a recipe that draws its training rows warns about possible training rows", {
    counts <- dplyr::mutate(rd_panel, value = withr::with_seed(5, rpois(200, 40)))
    change <- function(rec) recipes::step_sample(rec, size = 0.9, skip = TRUE)
    train  <- dplyr::filter(counts, date <= as.Date("2020-04-04"))
    tables <- withr::with_seed(1, list(
        rd_refit(rd_fit(change, data = dplyr::filter(counts, date <= as.Date("2020-02-29"))), train),
        suppressMessages(fc_table(rd_fit(change, data = train)))
    ))
    for (tbl in tables) {
        expect_warning(
            rd_cal(tbl, dplyr::filter(counts, date > as.Date("2020-04-02"))),
            "4 of 14 rows", class = "fc_possible_training_rows"
        )
        expect_no_warning(
            rd_cal(tbl, dplyr::filter(counts, date > as.Date("2020-04-04"))), class = "fc_possible_training_rows"
        )
    }
})
