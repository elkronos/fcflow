# Model names given as list names
#
# fc_table(), as_fc_table() and fc_nested_fit() take the names of the models
# in their lists as the descriptions (.model_desc). Models without a name keep
# the description made from the model.

mnames_data <- tibble::tibble(
    date  = seq(as.Date("2020-01-01"), by = "month", length.out = 36),
    value = round(100 + 1:36 + 3 * sin(1:36), 2)
)
mnames_train <- mnames_data[1:30, ]
mnames_test  <- mnames_data[31:36, ]

mnames_fits <- function() {
    list(
        lm = parsnip::linear_reg() %>%
            parsnip::set_engine("lm") %>%
            parsnip::fit(value ~ as.numeric(date), data = mnames_train),
        naive = naive_reg() %>%
            parsnip::set_engine("naive") %>%
            parsnip::fit(value ~ date, data = mnames_train)
    )
}

test_that("P3-3: fc_table() uses the argument names as descriptions", {

    fits <- mnames_fits()
    auto <- unname(purrr::map_chr(fits, get_model_description))

    tbl <- fc_table(`Linear trend (lm)` = fits$lm, fits$naive)
    expect_identical(tbl$.model_id, 1:2)
    expect_identical(tbl$.model_desc, c("Linear trend (lm)", auto[2]))

    # Without names, nothing changes
    tbl <- fc_table(fits$lm, fits$naive)
    expect_identical(tbl$.model_desc, auto)
    expect_null(names(tbl$.model_desc))
})

test_that("P3-3: as_fc_table() uses the list names; empty and NA names keep the description", {

    fits <- mnames_fits()
    auto <- unname(purrr::map_chr(fits, get_model_description))

    tbl <- as_fc_table(fits)
    expect_identical(tbl$.model_desc, c("lm", "naive"))
    expect_identical(tbl$.model_id, 1:2)

    tbl <- as_fc_table(stats::setNames(fits, c("", "naive")))
    expect_identical(tbl$.model_desc, c(auto[1], "naive"))

    tbl <- as_fc_table(stats::setNames(fits, c("lm", NA)))
    expect_identical(tbl$.model_desc, c("lm", auto[2]))
})

test_that("P3-3: the names reach calibration, accuracy and forecasts", {

    tbl <- as_fc_table(mnames_fits()) %>%
        fc_calibrate(new_data = mnames_test)

    expect_identical(tbl$.model_desc, c("lm", "naive"))
    # mae only: the naive forecast is constant, so rsq would warn
    acc <- fc_accuracy(tbl, metric_set = yardstick::metric_set(yardstick::mae))
    expect_identical(acc$.model_desc, c("lm", "naive"))

    fc <- fc_forecast(tbl, new_data = mnames_test, actual_data = mnames_data)
    expect_setequal(unique(fc$.model_desc), c("ACTUAL", "lm", "naive"))
})

test_that("P3-3: fc_nested_fit() uses the list names and keeps their punctuation", {

    skip_on_cran()

    nested_data <- make_nested_p1()
    train       <- extract_nested_train_split(nested_data)
    cutoff      <- max(train$date)

    fail_after <- function(x) {
        if (any(x > cutoff)) stop("prediction failed on purpose")
        as.numeric(x)
    }

    expect_warning(
        fit_tbl <- fc_nested_fit(
            nested_data,
            `Trend (lm, 1)` = lm_workflow_p1(train),
            model_list = list(lm_workflow_p1(train), failing = lm_workflow_p1(train, fail_after))
        ),
        "calibration, test_forecast"
    )

    # The unnamed model keeps the shortened description of main
    auto <- gsub("[[:punct:][:digit:][:cntrl:]]", "", get_model_description(fit_tbl$.model_tables[[1]]$.model[[2]]))
    auto <- gsub(" WITH.*$", "", auto)

    for (tbl in fit_tbl$.model_tables) {
        expect_identical(tbl$.model_id, 1:3)
        expect_identical(tbl$.model_desc, c("Trend (lm, 1)", auto, "failing"))
    }

    acc <- extract_nested_test_accuracy(fit_tbl)
    expect_setequal(unique(acc$.model_desc), c("Trend (lm, 1)", auto, "failing"))

    fcast <- extract_nested_test_forecast(fit_tbl)
    expect_setequal(unique(fcast$.model_desc), c("ACTUAL", "Trend (lm, 1)", auto))

    # The error report has integer ids and the name of the failing model
    err_tbl <- extract_nested_error_report(fit_tbl)
    expect_type(err_tbl$.model_id, "integer")
    expect_identical(unique(err_tbl$.model_id), 3L)
    expect_identical(unique(err_tbl$.model_desc), "failing")
})

test_that("P3-3: fc_nested_refit() keeps the names", {

    skip_on_cran()

    nested_data <- make_nested_p1()
    train       <- extract_nested_train_split(nested_data)

    fit_tbl <- fc_nested_fit(
        nested_data,
        model_list = list(`Trend (lm, 1)` = lm_workflow_p1(train), lm_workflow_p1(train))
    )
    auto <- fit_tbl$.model_tables[[1]]$.model_desc[2]

    refit_tbl <- fc_nested_refit(fit_tbl)

    for (tbl in refit_tbl$.model_tables) {
        expect_identical(tbl$.model_desc, c("Trend (lm, 1)", auto))
    }

    fcast <- extract_nested_future_forecast(refit_tbl)
    expect_setequal(unique(fcast$.model_desc), c("ACTUAL", "Trend (lm, 1)", auto))

    # The best model keeps its name through the selection and the refit
    best_tbl  <- fc_nested_select_best(fit_tbl, metric = "rmse")
    refit_tbl <- fc_nested_refit(best_tbl)
    for (k in seq_len(nrow(refit_tbl))) {
        expected <- best_tbl$.model_tables[[k]]$.model_desc
        expect_identical(refit_tbl$.model_tables[[k]]$.model_desc, expected)
    }
})

test_that("P3-3: parallel nested fit and refit keep the names as the sequential ones do", {

    skip_on_cran()
    skip_if_quick()

    nested_data <- make_nested_p1()
    train       <- extract_nested_train_split(nested_data)
    models      <- list(`Trend (lm, 1)` = lm_workflow_p1(train), lm_workflow_p1(train))

    run_all <- function(cores) {
        allow_par <- cores > 1
        fit_tbl <- fc_nested_fit(
            nested_data, model_list = models,
            control = control_nested_fit(allow_par = allow_par, cores = cores)
        )
        refit_tbl <- fc_nested_refit(
            fit_tbl, control = control_nested_refit(allow_par = allow_par, cores = cores)
        )
        list(
            fit   = purrr::map(fit_tbl$.model_tables, ".model_desc"),
            refit = purrr::map(refit_tbl$.model_tables, ".model_desc"),
            fcast = extract_nested_future_forecast(refit_tbl)$.model_desc
        )
    }

    res_seq <- run_all(1)
    res_par <- run_all(2)

    expect_equal(res_par, res_seq)
    expect_true(all(purrr::map_lgl(res_par$refit, function(d) d[1] == "Trend (lm, 1)")))
})
