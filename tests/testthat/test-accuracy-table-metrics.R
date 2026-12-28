# table_fc_accuracy() rounds the metrics wherever they stand, and not the series ids

test_that("table_fc_accuracy() rounds a metric that stands before .model_id", {
    skip_if_not_installed("gt")

    shown <- function(x, digits = 2) table_fc_accuracy(x, .round_digits = digits, .interactive = FALSE)[["_data"]]

    by_hand <- tibble::tibble(mae = 1.23456, .model_id = 1L, .model_desc = "LM", rmse = 2.34567)
    expect_equal(shown(by_hand)$mae, 1.23)
    expect_equal(shown(by_hand)$rmse, 2.35)

    data <- withr::with_seed(1, data.frame(
        store = rep(c(101.123, 101.124), each = 24),
        date  = rep(seq(as.Date("2020-01-01"), by = "month", length.out = 24), 2),
        value = 1:48 + stats::rnorm(48)
    ))
    calib <- parsnip::linear_reg() %>%
        parsnip::set_engine("lm") %>%
        parsnip::fit(value ~ date, data) %>%
        fc_table() %>%
        fc_calibrate(data, id = "store")

    global <- suppressWarnings(fc_accuracy(calib))
    moved  <- shown(dplyr::relocate(global, mae))
    expect_equal(names(moved)[1:2], c("mae", ".model_id"))
    expect_equal(moved$mae, round(global$mae, 2))

    # A metric that no package knows
    own_set <- yardstick::metric_set(yardstick::metric_tweak("season_error", yardstick::mase, m = 2))
    own     <- suppressWarnings(fc_accuracy(calib, metric_set = own_set))
    expect_equal(shown(dplyr::relocate(own, season_error))$season_error, round(own$season_error, 2))
    expect_false(shown(own)$season_error == own$season_error)

    by_id <- fc_accuracy(calib, acc_by_id = TRUE)
    for (x in list(dplyr::relocate(by_id, mae), dplyr::relocate(by_id, store), dplyr::relocate(by_id, mae, store))) {
        expect_equal(shown(x)$mae, round(by_id$mae, 2))
        expect_equal(shown(x)$store, c(101.123, 101.124))
    }

    # A metric with another name, and one that the user computed
    mae    <- round(by_id$mae, 2)
    report <- shown(dplyr::select(global, MAE = mae, .model_id, .model_desc, rmse))
    expect_equal(report$MAE, round(global$mae, 2))
    report <- shown(dplyr::mutate(global, ratio = mae / rmse, .before = 1))
    expect_equal(report$ratio, round(global$mae / global$rmse, 2))
    report <- shown(dplyr::select(by_id, MAE = mae, .model_id, .model_desc, shop = store))
    expect_equal(report$MAE, mae)
    expect_equal(report$shop, c(101.123, 101.124))
    expect_equal(shown(dplyr::select(by_id, MAE = mae, .model_id, .model_desc))$MAE, mae)
})

test_that("table_fc_accuracy() tells the ids of nested models from the metrics", {
    skip_if_not_installed("gt")

    nested <- make_nested_p1(ids = c(101.25, 102.75))
    fit    <- suppressMessages(fc_nested_fit(nested, lm_workflow_p1(extract_nested_train_split(nested))))
    acc    <- extract_nested_test_accuracy(fit)
    best   <- extract_nested_best_model_report(fc_nested_select_best(fit, metric = "rmse"))
    for (x in list(acc, best)) {
        for (moved in list(x, dplyr::relocate(x, mae), dplyr::relocate(x, mae, .after = id))) {
            shown <- table_fc_accuracy(moved, .round_digits = 0, .interactive = FALSE)[["_data"]]
            expect_equal(shown$id, c(101.25, 102.75))
            expect_equal(shown$mae, round(x$mae))
        }
        without_id <- dplyr::relocate(dplyr::select(x, -id), mae)
        shown      <- table_fc_accuracy(without_id, .round_digits = 0, .interactive = FALSE)[["_data"]]
        expect_equal(shown$mae, round(x$mae))
    }
    # A metric can have another name
    report <- dplyr::select(acc, MAE = mae, .model_id, .model_desc, shop = id)
    shown  <- table_fc_accuracy(report, .round_digits = 0, .interactive = FALSE)[["_data"]]
    expect_equal(shown$MAE, round(acc$mae))
    expect_equal(shown$shop, c(101.25, 102.75))
    # Tables with other ids
    other <- dplyr::mutate(acc, id = id + 2)
    shown <- table_fc_accuracy(dplyr::bind_rows(acc, other), .round_digits = 0, .interactive = FALSE)[["_data"]]
    expect_equal(shown$id, c(acc$id, other$id))
    # An id can have any name
    for (nm in c("_1", "store_1", "accuracy_id")) {
        renamed <- dplyr::rename(acc, !!nm := id)
        shown   <- table_fc_accuracy(renamed, .round_digits = 0, .interactive = FALSE)[["_data"]]
        expect_equal(shown[[nm]], c(101.25, 102.75))
        expect_equal(shown$mae, round(acc$mae))
    }
})
