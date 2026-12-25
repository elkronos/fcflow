# table_fc_accuracy() rounds metrics. A numeric series id is no metric: with
# .round_digits = -1, the ids 101 and 102 both became 100.

test_that("table_fc_accuracy() does not round numeric series ids", {
    skip_if_not_installed("gt")

    data <- withr::with_seed(1, data.frame(
        store = rep(c(101.123, 101.124), each = 24),
        date  = rep(seq(as.Date("2020-01-01"), by = "month", length.out = 24), 2),
        value = 1:48 + stats::rnorm(48)
    ))
    fit <- parsnip::linear_reg() %>% parsnip::set_engine("lm") %>% parsnip::fit(value ~ date, data)
    acc <- fc_table(fit) %>%
        fc_calibrate(data, id = "store") %>%
        fc_accuracy(acc_by_id = TRUE)

    for (x in list(acc, dplyr::group_by(acc, store))) {
        shown <- table_fc_accuracy(x, .round_digits = 1, .interactive = FALSE)[["_data"]]
        expect_equal(shown$store, c(101.123, 101.124))
        expect_equal(shown$mae, round(acc$mae, 1))
    }
    # A metric with its own name in the metric set is still a metric
    named <- fc_calibrate(fc_table(fit), data, id = "store") %>%
        fc_accuracy(acc_by_id = TRUE, metric_set = yardstick::metric_set(foo = yardstick::mae))
    shown <- table_fc_accuracy(named, .round_digits = 1, .interactive = FALSE)[["_data"]]
    expect_equal(shown$store, c(101.123, 101.124))
    expect_equal(shown$mae, round(acc$mae, 1))

    # The global accuracy has no id
    global <- suppressWarnings(fc_accuracy(fc_calibrate(fc_table(fit), data, id = "store")))
    expect_null(attr(global, "fc_id_cols"))
})

test_that("table_fc_accuracy() does not round the ids of nested models", {
    skip_if_not_installed("gt")

    nested <- make_nested_p1(ids = c(101.25, 102.75))
    fit    <- suppressMessages(fc_nested_fit(nested, lm_workflow_p1(extract_nested_train_split(nested))))
    acc    <- extract_nested_test_accuracy(fit)
    best   <- extract_nested_best_model_report(fc_nested_select_best(fit, metric = "rmse"))
    for (x in list(acc, best)) {
        shown <- table_fc_accuracy(x, .round_digits = 0, .interactive = FALSE)[["_data"]]
        expect_equal(shown$id, c(101.25, 102.75))
        expect_equal(shown$mae, round(x$mae))
    }
})
