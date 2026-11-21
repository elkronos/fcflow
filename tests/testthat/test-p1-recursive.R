context("Recursive models and stored-value baselines")

# SNAIVE AND WINDOW: ROW ORDER OF NEW_DATA (P1-10) ----

p1_quarterly_panel <- function() {
    dates <- seq(as.Date("2019-01-01"), by = "quarter", length.out = 8)
    dplyr::bind_rows(
        tibble::tibble(id = "a", date = dates, value = rep(c(10, 20, 30, 40), 2)),
        tibble::tibble(id = "b", date = dates, value = rep(c(1, 2, 3, 4), 2))
    )
}

p1_quarterly_future <- function() {
    tidyr::expand_grid(
        id   = c("a", "b"),
        date = seq(as.Date("2021-01-01"), by = "quarter", length.out = 6)
    )
}

test_that("snaive and window forecasts follow each row's date within its id", {

    skip_on_cran()

    df  <- p1_quarterly_panel()
    fut <- p1_quarterly_future()

    expected <- fut %>%
        dplyr::mutate(.expected = ifelse(id == "a", 10, 1) * rep(c(1, 2, 3, 4, 1, 2), 2))

    shuffled <- expected[c(12, 1, 7, 3, 9, 5, 2, 11, 6, 4, 10, 8), ]
    desc     <- expected %>% dplyr::arrange(dplyr::desc(date))

    snaive_panel <- naive_reg(id = "id", seasonal_period = 4) %>%
        parsnip::set_engine("snaive") %>%
        fit(value ~ date + id, data = df)

    window_panel <- suppressMessages(
        window_reg(id = "id", window_size = 4) %>%
            parsnip::set_engine("window_function", window_function = function(x) x) %>%
            fit(value ~ date + id, data = df)
    )

    for (model in list(snaive_panel, window_panel)) {
        # Sorted input gives the same results as before
        expect_equal(predict(model, expected)$.pred, expected$.expected)
        expect_equal(predict(model, desc)$.pred, desc$.expected)
        expect_equal(predict(model, shuffled)$.pred, shuffled$.expected)
    }

    # Ungrouped models
    df_a  <- df %>% dplyr::filter(id == "a") %>% dplyr::select(-id)
    exp_a <- expected %>% dplyr::filter(id == "a") %>% dplyr::select(-id)
    desc_a <- exp_a %>% dplyr::arrange(dplyr::desc(date))

    snaive_single <- naive_reg(seasonal_period = 4) %>%
        parsnip::set_engine("snaive") %>%
        fit(value ~ date, data = df_a)

    window_single <- suppressMessages(
        window_reg(window_size = 4) %>%
            parsnip::set_engine("window_function", window_function = function(x) x) %>%
            fit(value ~ date, data = df_a)
    )

    for (model in list(snaive_single, window_single)) {
        expect_equal(predict(model, exp_a)$.pred, exp_a$.expected)
        expect_equal(predict(model, desc_a)$.pred, desc_a$.expected)
    }

    # Ids missing from the model still get NA
    stored <- dplyr::select(snaive_panel$fit$models$model_1, id, value)
    expect_equal(
        modeltime:::make_grouped_predictions(
            stored, tibble::tibble(id = c("a", "zz"), date = as.Date("2021-01-01")),
            id_col = "id", idx_col = "date"
        ),
        c(10, NA)
    )
})

