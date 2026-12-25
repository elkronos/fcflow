# An empty string is a valid id, but no element of a named vector is found by it

test_that("a recursive panel model predicts a series whose id is an empty string", {
    run <- function(ids) {
        data <- do.call(rbind, lapply(1:2, function(k) data.frame(
            id    = ids[k],
            date  = seq(as.Date("2018-01-01"), by = "month", length.out = 42),
            value = c(100 * k + 1:36 + 10 * sin(1:36 * pi / 6), rep(NA, 6))
        )))
        lags <- function(data) {
            data %>% dplyr::group_by(id) %>% dplyr::mutate(lag1 = dplyr::lag(value)) %>% dplyr::ungroup()
        }
        full  <- lags(data)
        train <- full[!is.na(full$value) & !is.na(full$lag1), ]
        model <- parsnip::linear_reg() %>%
            parsnip::set_engine("lm") %>%
            parsnip::fit(value ~ lag1, train) %>%
            recursive(id = "id", transform = lags, train_tail = panel_tail(train, id, 1))
        predict(model, full[is.na(full$value), ])$.pred
    }
    expected <- run(c("A", "B"))
    expect_false(anyNA(expected))
    expect_equal(run(c("", "B")), expected)
    expect_equal(run(c("A", "")), expected)
})
