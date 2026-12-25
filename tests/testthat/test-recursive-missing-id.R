missing_id_data <- function(type) {
    ids  <- c("A", "B", NA)
    data <- tidyr::crossing(id = ids, date = as.Date("2020-01-01") + 0:29) %>%
        dplyr::mutate(value = 50 + sin(dplyr::row_number()))
    data$id <- switch(
        type,
        character = data$id,
        factor    = factor(data$id),
        numeric   = unname(c(A = 1, B = 2)[data$id])
    )
    missing_id_lag(data)
}

missing_id_lag <- function(data) {
    data %>%
        dplyr::group_by(id) %>%
        dplyr::mutate(l1 = dplyr::lag(value, 1)) %>%
        dplyr::ungroup()
}

test_that("a missing id in new_data of a recursive panel gives a clear error", {

    spec <- parsnip::linear_reg() %>% parsnip::set_engine("lm")

    for (type in c("character", "factor", "numeric")) {

        data  <- missing_id_data(type)
        train <- data %>% dplyr::filter(date <= as.Date("2020-01-27")) %>% tidyr::drop_na(l1)
        new   <- data %>% dplyr::filter(date > as.Date("2020-01-27"))
        only  <- dplyr::filter(new, is.na(id))
        known <- dplyr::filter(new, !is.na(id))
        tails <- list(panel_tail(train, id, 3), dplyr::filter(panel_tail(train, id, 3), !is.na(id)))

        fits <- list(
            parsnip::fit(spec, value ~ l1, data = train),
            workflows::workflow() %>%
                workflows::add_formula(value ~ l1) %>%
                workflows::add_model(spec) %>%
                parsnip::fit(train)
        )

        for (fit in fits) {
            preds <- lapply(tails, function(tail) {
                rec <- recursive(fit, missing_id_lag, tail, id = "id")
                expect_error(predict(rec, new), "`id` of `new_data` is missing \\(NA\\) in 3 rows")
                expect_error(predict(rec, only), "`id` of `new_data` is missing \\(NA\\) in 3 rows")
                expect_error(predict(rec, only[1, ]), "`id` of `new_data` is missing \\(NA\\) in 1 row\\.")

                # Missing ids in the training data and the tail do no harm
                expect_no_warning(ret <- predict(rec, known)$.pred)
                ret
            })
            expect_false(anyNA(preds[[1]]))
            expect_equal(preds[[1]], preds[[2]])
        }
    }
})
