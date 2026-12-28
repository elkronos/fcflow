# A recursive workflow predicts with its parsnip fit, so a tailor postprocessor
# would be skipped without a message.

tailor_series <- function() {
    tidyr::crossing(id = c("A", "B"), date = as.Date("2020-01-01") + 0:29) %>%
        dplyr::mutate(value = 100 + (dplyr::row_number() %% 7))
}

tailor_lag <- function(data) {
    data %>%
        dplyr::group_by(id) %>%
        dplyr::mutate(value_lag1 = dplyr::lag(value, 1)) %>%
        dplyr::ungroup()
}

tailor_workflow <- function() {
    workflows::workflow() %>%
        workflows::add_formula(value ~ value_lag1) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm"))
}

test_that("recursive() and predict() refuse workflows with a tailor postprocessor", {

    data  <- tailor_lag(tailor_series())
    train <- data %>% dplyr::filter(date <= as.Date("2020-01-26")) %>% tidyr::drop_na()
    new   <- data %>% dplyr::filter(date > as.Date("2020-01-26"))

    # Stand-in for workflows::add_tailor(), which needs workflows >= 1.2.0
    with_tailor <- function(object) {
        object$post$actions$tailor <- structure(
            list(tailor = NULL), class = c("action_tailor", "action_post", "action")
        )
        object
    }

    for (id in list(NULL, "id")) {
        tr   <- if (is.null(id)) dplyr::filter(train, .data$id == "A") else train
        nd   <- if (is.null(id)) dplyr::filter(new, .data$id == "A") else new
        tr_t <- panel_tail(tr, id, 3)
        fit  <- parsnip::fit(tailor_workflow(), tr)

        expect_error(recursive(with_tailor(fit), tailor_lag, tr_t, id = id), "tailor postprocessor")

        # A model saved by an earlier version
        rec <- recursive(fit, tailor_lag, tr_t, id = id)
        expect_error(predict(with_tailor(rec), nd), "tailor postprocessor")
        expect_no_error(predict(rec, nd))
    }
})
