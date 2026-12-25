# A combined ETS model ("CCC", "CCN") has no likelihood. auto_adam compares it
# by the weighted information criterion of the models in it.

aac_data <- data.frame(
    date  = seq(as.Date("1949-01-01"), by = "month", length.out = 72),
    value = as.numeric(datasets::AirPassengers)[1:72]
)
aac_new <- data.frame(date = seq(as.Date("1955-01-01"), by = "month", length.out = 3))

aac_fit <- function(engine, ...) {
    adam_reg(non_seasonal_ar = 1, ...) %>%
        parsnip::set_engine(engine) %>%
        parsnip::fit(value ~ date, aac_data)
}

test_that("auto_adam fits a combined ETS model with ARIMA orders", {
    skip_if_not_installed("smooth")

    for (model in c("CCC", "CCN")) {
        auto <- aac_fit("auto_adam", ets_model = model)
        expect_s3_class(auto$fit$models$model_1, "adamCombined")
        expect_equal(
            predict(auto, aac_new), predict(aac_fit("adam", ets_model = model), aac_new),
            info = model
        )
    }
})

test_that("auto_adam compares the distributions of a combined ETS model", {
    skip_if_not_installed("smooth")

    candidates <- c("dnorm", "dgamma")
    fits  <- lapply(candidates, function(x) aac_fit("adam", ets_model = "CCN", distribution = x))
    score <- vapply(fits, function(x) {
        model <- x$fit$models$model_1
        stats::weighted.mean(model$ICs, model$ICw)
    }, numeric(1))
    # The order of the candidates does not matter
    for (order in list(1:2, 2:1)) {
        auto <- adam_reg(non_seasonal_ar = 1, ets_model = "CCN") %>%
            parsnip::set_engine("auto_adam", distribution = !!candidates[order]) %>%
            parsnip::fit(value ~ date, aac_data)
        expect_equal(predict(auto, aac_new), predict(fits[[which.min(score)]], aac_new))
    }
})
