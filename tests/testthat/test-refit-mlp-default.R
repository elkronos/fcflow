# parsnip's translate() of mlp() leaves the default of hidden_units as a number
# in the fitted model, and fails with it in the next fit

test_that("a parsnip mlp() with the default hidden_units can be refitted", {
    skip_if_not_installed("nnet")

    data <- data.frame(t = seq(-1, 1, length.out = 60))
    data$value <- data$t^2
    spec <- function(...) parsnip::mlp("regression", ...) %>% parsnip::set_engine("nnet")
    for (s in list(spec(), spec(hidden_units = 5))) {
        set.seed(1)
        refit <- suppressMessages(fc_refit(fc_table(parsnip::fit(s, value ~ t, data)), data))$.model[[1]]
        expect_s3_class(refit, "model_fit")
        expect_equal(refit$fit$n, c(1, 5, 1))
        # and once more
        expect_s3_class(fc_refit(fc_table(refit), data)$.model[[1]], "model_fit")
    }
})
