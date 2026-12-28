# glm() stores the formula `value ~ .` with its dot. A refit then took the new
# columns of the data as predictors.

rdf_data <- withr::with_seed(1, data.frame(
    date  = seq(as.Date("2015-01-01"), by = "month", length.out = 60),
    t     = 1:60,
    g     = factor(rep(c("a", "b", "c"), 20)),
    value = 100 + 1:60 + stats::rnorm(60)
))
rdf_fit <- function(formula, data = rdf_data, engine = "glm") {
    parsnip::linear_reg() %>% parsnip::set_engine(engine) %>% parsnip::fit(formula, data)
}
rdf_refit <- function(fit, data) {
    suppressMessages(fc_refit(fc_table(fit), data))$.model[[1]]
}

test_that("the refit of a glm with a dot formula keeps its predictors", {
    fit      <- rdf_fit(value ~ .)
    new_data <- rdf_data
    new_data$orders <- new_data$value

    refit <- rdf_refit(fit, new_data)
    expect_identical(names(coef(refit$fit)), names(coef(fit$fit)))
    expect_equal(coef(refit$fit), coef(rdf_refit(rdf_fit(value ~ ., engine = "lm"), new_data)$fit))

    # A predictor that is gone is an error, as for lm
    utils::capture.output(gone <- suppressMessages(fc_refit(fc_table(fit), rdf_data[c("date", "t", "value")])))
    expect_null(gone$.model[[1]])
})

test_that("transformed terms and offsets of a glm formula stay", {
    new_data        <- rdf_data
    new_data$orders <- new_data$value
    for (formula in list(
        log(value) ~ . - g, value ~ . + I(t^2) + offset(t / 10), value ~ poly(t, 2) + g, log(value) ~ t
    )) {
        fit   <- rdf_fit(formula)
        refit <- rdf_refit(fit, new_data)
        expect_equal(coef(refit$fit), coef(fit$fit), info = deparse(formula))
        expect_equal(predict(refit, rdf_data), predict(fit, rdf_data), info = deparse(formula))
    }
    # A formula without a dot is returned as it was written
    expect_equal(pull_parsnip_preprocessor(rdf_fit(value ~ poly(t, 2) + g)), value ~ poly(t, 2) + g, ignore_attr = TRUE)
})

test_that("a logistic glm keeps its predictors", {
    data    <- rdf_data[c("t", "g")]
    data$up <- factor(rep(c("no", "yes"), 30))
    fit     <- parsnip::logistic_reg() %>% parsnip::set_engine("glm") %>% parsnip::fit(up ~ ., data)
    expect_equal(pull_parsnip_preprocessor(fit), up ~ t + g, ignore_attr = TRUE)
})
