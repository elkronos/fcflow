# A model for the occurrence of demand took a known outcome in a row with a missing
# regressor for a period without demand. With multiplicative errors the level then
# took the wrong scale, and the forecasts were off by 5 to 25%.

omr_n    <- 84
omr_data <- function(season = 0, zeros = integer()) {
    withr::with_seed(1, {
        n     <- omr_n + 12
        x     <- stats::rnorm(n, 10, 1.5)
        value <- 200 * (1 + season * sinpi(seq_len(n) / 6)) * exp(0.05 * (x - 10) + stats::rnorm(n, 0, 0.02))
    })
    value[zeros] <- 0
    data.frame(date = seq(as.Date("2015-01-01"), by = "month", length.out = n), x = x, value = value)
}
omr_quiet <- function(expr) suppressWarnings(suppressMessages(expr))
omr_fit   <- function(spec, data, missing = integer()) {
    train <- data[seq_len(omr_n), ]
    train$x[missing] <- NA
    omr_quiet(parsnip::fit_xy(spec, train[c("date", "x")], train$value))
}
omr_forecast <- function(fit, data) omr_quiet(predict(fit, data[-seq_len(omr_n), ]))$.pred
omr_spec <- function(model, engine = "adam", probability = "fixed", period = 1) {
    adam_reg(
        ets_model = model, probability_model = probability, seasonal_period = period, select_order = FALSE
    ) %>% parsnip::set_engine(engine)
}
# The outcome that the model was fitted to
omr_used <- function(fit) as.numeric(greybox::actuals(fit$fit$models$model_1))

test_that("a missing regressor does not bias a model with an occurrence part", {
    skip_if_not_installed("smooth")

    missing <- c(20, 41, 63, 84)
    for (engine in c("adam", "auto_adam")) for (model in c("MNN", "MNM", "ANN")) {
        seasonal <- model == "MNM"
        data     <- omr_data(season = if (seasonal) 0.2 else 0)
        for (probability in if (engine == "adam") c("fixed", "odds-ratio", "direct") else "fixed") {
            spec     <- omr_spec(model, engine, probability, if (seasonal) 12 else 1)
            fit      <- omr_fit(spec, data, missing)
            forecast <- omr_forecast(fit, data)
            info     <- paste(engine, model, probability)
            actual   <- data$value[-seq_len(omr_n)]
            expect_lt(mean(abs(forecast / actual - 1)), 0.03, label = info)
            expect_lt(abs(mean(forecast / omr_forecast(omr_fit(spec, data), data)) - 1), 0.01, label = info)
            expect_true(all(omr_used(fit) > 0), info = info)
            expect_identical(which(is.na(fit$fit$data$.fitted)), as.integer(missing), info = info)
        }
    }
})

test_that("many missing regressors keep their effect", {
    skip_if_not_installed("smooth")

    data    <- omr_data()
    missing <- withr::with_seed(5, sample(2:omr_n, 25))
    effect  <- omr_fit(omr_spec("MNN"), data, missing)$fit$models$model_1$initial$xreg
    expect_equal(unname(effect), 0.05, tolerance = 0.1)
})

test_that("periods without demand stay without demand", {
    skip_if_not_installed("smooth")

    zeros   <- seq(4, omr_n, 9)
    data    <- omr_data(zeros = zeros)
    missing <- c(13, 30, 31, 50, 67)
    fit     <- omr_fit(omr_spec("ANN"), data, missing)
    used    <- omr_used(fit)
    expect_identical(which(used == 0), as.integer(zeros))
    expect_true(all(used[c(30, 50)] > 150))
    expect_lt(abs(mean(omr_forecast(fit, data) / omr_forecast(omr_fit(omr_spec("ANN"), data), data)) - 1), 0.02)

    # A selection by smooth keeps them too
    spec <- adam_reg(
        ets_model = "ANN", probability_model = "fixed", seasonal_period = 1, select_order = TRUE,
        non_seasonal_ar = 1, non_seasonal_differences = 0, non_seasonal_ma = 0
    ) %>% parsnip::set_engine("adam")
    expect_identical(which(omr_used(omr_fit(spec, data, missing)) == 0), as.integer(zeros))
})

test_that("a series with little demand uses the known outcome", {
    skip_if_not_installed("smooth")

    data <- omr_data(zeros = setdiff(seq_len(omr_n), c(20, 45, 70)))
    fit  <- omr_fit(omr_spec("ANN"), data, c(45, 46))
    used <- omr_used(fit)
    expect_identical(which(used > 0), c(20L, 45L, 70L))
    expect_false(anyNA(omr_forecast(fit, data)))
})
