# smooth finds its states by name, so a regressor named "trend", "level" or
# "seasonal" overwrote the state of the ETS part. The name of a regressor must
# not change the model.

arn_n     <- 72
arn_total <- arn_n + 6
arn_data <- function(name, second = FALSE) {
    withr::with_seed(4, {
        z     <- stats::rnorm(arn_total, 5)
        z2    <- stats::rnorm(arn_total)
        noise <- stats::rnorm(arn_total)
    })
    idx  <- seq_len(arn_total)
    data <- data.frame(
        date  = seq(as.Date("2010-01-01"), by = "month", length.out = arn_total),
        value = 200 + 0.3 * idx + 10 * sin(2 * pi * idx / 12) + 15 * z + 5 * z2 * second + noise
    )
    data[[name]] <- z
    if (second) data$other_x <- z2
    data
}
arn_fit <- function(spec, data) {
    suppressMessages(parsnip::fit(spec, value ~ ., data[seq_len(arn_n), ]))
}
arn_predict <- function(fit, data) {
    suppressMessages(predict(fit, data[-seq_len(arn_n), ])$.pred)
}

test_that("a regressor named like an ETS state does not change an ADAM model", {
    skip_if_not_installed("smooth")

    specs <- list(
        adam      = adam_reg(ets_model = "AAA") %>% parsnip::set_engine("adam"),
        optimal   = adam_reg(ets_model = "AAA") %>% parsnip::set_engine("adam", initial = "optimal"),
        auto_adam = adam_reg(ets_model = "AAA", select_order = FALSE) %>% parsnip::set_engine("auto_adam")
    )
    for (engine in names(specs)) {
        reference <- arn_predict(arn_fit(specs[[engine]], arn_data("promo")), arn_data("promo"))
        for (name in c("trend", "level", "seasonal")) {
            data <- arn_data(name)
            fit  <- arn_fit(specs[[engine]], data)
            expect_equal(arn_predict(fit, data), reference, tolerance = 1e-6, info = paste(engine, name))
            expect_true(
                paste0("xreg_", name) %in% names(fit$fit$models$model_1$initial$xreg),
                info = paste(engine, name)
            )
        }
    }
})

test_that("a regressor named like an ETS state does not change a smooth_es model", {
    skip_if_not_installed("smooth")

    spec <- exp_smoothing(error = "additive", trend = "additive", season = "additive") %>%
        parsnip::set_engine("smooth_es")
    for (second in c(FALSE, TRUE)) {
        reference <- arn_predict(arn_fit(spec, arn_data("promo", second)), arn_data("promo", second))
        for (name in c("trend", "level", "seasonal", "y")) {
            data <- arn_data(name, second)
            expect_equal(
                arn_predict(arn_fit(spec, data), data), reference,
                tolerance = 1e-6, info = paste(name, second)
            )
        }
    }
})

test_that("a regressor named outlier1 works while smooth adds outlier columns", {
    skip_if_not_installed("smooth")

    with_outliers <- function(name) {
        data <- arn_data(name)
        data$value[c(20, 50)] <- data$value[c(20, 50)] + 80
        data
    }
    spec <- adam_reg(ets_model = "AAN", outliers_treatment = "use") %>% parsnip::set_engine("adam")
    fit  <- arn_fit(spec, with_outliers("outlier1"))
    expect_true(all(c("xreg_outlier1", "outlier1") %in% colnames(fit$fit$models$model_1$data)))
    expect_equal(
        arn_predict(fit, with_outliers("outlier1")),
        arn_predict(arn_fit(spec, with_outliers("promo")), with_outliers("promo")),
        tolerance = 1e-6
    )
})

test_that("the formula engine argument refers to the original regressor names", {
    skip_if_not_installed("smooth")

    predictions <- lapply(c("promo", "trend"), function(name) {
        formula <- stats::as.formula(paste0("..y ~ log(", name, ")"))
        spec <- adam_reg(ets_model = "AAA") %>% parsnip::set_engine("adam", formula = !!formula)
        data <- arn_data(name, second = TRUE)
        arn_predict(arn_fit(spec, data), data)
    })
    expect_equal(predictions[[2]], predictions[[1]], tolerance = 1e-6)
})

test_that("a model saved without the stored regressor names still predicts", {
    skip_if_not_installed("smooth")

    data   <- arn_data("promo", second = TRUE)
    data_y <- stats::setNames(data, sub("promo", "y", names(data), fixed = TRUE))
    adam   <- adam_reg(ets_model = "AAN") %>% parsnip::set_engine("adam")
    es     <- exp_smoothing(error = "additive", trend = "additive", season = "none") %>%
        parsnip::set_engine("smooth_es")
    cases  <- list(arn_fit(adam, data), arn_fit(es, data_y))
    new    <- list(data, data_y)
    for (i in seq_along(cases)) {
        old <- cases[[i]]
        old$fit$extras$xreg_names <- NULL
        expect_equal(arn_predict(old, new[[i]]), arn_predict(cases[[i]], new[[i]]))
    }
})

test_that("safe_smooth_names() renames only reserved names and keeps names unique", {
    expect_identical(
        safe_smooth_names(c("promo", "trend", "seasonality", "xreg_trend", "seasonal2", "phi")),
        c("promo", "xreg_trend.1", "seasonality", "xreg_trend", "xreg_seasonal2", "xreg_phi")
    )
    expect_identical(safe_smooth_names(c("outlier1", "y")), c("outlier1", "y"))
    expect_identical(safe_smooth_names("outlier1", outliers = "use"), "xreg_outlier1")
    expect_identical(safe_smooth_names("y", also = "y"), "xreg_y")
    expect_length(safe_smooth_names(NULL), 0)
})
