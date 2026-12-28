# Each argument must reach the engine: the model equals a direct call of the engine
# with the argument, and differs from the model without it.

eae_quiet <- function(expr) suppressWarnings(suppressMessages(expr))
eae_n     <- 60
eae_data  <- withr::with_seed(3, {
    data <- data.frame(date = seq(as.Date("2000-01-01"), by = "month", length.out = eae_n))
    for (k in 1:4) data[[paste0("x", k)]] <- stats::rnorm(eae_n)
    data$value <- 50 + stats::rnorm(eae_n) + 0.33 * data$x1 + 0.3 * data$x2
    data
})

# ADAM ----

eae_adam_spec <- function(engine, ...) {
    if (engine == "auto_adam") {
        adam_reg(ets_model = "ANN", seasonal_period = 1, select_order = FALSE, ...) %>%
            parsnip::set_engine("auto_adam")
    } else {
        adam_reg(ets_model = "ANN", seasonal_period = 1, ...) %>%
            parsnip::set_engine("adam")
    }
}

for (engine in c("adam", "auto_adam")) {
    test_that(paste("the main arguments of adam_reg() reach smooth:", engine), {
        skip_if_not_installed("smooth")

        outlier <- eae_data
        outlier$value[30] <- outlier$value[30] + 3
        cases <- list(
            list(args = list(loss = "MAE"), direct = list(loss = "MAE")),
            list(args = list(distribution = "dlaplace"), direct = list(distribution = "dlaplace")),
            list(args = list(regressors_treatment = "select"), direct = list(regressors = "select")),
            list(
                args   = list(outliers_treatment = "use", outliers_ci = 0.9),
                direct = list(outliers = "use", level = 0.9),
                # differs from the default level, not only from no treatment
                base   = list(outliers_treatment = "use"),
                data   = outlier
            ),
            # AICc keeps more regressors than BIC
            list(
                args   = list(regressors_treatment = "select", information_criteria = "BIC"),
                direct = list(regressors = "select", ic = "BIC"),
                base   = list(regressors_treatment = "select")
            )
        )
        fit <- function(args, data) {
            spec  <- do.call(eae_adam_spec, c(list(engine), args))
            model <- eae_quiet(parsnip::fit(spec, value ~ ., data))
            as.numeric(model$fit$models$model_1$fitted)
        }
        default <- fit(list(), eae_data)
        for (case in cases) {
            info <- paste(names(case$args), collapse = " + ")
            data <- case$data %||% eae_data
            direct <- eae_quiet(do.call(smooth::adam, c(
                list(data = data[c("value", paste0("x", 1:4))], model = "ANN", lags = 1),
                case$direct
            )))
            fitted <- fit(case$args, data)
            base   <- if (is.null(case$base)) default else fit(case$base, data)
            expect_equal(fitted, as.numeric(direct$fitted), tolerance = 1e-4, info = info)
            expect_gt(max(abs(fitted - base)), 0.01, label = info)
        }
    })
}

# XGBOOST ----

# Sampling uses random numbers, so these tests read what xgboost stored. xgboost 3
# keeps it in attributes and earlier versions in the elements of the model.
eae_stored <- function(boost, name) attr(boost, name) %||% boost[[name]]

for (engine in c("arima_xgboost", "auto_arima_xgboost", "prophet_xgboost")) {
    test_that(paste("mtry, stop_iter and validation reach xgboost:", engine), {
        skip_if_not_installed("xgboost")
        if (engine == "prophet_xgboost") skip_if_not_installed("prophet")

        boost <- function(..., trees = 40, engine_args = list()) {
            spec <- if (engine == "prophet_xgboost") {
                prophet_boost(trees = trees, ...)
            } else {
                arima_boost(seasonal_period = 1, trees = trees, ...)
            }
            spec <- rlang::inject(parsnip::set_engine(spec, engine, !!!engine_args))
            withr::with_seed(9, eae_quiet(parsnip::fit(spec, value ~ ., eae_data)))$fit$models$model_2
        }
        boosted <- function(model) xgboost_predict(model, eae_data[paste0("x", 1:4)])

        # One of the four regressors for each split
        sampled <- boost(mtry = 1, trees = 5)
        expect_equal(eae_stored(sampled, "params")$colsample_bynode, 1 / 4)
        expect_gt(max(abs(boosted(sampled) - boosted(boost(trees = 5)))), 0.05)

        # The error comes from the rows that are held out, so it stops falling.
        # The error of the training rows falls in every iteration.
        held_out  <- eae_stored(boost(engine_args = list(validation = 0.3)), "evaluation_log")
        train_log <- eae_stored(boost(), "evaluation_log")
        expect_equal(nrow(held_out), 40)
        expect_gt(held_out[[2]][40], 5 * train_log[[2]][40])

        # Training stops after two iterations without improvement
        stopped <- eae_stored(boost(stop_iter = 2, engine_args = list(validation = 0.3)), "evaluation_log")
        expect_lt(nrow(stopped), 40)
        expect_equal(which.min(stopped[[2]]), nrow(stopped) - 2)
    })
}

# PROPHET ----

test_that("the regressor arguments of the prophet engine reach prophet", {
    skip_if_not_installed("prophet")

    data       <- eae_data[c("date", "value", "x1")]
    data$x1    <- 5 * data$x1
    data$value <- data$value * (1 + 0.05 * data$x1) + seq_len(eae_n)

    small <- list(regressors.prior.scale = 1e-3)
    cases <- list(
        list(args = small, base = list()),
        list(args = list(regressors.mode = "multiplicative"), base = list()),
        # Without standardizing, the scale of the regressor changes its prior
        list(args = c(small, regressors.standardize = FALSE), base = small)
    )
    fitted <- function(args) {
        spec <- rlang::inject(parsnip::set_engine(prophet_reg(), "prophet", !!!args))
        eae_quiet(parsnip::fit(spec, value ~ ., data))$fit$data$.fitted
    }
    for (case in cases) {
        info      <- paste(names(case$args), collapse = " + ")
        regressor <- stats::setNames(case$args, sub("^regressors[.]", "", names(case$args)))
        # The prior scale that fcflow documents as its default
        regressor <- utils::modifyList(list(prior.scale = 1e4), regressor)
        frame     <- data.frame(ds = data$date, y = data$value, x1 = data$x1)
        direct    <- do.call(prophet::add_regressor, c(list(prophet::prophet(), "x1"), regressor))
        direct    <- eae_quiet(prophet::fit.prophet(direct, frame))

        model <- fitted(case$args)
        expect_equal(model, stats::predict(direct, frame)$yhat, tolerance = 1e-3, info = info)
        expect_gt(max(abs(model - fitted(case$base))), 0.5, label = info)
    }
})
