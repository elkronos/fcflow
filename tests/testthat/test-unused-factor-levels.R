# Regressors that are factors with declared levels without training rows

set.seed(1)
level_values <- sample(c("a", "b"), 60, TRUE)
level_data   <- tibble::tibble(
    date  = seq(as.Date("2015-01-01"), by = "month", length.out = 60),
    value = 100 + 20 * (level_values == "b") + stats::rnorm(60)
)
with_levels <- function(levels) dplyr::mutate(level_data, f = factor(level_values, levels = levels))
next_month  <- function(level, levels) {
    tibble::tibble(date = as.Date("2020-01-01"), f = factor(level, levels = levels))
}
fit_levels  <- function(data) {
    spec <- parsnip::set_engine(arima_reg(seasonal_period = 1), "auto_arima")
    suppressMessages(parsnip::fit(spec, value ~ date + f, data))
}

test_that("a forecast for a level without training rows is not silent", {
    abc <- c("a", "b", "c")
    fit <- fit_levels(with_levels(abc))
    expect_warning(pred <- predict(fit, next_month("c", abc)), "new level")
    expect_true(is.na(pred$.pred))

    recipe <- suppressMessages(create_xreg_recipe(with_levels(abc)[c("date", "f")]))
    expect_warning(baked <- bake_xreg_recipe(recipe, next_month("c", abc)), "new level")
    expect_true(is.na(baked$f_b))
})

test_that("unused levels do not change the model or warn", {
    ref <- fit_levels(with_levels(c("a", "b")))
    for (levels in list(c("a", "b", "c"), c("0", "a", "b"))) {
        fit <- fit_levels(with_levels(levels))
        for (level in c("a", "b")) {
            expect_no_warning(pred <- predict(fit, next_month(level, levels)))
            expect_equal(pred, predict(ref, next_month(level, c("a", "b"))))
        }
    }
})

test_that("factors stay as they are without dummy encoding", {
    d <- with_levels(c("a", "b", "c"))
    recipe <- create_xreg_recipe(d[c("date", "f")], dummy_encode = FALSE)
    expect_equal(levels(juice_xreg_recipe(recipe)$f), c("a", "b", "c"))
})

test_that("ordered factors lose unused levels too", {
    d <- with_levels(c("0", "a", "b"))
    d$f <- factor(d$f, ordered = TRUE)
    expect_named(juice_xreg_recipe(create_xreg_recipe(d[c("date", "f")])), "f_b")
})

test_that("a factor with one level in the training data warns about other levels", {
    promo <- c("no", "yes")
    d     <- dplyr::mutate(level_data, f = factor("no", levels = promo), z = seq_len(60) %% 7)
    specs <- list(parsnip::set_engine(arima_reg(seasonal_period = 1), "auto_arima"))
    if (rlang::is_installed("prophet")) specs <- c(specs, list(parsnip::set_engine(prophet_reg(), "prophet")))
    for (spec in specs) for (formula in c(value ~ date + f, value ~ date + f + z)) {
        fit <- suppressMessages(parsnip::fit(spec, formula, d))
        new <- dplyr::mutate(next_month("yes", promo), z = 0)
        expect_warning(pred <- predict(fit, new), "new levels in `f`: \"yes\"", class = "fc_constant_levels")
        new$f[] <- "no"
        expect_no_warning(known <- predict(fit, new))
        expect_equal(pred, known)
    }
})

test_that("ADAM forecasts keep their row next to a row with a missing regressor", {
    skip_if_not_installed("smooth")
    abc    <- c("a", "b", "c")
    levels <- c("a", "c", "b", "a", "b")
    new    <- tibble::tibble(
        date = seq(as.Date("2020-01-01"), by = "month", length.out = 5),
        f    = factor(levels, levels = abc)
    )
    adam <- parsnip::set_engine(adam_reg(seasonal_period = 1, non_seasonal_ar = 1, use_constant = TRUE, regressors_treatment = "use"), "adam")
    es   <- parsnip::set_engine(exp_smoothing(seasonal_period = 1, error = "additive", trend = "none", season = "none"), "smooth_es")
    for (spec in list(adam, es)) {
        fit  <- suppressWarnings(suppressMessages(parsnip::fit(spec, value ~ date + f, with_levels(abc))))
        pred <- suppressWarnings(predict(fit, new))$.pred
        ref  <- suppressWarnings(predict(fit, dplyr::mutate(new, f = factor(replace(levels, 2, "a"), levels = abc))))$.pred
        expect_equal(pred, replace(ref, 2, NA))
        expect_true(is.na(suppressWarnings(predict(fit, new[2, ]))$.pred))
    }
})
