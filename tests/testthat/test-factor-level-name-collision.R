# The levels "A-" and "A+" give the same dummy name in recipes. step_dummy() failed,
# and the model was fitted without any regressor, with a warning.

flc_n    <- 60
flc_data <- withr::with_seed(3, {
    grade <- factor(rep_len(c("B", "A-", "A+", "A+", "B", "A-", "A-"), flc_n + 6), levels = c("B", "A-", "A+"))
    x     <- stats::rnorm(flc_n + 6)
    data.frame(
        date  = seq(as.Date("2015-01-01"), by = "month", length.out = flc_n + 6),
        x     = x,
        grade = grade,
        minus = as.numeric(grade == "A-"),
        plus  = as.numeric(grade == "A+"),
        value = 100 + 5 * x + 10 * (grade == "A-") - 10 * (grade == "A+") + stats::rnorm(flc_n + 6)
    )
})
flc_train <- flc_data[seq_len(flc_n), ]
flc_test  <- flc_data[-seq_len(flc_n), ]

flc_specs <- function() {
    list(
        arima   = parsnip::set_engine(arima_reg(seasonal_period = 1, non_seasonal_ar = 1), "arima"),
        smooth  = parsnip::set_engine(adam_reg(ets_model = "ANN", seasonal_period = 1), "adam"),
        prophet = parsnip::set_engine(prophet_reg(), "prophet")
    )
}

for (engine in c("arima", "smooth", "prophet")) {
    test_that(paste("levels with equal R names stay separate regressors:", engine), {
        if (engine != "arima") skip_if_not_installed(engine)
        spec        <- flc_specs()[[engine]]
        predictions <- function(formula) {
            fit  <- expect_no_warning(suppressMessages(parsnip::fit(spec, formula, flc_train)))
            path <- withr::local_tempfile(fileext = ".rds")
            saveRDS(fit, path)
            pred <- suppressMessages(predict(fit, flc_test)$.pred)
            # A new row need not have every level
            expect_equal(suppressMessages(predict(readRDS(path), flc_test[1, ])$.pred), pred[1], tolerance = 1e-6)
            pred
        }
        expect_equal(
            predictions(value ~ date + x + grade),
            predictions(value ~ date + x + minus + plus),
            tolerance = 1e-4
        )
    })
}

test_that("dummy columns have unique names, and other names stay", {
    data   <- flc_train[c("date", "grade")]
    juiced <- juice_xreg_recipe(create_xreg_recipe(data))
    expect_named(juiced, c("grade_A.", "grade_A._1"))
    expect_equal(juiced[["grade_A._1"]], flc_train$plus)

    one_hot <- juice_xreg_recipe(create_xreg_recipe(data, one_hot = TRUE))
    expect_named(one_hot, c("grade_B", "grade_A.", "grade_A._1"))

    levels <- c("a b", "c", "3", "if")
    expect_identical(dummy_names_unique("g", levels), recipes::dummy_names("g", levels))
})
