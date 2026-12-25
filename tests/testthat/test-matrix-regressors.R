# A formula term such as poly(x, 2) is one matrix column. The engines that read the
# regressors one by one failed on it.

mxr_n    <- 60
mxr_data <- withr::with_seed(1, {
    x <- stats::rnorm(mxr_n + 6)
    data.frame(
        date  = seq(as.Date("2015-01-01"), by = "month", length.out = mxr_n + 6),
        x     = x,
        value = 100 + 5 * x + 2 * x^2 + stats::rnorm(mxr_n + 6)
    )
})
mxr_train <- mxr_data[seq_len(mxr_n), ]
mxr_test  <- mxr_data[-seq_len(mxr_n), ]

mxr_specs <- function() {
    adam <- adam_reg(ets_model = "ANN", seasonal_period = 1, select_order = FALSE)
    list(
        prophet   = parsnip::set_engine(prophet_reg(), "prophet"),
        adam      = parsnip::set_engine(adam, "adam"),
        auto_adam = parsnip::set_engine(adam, "auto_adam")
    )
}
mxr_skip <- function(engine) {
    skip_if_not_installed(if (engine == "prophet") "prophet" else "smooth")
}
mxr_predict <- function(fit, data) suppressMessages(predict(fit, data)$.pred)

for (engine in c("prophet", "adam", "auto_adam")) {
    test_that(paste("a matrix term gives the predictions of its columns:", engine), {
        mxr_skip(engine)
        skip_if_not_installed("splines")
        spec <- mxr_specs()[[engine]]

        poly_basis <- stats::poly(mxr_train$x, 2)
        ns_basis   <- splines::ns(mxr_train$x, 3)
        cases <- list(
            list(basis = poly_basis, formula = value ~ date + poly(x, 2)),
            list(basis = ns_basis,   formula = value ~ date + splines::ns(x, 3))
        )
        for (case in cases) {
            as_columns <- function(basis, data) {
                basis <- as.data.frame(unclass(basis)[, , drop = FALSE])
                names(basis) <- paste0("b", seq_along(basis))
                cbind(data[c("date", "value")], basis)
            }
            train_columns <- as_columns(case$basis, mxr_train)
            test_columns  <- as_columns(stats::predict(case$basis, mxr_test$x), mxr_test)

            fit      <- suppressMessages(parsnip::fit(spec, case$formula, mxr_train))
            expected <- suppressMessages(parsnip::fit(spec, value ~ ., train_columns))

            pred <- mxr_predict(fit, mxr_test)
            expect_equal(pred, mxr_predict(expected, test_columns), tolerance = 1e-4)
            expect_equal(fit$fit$data$.fitted, expected$fit$data$.fitted, tolerance = 1e-4)

            path <- withr::local_tempfile(fileext = ".rds")
            saveRDS(fit, path)
            expect_equal(mxr_predict(readRDS(path), mxr_test), pred)
        }
    })
}

test_that("a matrix term works in a workflow and a forecast", {
    skip_if_not_installed("smooth")

    fit <- workflows::workflow() %>%
        workflows::add_model(mxr_specs()$adam, formula = value ~ date + poly(x, 2)) %>%
        workflows::add_variables(value, c(date, x)) %>%
        parsnip::fit(mxr_train) %>%
        suppressMessages()
    forecast <- fc_table(fit) %>%
        fc_forecast(new_data = mxr_test, actual_data = mxr_train) %>%
        suppressMessages()
    direct <- suppressMessages(parsnip::fit(mxr_specs()$adam, value ~ date + poly(x, 2), mxr_train))

    expect_equal(forecast$.value[forecast$.key == "prediction"], mxr_predict(direct, mxr_test))
})

for (engine in c("prophet", "adam", "auto_adam")) {
    test_that(paste("columns of a matrix can have any name:", engine), {
        mxr_skip(engine)
        spec        <- mxr_specs()[[engine]]
        predictions <- function(formula) {
            mxr_predict(suppressMessages(parsnip::fit(spec, formula, mxr_train)), mxr_test)
        }
        expected <- predictions(value ~ date + x + I(x^2))
        # Names that are equal as R names, and the same name twice
        expect_equal(predictions(value ~ date + cbind(`g-` = x, `g+` = x^2)), expected, tolerance = 1e-4)
        expect_equal(predictions(value ~ date + cbind(`%` = x, `#` = x^2)), expected, tolerance = 1e-4)
        expect_equal(predictions(value ~ date + cbind(`a b` = x, `a b` = x^2)), expected, tolerance = 1e-4)
    })
}

test_that("the regressor helpers split matrix columns and keep the rest", {
    data        <- data.frame(date = mxr_train$date, z = rev(mxr_train$x))
    data$p      <- stats::poly(mxr_train$x, 2)
    data$single <- scale(mxr_train$x)

    recipe <- create_xreg_recipe(data)
    juiced <- juice_xreg_recipe(recipe)
    expect_named(juiced, c("z", "p.1", "p.2", "single"))
    expect_equal(juiced$p.2, unname(data$p[, 2]))
    expect_equal(juiced[["single"]], data$single)
    expect_equal(as.matrix(juiced), juice_xreg_recipe(recipe, format = "matrix"))
    expect_equal(as.matrix(bake_xreg_recipe(recipe, data[1:3, ])), as.matrix(juiced)[1:3, ])
})
