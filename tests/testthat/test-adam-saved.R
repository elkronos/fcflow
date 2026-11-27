# ADAM fits after saveRDS() and readRDS()
#
# smooth 4.5 and later keep a C++ object (adamCpp) in each ADAM fit and use
# it to forecast. Its pointer does not survive saveRDS(), so the predict
# methods rebuild it from the fitted model, without estimating it again.

adam_saved_data <- timetk::m4_monthly %>%
    dplyr::filter(id == "M750") %>%
    dplyr::select(date, value) %>%
    dplyr::mutate(x1 = as.numeric(date) %% 7)

adam_saved_round_trip <- function(x) {
    path <- tempfile(fileext = ".rds")
    on.exit(unlink(path))
    saveRDS(x, path)
    readRDS(path)
}

test_that("P3-14: a model without a C++ object is left as it is", {

    model <- structure(list(data = 1:3, adamCpp = NULL), class = c("adam", "smooth"))
    expect_identical(refresh_adam_cpp(model), model)

    model <- list(data = 1:3)
    expect_identical(refresh_adam_cpp(model), model)
})

test_that("P3-14: saved and reloaded ADAM fits forecast as before", {

    skip_if_not_installed("smooth", minimum_version = "4.5")

    train <- adam_saved_data[1:280, ]
    test  <- adam_saved_data[281:306, ]

    specs <- list(
        adam      = adam_reg(seasonal_period = 12) %>% parsnip::set_engine("adam"),
        auto_adam = adam_reg(seasonal_period = 12) %>% parsnip::set_engine("auto_adam")
    )
    formulas <- list(no_xreg = value ~ date, xreg = value ~ date + x1)

    for (engine in names(specs)) {
        for (form in names(formulas)) {
            info <- paste(engine, form)
            fit   <- parsnip::fit(specs[[engine]], formulas[[form]], data = train)
            preds <- predict(fit, test)

            # A fresh fit keeps its C++ object
            model <- fit$fit$models$model_1
            expect_identical(refresh_adam_cpp(model), model, info = info)

            rds <- adam_saved_round_trip(fit)
            expect_identical(predict(rds, test), preds, info = info)

            # The rebuilt model keeps the parameters of the saved fit
            expect_identical(
                stats::coef(refresh_adam_cpp(rds$fit$models$model_1)),
                stats::coef(fit$fit$models$model_1),
                info = info
            )
        }
    }
})
