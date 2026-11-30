# growth = "flat" in prophet_reg(), prophet_boost() and the growth() parameter

flat_data <- timetk::m4_monthly %>%
    dplyr::filter(id == "M750") %>%
    dplyr::select(date, value) %>%
    utils::head(60)

flat_future <- timetk::future_frame(flat_data, .date_var = date, .length_out = 12)

test_that("growth() tunes linear and logistic growth, and flat when it is added", {
    # The default values, and so existing tuning grids, stay the same
    expect_identical(growth()$values, c("linear", "logistic"))
    expect_equal(nrow(dials::grid_regular(growth())), 2)

    with_flat <- growth(values = c("linear", "logistic", "flat"))
    expect_identical(with_flat$values, c("linear", "logistic", "flat"))
    expect_identical(dials::grid_regular(with_flat)$growth, c("linear", "logistic", "flat"))
})

test_that("flat growth asks for prophet 1.0 or later before fitting", {
    # Record each check; a check with a version floor fails
    log <- new.env(parent = emptyenv())
    log$versions <- character()
    log$reasons  <- character()
    local_mocked_bindings(
        check_engine_pkg = function(pkg, reason = NULL, version = NULL, call = rlang::caller_env()) {
            log$versions <- c(log$versions, paste(pkg, version %||% ""))
            if (!is.null(version)) {
                log$reasons <- c(log$reasons, reason)
                rlang::abort("A newer package is required.", class = "rlib_error_package_not_found", call = call)
            }
            invisible(TRUE)
        }
    )

    x <- flat_data[, "date"]
    y <- flat_data$value

    expect_error(prophet_fit_impl(x, y, growth = "flat"), class = "rlib_error_package_not_found")
    expect_error(prophet_xgboost_fit_impl(x, y, growth = "Flat"), class = "rlib_error_package_not_found")
    expect_identical(log$versions, rep(c("prophet ", "prophet 1.0"), 2))
    expect_identical(log$reasons, rep("for `growth = \"flat\"`.", 2))
})

test_that("prophet_reg() fits and forecasts a flat trend", {
    skip_if_not_installed("prophet", "1.0")

    fit_growth <- function(growth) {
        prophet_reg(
            growth             = growth,
            seasonality_yearly = FALSE,
            seasonality_weekly = FALSE,
            seasonality_daily  = FALSE
        ) %>%
            parsnip::set_engine("prophet") %>%
            parsnip::fit(value ~ date, data = flat_data)
    }

    model_fit <- fit_growth("flat")
    expect_identical(model_fit$fit$models$model_1$growth, "flat")
    expect_identical(model_fit$fit$extras$logistic_params$growth, "flat")

    # Without seasonality, a flat trend forecasts one value for every date
    preds <- predict(model_fit, flat_future)$.pred
    expect_length(preds, 12)
    expect_lt(diff(range(preds)), 1e-6)

    # A linear trend does not
    preds_linear <- predict(fit_growth("linear"), flat_future)$.pred
    expect_gt(diff(range(preds_linear)), 1)
})

test_that("prophet_boost() fits and forecasts with a flat trend", {
    skip_if_not_installed("prophet", "1.0")
    skip_if_not_installed("xgboost")

    model_fit <- prophet_boost(
        growth             = "flat",
        seasonality_yearly = FALSE,
        seasonality_weekly = FALSE,
        seasonality_daily  = FALSE,
        trees              = 5
    ) %>%
        parsnip::set_engine("prophet_xgboost", nthread = 1) %>%
        parsnip::fit(value ~ date + as.numeric(date), data = flat_data)

    expect_identical(model_fit$fit$models$model_1$growth, "flat")
    expect_false(is.null(model_fit$fit$models$model_2))

    preds <- predict(model_fit, flat_future)$.pred
    expect_length(preds, 12)
    expect_false(anyNA(preds))
})
