# check_engine_pkg() and the prophet and xgboost engines that call it

# Mock check_engine_pkg() so that the packages in `missing` count as not
# installed. The returned environment records each check in `asked` (the
# package) and `versions` (the version floor, "" for none).
local_missing_engine_pkg <- function(missing, env = parent.frame()) {
    log <- new.env(parent = emptyenv())
    log$asked    <- character()
    log$versions <- character()
    local_mocked_bindings(
        check_engine_pkg = function(pkg, reason = engine_pkg_reason(pkg), version = NULL,
                                    call = rlang::caller_env()) {
            log$asked    <- c(log$asked, pkg)
            log$versions <- c(log$versions, version %||% "")
            if (pkg %in% missing) {
                rlang::abort(
                    paste0("The package \"", pkg, "\" is required ", reason),
                    class = "rlib_error_package_not_found",
                    call  = call
                )
            }
            invisible(TRUE)
        },
        .env = env
    )
    log
}

engine_data <- timetk::m4_monthly %>%
    dplyr::filter(id == "M750") %>%
    dplyr::select(date, value) %>%
    utils::head(48)

# HELPER ----

test_that("check_engine_pkg() stops with an install prompt for a missing package", {
    err <- tryCatch(
        check_engine_pkg("fcflowNoSuchPackage", reason = "for test models."),
        error = identity
    )
    expect_s3_class(err, "rlib_error_package_not_found")
    expect_match(conditionMessage(err), "fcflowNoSuchPackage", fixed = TRUE)
    expect_match(conditionMessage(err), "for test models.", fixed = TRUE)
})

test_that("check_engine_pkg() passes installed packages and checks version floors", {
    expect_invisible(check_engine_pkg("rlang"))
    expect_true(check_engine_pkg("rlang", version = "1.0.0"))

    err <- tryCatch(check_engine_pkg("rlang", version = "999.0.0"), error = identity)
    expect_s3_class(err, "rlib_error_package_not_found")
    expect_match(conditionMessage(err), ">= 999.0.0", fixed = TRUE)
})

test_that("the message names the models that need each engine package", {
    expect_match(engine_pkg_reason("prophet"), "`prophet_reg()` and `prophet_boost()`", fixed = TRUE)
    expect_match(engine_pkg_reason("xgboost"), "`arima_boost()` and `prophet_boost()`", fixed = TRUE)
    expect_null(engine_pkg_reason("stats"))
})

test_that("xgboost 2.0.0 and later require parsnip 1.4.1", {
    log <- local_missing_engine_pkg(character())

    check_xgboost_parsnip("1.7.6.1")
    expect_identical(log$asked, character())

    check_xgboost_parsnip("2.0.0")
    check_xgboost_parsnip(package_version("3.1.2.1"))
    expect_identical(log$asked, c("parsnip", "parsnip"))
    expect_identical(log$versions, c("1.4.1", "1.4.1"))

    local_missing_engine_pkg("parsnip")
    expect_error(check_xgboost_parsnip("3.0.0"), class = "rlib_error_package_not_found")
})

# PARSNIP ----

test_that("parsnip lists the engine packages, so its fit() and predict() check for them", {
    # parsnip checks for these packages before any fcflow code runs, so its
    # message, not check_engine_pkg()'s, is the one users see through fit()
    # and predict(). arima_boost() needs xgboost even without regressors.
    pkgs <- function(spec) parsnip::required_pkgs(spec)

    expect_true("xgboost" %in% pkgs(arima_boost() %>% parsnip::set_engine("auto_arima_xgboost")))
    expect_true("xgboost" %in% pkgs(arima_boost() %>% parsnip::set_engine("arima_xgboost")))
    expect_true("prophet" %in% pkgs(prophet_reg() %>% parsnip::set_engine("prophet")))
    expect_true(all(c("prophet", "xgboost") %in% pkgs(prophet_boost() %>% parsnip::set_engine("prophet_xgboost"))))
})

# PROPHET ----

test_that("prophet engines stop before fitting when prophet is missing", {
    log <- local_missing_engine_pkg("prophet")

    x <- engine_data[, "date"]
    y <- engine_data$value

    expect_error(prophet_fit_impl(x, y), class = "rlib_error_package_not_found")
    expect_error(prophet_xgboost_fit_impl(x, y), class = "rlib_error_package_not_found")
    expect_identical(log$asked, c("prophet", "prophet"))
})

test_that("prophet engines check for prophet before predicting", {
    log <- local_missing_engine_pkg("prophet")

    new_data <- engine_data[, "date"]
    fit_reg   <- structure(list(models = list(model_1 = NULL)), class = "prophet_fit_impl")
    fit_boost <- structure(list(models = list(model_1 = NULL, model_2 = NULL)),
                           class = "prophet_xgboost_fit_impl")

    expect_error(predict(fit_reg, new_data), class = "rlib_error_package_not_found")
    expect_error(predict(fit_boost, new_data), class = "rlib_error_package_not_found")
    expect_identical(log$asked, c("prophet", "prophet"))
})

test_that("prophet_boost checks for xgboost before the prophet fit when there are regressors", {
    log <- local_missing_engine_pkg("xgboost")

    x <- engine_data %>% dplyr::mutate(month = as.numeric(format(date, "%m"))) %>% dplyr::select(-value)
    expect_error(prophet_xgboost_fit_impl(x, engine_data$value), class = "rlib_error_package_not_found")
    expect_identical(log$asked, c("prophet", "xgboost"))
})

test_that("a prophet model read with readRDS() checks for prophet before predicting", {
    skip_if_not_installed("prophet")

    model_fit <- prophet_reg(seasonality_yearly = TRUE) %>%
        parsnip::set_engine("prophet") %>%
        parsnip::fit(value ~ date, data = engine_data)

    path <- withr::local_tempfile(fileext = ".rds")
    saveRDS(model_fit, path)
    model_read <- readRDS(path)

    new_data <- engine_data[1:6, ]
    expect_equal(predict(model_read, new_data), predict(model_fit, new_data))

    local_missing_engine_pkg("prophet")
    expect_error(predict(model_read, new_data), class = "rlib_error_package_not_found")
})

# XGBOOST ----

test_that("the xgboost wrappers stop when xgboost is missing", {
    log <- local_missing_engine_pkg("xgboost")

    expect_error(
        xgboost_impl(x = data.frame(a = 1:10), y = as.numeric(1:10)),
        class = "rlib_error_package_not_found"
    )
    expect_error(
        xgboost_predict(NULL, newdata = data.frame(a = 1:3)),
        class = "rlib_error_package_not_found"
    )
    expect_identical(log$asked, c("xgboost", "xgboost"))
})

test_that("arima_xgboost_fit_impl() needs xgboost only for regressors", {
    log <- local_missing_engine_pkg("xgboost")

    # Without regressors the model is a plain ARIMA
    fit <- arima_xgboost_fit_impl(x = engine_data[, "date"], y = engine_data$value, period = 12, p = 1)
    expect_null(fit$models$model_2)
    expect_length(predict(fit, engine_data[1:6, "date"]), 6)
    expect_identical(log$asked, character())

    # With regressors XGBoost models the ARIMA errors
    x <- engine_data %>% dplyr::mutate(month = as.numeric(format(date, "%m"))) %>% dplyr::select(-value)
    expect_error(
        arima_xgboost_fit_impl(x = x, y = engine_data$value, period = 12, p = 1),
        class = "rlib_error_package_not_found"
    )
    expect_identical(log$asked, "xgboost")
})

# OTHER SUGGESTED PACKAGES ----

test_that("plot_fc_forecast() asks for trelliscopejs before plotting with it", {
    skip_if(rlang::is_installed("trelliscopejs"), "trelliscopejs is installed")

    forecast_tbl <- tibble::tibble(
        .model_id   = NA_integer_,
        .model_desc = "ACTUAL",
        .key        = factor("actual", levels = c("actual", "prediction")),
        .index      = engine_data$date,
        .value      = engine_data$value
    )

    expect_error(
        plot_fc_forecast(forecast_tbl, .trelliscope = TRUE, .interactive = FALSE,
                         .conf_interval_show = FALSE),
        class = "rlib_error_package_not_found"
    )
    expect_s3_class(
        plot_fc_forecast(forecast_tbl, .interactive = FALSE, .conf_interval_show = FALSE),
        "ggplot"
    )
})
