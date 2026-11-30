# ENGINE PACKAGES ----

# prophet and xgboost are suggested packages: only the engines that use them
# need them. The engines register them with parsnip::set_dependency(), so
# parsnip's fit() and predict() check for them (check_installs()) and load
# them (load_libs()) before any fcflow code runs. A missing package then
# stops with parsnip's message. arima_boost() registers xgboost for both of
# its engines, so parsnip asks for xgboost even for a model without
# regressors.
#
# The exported fit and predict functions of these engines, such as
# prophet_fit_impl() and xgboost_impl(), call check_engine_pkg() first. That
# covers direct calls, which skip parsnip: a missing package stops with a
# message that names the models that need it, and an interactive session
# offers to install it (rlang::check_installed()). The check also loads the
# package's namespace, which registers its S3 methods, such as predict() for
# prophet models. Tests mock this function to simulate a missing package.
check_engine_pkg <- function(pkg, reason = engine_pkg_reason(pkg), version = NULL,
                             call = rlang::caller_env()) {
    rlang::check_installed(pkg, reason = reason, version = version, call = call)
    invisible(TRUE)
}

# The models that need each engine package, for the message of check_engine_pkg()
engine_pkg_reason <- function(pkg) {
    models <- switch(
        pkg,
        prophet = "`prophet_reg()` and `prophet_boost()`",
        xgboost = "`arima_boost()` and `prophet_boost()`",
        NULL
    )
    if (is.null(models)) return(NULL)
    paste0("for ", models, " models.")
}

# parsnip's xgb_train() works with xgboost 2.0.0 and later from parsnip 1.4.0
# on, and 1.4.1 fixes predictions from those models. The floor is checked here,
# not in DESCRIPTION, so that setups with an older xgboost keep an older parsnip.
check_xgboost_parsnip <- function(xgboost_version = utils::packageVersion("xgboost"),
                                  call = rlang::caller_env()) {
    xgboost_version <- package_version(xgboost_version)
    if (xgboost_version >= "2.0.0") {
        check_engine_pkg(
            "parsnip",
            reason  = paste0("to train boosted models with xgboost ", xgboost_version, "."),
            version = "1.4.1",
            call    = call
        )
    }
    invisible(TRUE)
}
