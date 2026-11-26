# PARSNIP REGISTRY ----

# The models that the package adds to parsnip's model registry
registry_models <- c(
    "adam_reg", "arima_boost", "arima_reg", "exp_smoothing", "naive_reg",
    "nnetar_reg", "prophet_boost", "prophet_reg", "seasonal_reg",
    "temporal_hierarchy", "window_reg"
)

test_that("every engine names the package as a dependency and as the home of its fit function", {

    exports <- getNamespaceExports("fcflow")

    for (model in registry_models) {

        deps <- parsnip::get_dependency(model)
        expect_gt(nrow(deps), 0)
        for (i in seq_len(nrow(deps))) {
            expect_true("fcflow" %in% deps$pkg[[i]], info = paste(model, deps$engine[i]))
        }

        fits <- parsnip::get_fit(model)
        expect_gt(nrow(fits), 0)
        for (i in seq_len(nrow(fits))) {
            func <- fits$value[[i]]$func
            info <- paste(model, fits$engine[i])
            expect_identical(unname(func["pkg"]), "fcflow", info = info)
            expect_true(unname(func["fun"]) %in% exports, info = info)
        }

        args <- parsnip::get_from_env(paste0(model, "_args"))
        for (i in seq_len(nrow(args))) {
            expect_true(args$func[[i]]$pkg %in% c("fcflow", "dials"), info = paste(model, args$parsnip[i]))
        }
    }

})

test_that("models fit and predict when the package is loaded but not attached", {

    skip_on_cran()

    # The child process loads the installed package: R CMD check installs it,
    # and the test runner's worker library holds a copy built from the tree.
    libs <- .libPaths()
    skip_if_not(
        any(file.exists(file.path(libs, "fcflow", "DESCRIPTION"))),
        "the package is not installed in a library"
    )

    script <- withr::local_tempfile(fileext = ".R")
    writeLines(c(
        paste0(".libPaths(", paste(deparse(libs), collapse = ""), ")"),
        "suppressPackageStartupMessages(loadNamespace('fcflow'))",
        "stopifnot(!'package:fcflow' %in% search())",
        "data <- data.frame(",
        "    date  = seq(as.Date('2020-01-01'), by = 'month', length.out = 48),",
        "    value = 100 + 10 * sin(seq_len(48) / 2) + seq_len(48)",
        ")",
        "specs <- list(",
        "    parsnip::set_engine(fcflow::arima_reg(), 'auto_arima'),",
        "    parsnip::set_engine(fcflow::exp_smoothing(), 'ets'),",
        "    parsnip::set_engine(fcflow::naive_reg(), 'naive'),",
        "    parsnip::set_engine(fcflow::window_reg(window_size = 3), 'window_function')",
        ")",
        "for (spec in specs) {",
        "    fit  <- parsnip::fit(spec, value ~ date, data = data[1:44, ])",
        "    pred <- predict(fit, data[45:48, ])",
        "    stopifnot(nrow(pred) == 4, !anyNA(pred$.pred))",
        "}",
        "cat('fitted', length(specs), 'models\\n')"
    ), script)

    out <- suppressWarnings(system2(
        file.path(R.home("bin"), "Rscript"),
        c("--vanilla", shQuote(script)),
        stdout = TRUE, stderr = TRUE
    ))
    log <- paste(out, collapse = "\n")

    expect_null(attr(out, "status"), info = log)
    expect_true(any(grepl("fitted 4 models", out, fixed = TRUE)), info = log)

})
