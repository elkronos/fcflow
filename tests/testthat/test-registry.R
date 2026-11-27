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


# LOADING NEXT TO OTHER REGISTRATIONS ----

# A copy of a parsnip model environment that holds the given registrations,
# each a list with one character vector of dependencies per engine
fake_model_env <- function(registrations) {
    env <- new.env(parent = emptyenv())
    env$models <- names(registrations)
    for (model in names(registrations)) {
        deps <- registrations[[model]]
        env[[paste0(model, "_pkgs")]] <- tibble::tibble(
            engine = paste0("engine_", seq_along(deps)),
            pkg    = deps,
            mode   = rep("regression", length(deps))
        )
    }
    env
}

test_that("loading again keeps the package's own registrations", {

    # The models are registered once, when the package was loaded for the tests
    expect_identical(fcflow:::register_models("fcflow"), character())
    expect_no_error(fcflow:::.onLoad(NULL, "fcflow"))

    # A partly registered session only gets the missing models
    env <- fake_model_env(list(
        arima_reg = list(c("forecast", "fcflow"), c("forecast", "fcflow"))
    ))
    expect_identical(
        fcflow:::models_to_register(c("arima_reg", "prophet_reg"), "fcflow", env),
        "prophet_reg"
    )

})

test_that("loading stops when another package registered the same models", {

    env <- fake_model_env(list(
        arima_reg   = list(c("forecast", "otherpkg"), c("forecast", "otherpkg")),
        prophet_reg = list(c("prophet", "otherpkg")),
        lm_like     = list("stats")
    ))
    err <- expect_error(
        fcflow:::models_to_register(c("arima_reg", "prophet_reg", "exp_smoothing"), "fcflow", env),
        "Another package already registered these parsnip models"
    )
    # cli wraps the message at the console width
    msg <- gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err)))
    expect_match(msg, "arima_reg", fixed = TRUE)
    expect_match(msg, "prophet_reg", fixed = TRUE)
    expect_false(grepl("lm_like", msg, fixed = TRUE))
    expect_match(msg, "All of their engines depend on otherpkg.", fixed = TRUE)
    expect_match(msg, "Restart R and load only one of them", fixed = TRUE)

    # A model registered without engines is not the package's own either
    env <- fake_model_env(list(arima_reg = list()))
    expect_error(
        fcflow:::models_to_register("arima_reg", "fcflow", env),
        "Another package already registered"
    )

})

test_that(".onLoad registers nothing when one model belongs to another package", {

    # Make the session's arima_reg registration look like another package's
    env <- parsnip::get_model_env()
    saved_models <- env$models
    saved_pkgs   <- env$arima_reg_pkgs
    withr::defer({
        assign("arima_reg_pkgs", saved_pkgs, envir = env)
        assign("models", saved_models, envir = env)
    })
    foreign <- saved_pkgs
    foreign$pkg <- lapply(foreign$pkg, function(p) replace(p, p == "fcflow", "otherpkg"))
    assign("arima_reg_pkgs", foreign, envir = env)

    expect_error(fcflow:::.onLoad(NULL, "fcflow"), "arima_reg")
    expect_identical(env$models, saved_models)

})

test_that("a new session loads the package twice and refuses a foreign registration", {

    skip_on_cran()

    libs <- .libPaths()
    skip_if_not(
        any(file.exists(file.path(libs, "fcflow", "DESCRIPTION"))),
        "the package is not installed in a library"
    )

    run_child <- function(lines) {
        script <- withr::local_tempfile(fileext = ".R", .local_envir = parent.frame())
        writeLines(c(paste0(".libPaths(", paste(deparse(libs), collapse = ""), ")"), lines), script)
        suppressWarnings(system2(
            file.path(R.home("bin"), "Rscript"),
            c("--vanilla", shQuote(script)),
            stdout = TRUE, stderr = TRUE
        ))
    }

    # Loaded, unloaded and loaded again in one session
    out <- run_child(c(
        "suppressPackageStartupMessages(loadNamespace('fcflow'))",
        "unloadNamespace('fcflow')",
        "suppressPackageStartupMessages(loadNamespace('fcflow'))",
        "cat('loaded twice\\n')"
    ))
    expect_true(any(grepl("loaded twice", out, fixed = TRUE)), info = paste(out, collapse = "\n"))

    # Another package registered exp_smoothing first
    out <- run_child(c(
        "parsnip::set_new_model('exp_smoothing')",
        "parsnip::set_model_mode('exp_smoothing', 'regression')",
        "parsnip::set_model_engine('exp_smoothing', 'regression', 'ets')",
        "parsnip::set_dependency('exp_smoothing', 'ets', 'otherpkg')",
        "res <- tryCatch(loadNamespace('fcflow'), error = function(e) conditionMessage(e))",
        "if (is.character(res)) cat(res, sep = '\\n')",
        "cat('loaded:', isNamespaceLoaded('fcflow'), '\\n')"
    ))
    log <- gsub("\\s+", " ", paste(out, collapse = "\n"))
    expect_match(log, "Another package already registered these parsnip models", fixed = TRUE)
    expect_match(log, "exp_smoothing", fixed = TRUE)
    expect_match(log, "otherpkg", fixed = TRUE)
    expect_match(log, "loaded: FALSE", fixed = TRUE)

})
