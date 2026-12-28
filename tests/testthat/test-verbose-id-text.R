# The progress messages of the nested functions show the id of each series. An
# id is data: cli must not evaluate the text between its braces.

test_that("verbose nested functions show ids with braces as they are", {
    env_file <- withr::local_tempfile()
    withr::local_envvar(FCFLOW_TEST_FILE = env_file)

    ids    <- c("{file.create(Sys.getenv('FCFLOW_TEST_FILE'))}", "B{1", "C}} {.val x}", "plain")
    nested <- make_nested_p1(ids = ids)
    wflw   <- lm_workflow_p1(extract_nested_train_split(nested))

    messages <- character()
    collect  <- function(expr) {
        invisible(utils::capture.output(
            res <- withCallingHandlers(expr, message = function(m) {
                messages <<- c(messages, cli::ansi_strip(conditionMessage(m)))
                invokeRestart("muffleMessage")
            })
        ))
        res
    }
    withr::local_options(cli.width = 200)

    fit   <- collect(fc_nested_fit(nested, wflw, control = control_nested_fit(verbose = TRUE)))
    refit <- collect(fc_nested_refit(fit, control = control_nested_refit(verbose = TRUE)))
    fcast <- collect(fc_nested_forecast(refit, h = 3, control = control_nested_forecast(verbose = TRUE)))

    expect_false(file.exists(env_file))
    expect_setequal(fcast$id, ids)
    for (id in ids) {
        for (text in c("Starting Model Table: ID ", "Finished Model Table: ID ",
                       "Starting Forecast: ID ", "Finished Forecasting: ID ")) {
            expect_true(any(grepl(paste0(text, id), messages, fixed = TRUE)), info = paste0(text, id))
        }
    }

    # A series that cannot be forecast. The order of the series depends on the locale.
    failed <- match("B{1", refit$id)
    refit$.model_tables[[failed]]$.model[[1]]$fit$fit$fit <- NULL
    messages <- character()
    suppressWarnings(collect(fc_nested_forecast(refit, h = 3, control = control_nested_forecast(verbose = TRUE))))
    expect_true(any(grepl("Forecasting Failed: ID B{1", messages, fixed = TRUE)))
})
