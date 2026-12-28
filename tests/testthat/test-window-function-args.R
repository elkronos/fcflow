# Arguments of the user's window function with the name, or part of the name, of
# an argument of fcflow's own functions

window_data <- tibble::tibble(
    date  = seq(as.Date("2020-01-01"), by = "month", length.out = 36),
    value = 100 + (1:36)^1.5,
    id    = "A"
)

fit_window <- function(.fun, ..., size = NULL, id = NULL) {
    spec <- window_reg(window_size = !!size, id = !!id) %>%
        parsnip::set_engine("window_function", window_function = .fun, ...)
    suppressMessages(parsnip::fit(spec, value ~ date + id, window_data))$fit
}

test_that("arguments reach the window function whatever their name", {
    v <- window_data$value
    check <- function(model, window) {
        past <- vapply(2:36, function(i) if (i > window || window == 36) 3 * mean(v[max(1, i - window):(i - 1)]) else NA_real_, 0)
        expect_equal(model$models$model_1$value, 3 * mean(utils::tail(v, window)))
        expect_equal(model$data$.fitted[-1], past)
    }
    for (id in list(NULL, "id")) {
        check(fit_window(function(x, w = 1) mean(x) * w, w = 3, id = id), 36)
        check(fit_window(function(x, w = 1) mean(x) * w, w = 3, id = id, size = 12), 12)
        check(fit_window(function(x, window = 1) mean(x) * window, window = 3, id = id), 36)
        check(fit_window(function(x, window = 1) mean(x) * window, window = 3, id = id, size = 12), 12)
        check(fit_window(function(x, i = 1) mean(x) * i, i = 3, id = id, size = 12), 12)
        check(fit_window(function(x, v = 1) mean(x) * v, v = 3, id = id, size = 12), 12)
        check(fit_window(function(x, fun = 1) mean(x) * fun, fun = 3, id = id, size = 12), 12)
    }
})

test_that("an argument with one value per row does not change the fitted values", {
    fun <- function(x, v = 1) mean(x)
    expect_equal(
        fit_window(fun, v = rep(5, 36), size = 12)$data$.fitted,
        fit_window(fun, size = 12)$data$.fitted
    )
})

test_that("a model without engine arguments still uses mean() of all rows", {
    fit <- suppressMessages(parsnip::fit(parsnip::set_engine(window_reg(), "window_function"), value ~ date, window_data))
    expect_equal(fit$fit$models$model_1$value, mean(window_data$value))
    expect_equal(as.character(fit$fit$desc), "WINDOW FUNC [Inf]")
})

test_that("the window function can be a value in the specification", {
    twice <- function(x) 2 * mean(x)
    base  <- parsnip::set_engine(window_reg(window_size = 12), "window_function")
    value <- function(spec) {
        suppressMessages(parsnip::fit(spec, value ~ date, window_data))$fit$models$model_1$value
    }
    last <- utils::tail(window_data$value, 12)
    expect_equal(value(parsnip::set_engine(base, "window_function", window_function = !!twice)), 2 * mean(last))
    expect_equal(value(parsnip::set_args(base, window_function = !!twice)), 2 * mean(last))
    expect_equal(value(do.call(parsnip::set_engine, list(base, "window_function", window_function = stats::median))), stats::median(last))
    fun <- function(x, w = identity) w(mean(x))
    expect_equal(value(parsnip::set_engine(base, "window_function", window_function = !!fun, w = !!twice)), 2 * mean(last))
})

test_that("a variable that holds NULL gives the default of id and window_size", {
    size <- NULL
    id   <- NULL
    spec <- function(...) {
        parsnip::set_engine(window_reg(window_size = size, id = id), "window_function", ...)
    }
    fit_one <- function(spec) suppressMessages(parsnip::fit(spec, value ~ date, window_data))$fit
    for (model in list(
        fit_one(spec(window_function = function(x, w = 1) mean(x) * w, w = 3)),
        fit_one(spec(window_function = function(x, window = 1) mean(x) * window, window = 3)),
        fit_one(spec(window_function = function(x, i = 1) mean(x) * i, i = 3)),
        fit_one(translate(spec(window_function = function(x, w = 1) mean(x) * w, w = 3)))
    )) {
        expect_equal(model$models$model_1$value, 3 * mean(window_data$value))
        expect_equal(as.character(model$desc), "WINDOW FUNC [Inf]")
    }
})
