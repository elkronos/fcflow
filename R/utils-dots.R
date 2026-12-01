# ARGUMENTS IN `...` ----

# The arguments of timetk::future_frame() that fc_forecast() passes on when
# `h` builds the new data. fc_forecast() sets .data, .length_out (from `h`)
# and .bind_data itself. .date_var is left out: future_frame() finds the date
# column of the calibration data or actual_data itself, and the forecast uses
# the first date column in any case. fc_forecast() evaluates the arguments in
# `...` that it uses, so a bare column name such as `.date_var = date` would
# reach future_frame() as the function base::date.
future_frame_dot_args <- c(
    ".inspect_weekdays", ".inspect_months", ".skip_values", ".insert_values"
)

# Labels of the arguments in `dots` for messages: the name, or the position
# (..1, ..2) of an unnamed argument
dots_labels <- function(dots) {
    nms <- names(dots)
    if (is.null(nms)) nms <- rep("", length(dots))
    ifelse(nzchar(nms), nms, paste0("..", seq_along(dots)))
}

# The arguments in `dots` that `fn` uses (named in `used`). Warns once about
# all the others. The arguments are checked by name, not with
# rlang::check_dots_used(), which also flags arguments that an S3 method
# down the line takes. Pass rlang::enquos(...) as `dots`, so that only the
# names are read: an unused argument that cannot be evaluated (a bare column
# name) then gives the warning, not an error. `class` adds condition classes
# in front of "fc_unused_dots".
use_dots <- function(dots, fn, used = character(), info = NULL, class = NULL,
                     call = rlang::caller_env()) {
    labels <- dots_labels(dots)
    keep   <- labels %in% used
    unused <- labels[!keep]

    if (length(unused) > 0) {
        cli::cli_warn(
            c(
                "{.fn {fn}} does not use {cli::qty(length(unused))}{?this argument/these arguments} in {.arg ...}: {.arg {unused}}.",
                info
            ),
            class = c(class, "fc_unused_dots"),
            call  = call
        )
    }

    dots[keep]
}

# The arguments in the `...` of an engine's fit function. parsnip passes the
# arguments of set_engine() to the fit function, so an argument that the
# function has no formal for (a misspelled name, or an argument of another
# package's engine) lands in `...`. Warns once about all of them. `takes`
# names the engine arguments that the function uses, in a sentence.
engine_dots <- function(dots, fn, engine, model, takes, call = rlang::caller_env()) {
    use_dots(
        dots,
        fn    = fn,
        info  = c(i = paste0(
            "The {.val ", engine, "} engine of {.fn ", model, "} passes the arguments of ",
            "{.fn parsnip::set_engine} to {.fn ", fn, "}, ", takes
        )),
        class = "fc_unused_engine_args",
        call  = call
    )
}

# The future_frame() arguments in the `...` of fc_forecast(), which only the
# `h` path uses
future_frame_dots <- function(dots, h, call = rlang::caller_env()) {
    use_dots(
        dots,
        fn   = "fc_forecast",
        used = if (is.null(h)) character() else future_frame_dot_args,
        info = c(i = paste0(
            "With {.arg h}, {.arg ...} passes {.arg {future_frame_dot_args}} to ",
            "{.fn timetk::future_frame}. Without {.arg h}, it is not used."
        )),
        call = call
    )
}

# The arguments in the `...` of a function that passes them to fc_calibrate()
# when it calibrates `new_data`: fc_accuracy(), fc_residuals() and
# fc_residuals_test(). Only `used` (the fc_calibrate() arguments the function
# does not take itself) are passed on, and only when `calibrates` is TRUE.
# A warning under the function's own name lists the other arguments. Returns
# the arguments to pass on as quosures, unevaluated: fc_calibrate() evaluates
# `id` itself and explains an unquoted column name, so the caller must pass
# them on with rlang::eval_tidy(rlang::quo(fc_calibrate(..., !!!args))).
calibrate_dots <- function(dots, fn, calibrates, used = "id",
                           when = "With {.arg new_data}", call = rlang::caller_env()) {
    used_text <- paste0("{.arg ", used, "}", collapse = " and ")
    use_dots(
        dots,
        fn   = fn,
        used = if (calibrates) used else character(),
        info = c(i = paste0(
            when, ", {.arg ...} passes ", used_text, " to {.fn fc_calibrate}. ",
            "Otherwise it is not used."
        )),
        call = call
    )
}
