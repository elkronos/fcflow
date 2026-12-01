# These functions are tested indirectly when the models are used. Since this
# function is executed on package startup, you can't execute them to test since
# they are already in the parsnip model database. We'll exclude them from
# coverage stats for this reason.

# nocov


make_intermittent_reg <- function() {

    parsnip::set_new_model("intermittent_reg")
    parsnip::set_model_mode("intermittent_reg", "regression")

    # The four engines share one fit function, intermittent_fit_impl(), which
    # takes the method from the fit defaults. croston comes first, so it is the
    # engine that parsnip picks when none is set.
    engines <- list(
        croston = c("id", "smooth_level"),
        sba     = c("id", "smooth_level"),
        tsb     = c("id", "smooth_level", "smooth_probability"),
        adida   = c("id", "smooth_level", "aggregation_period")
    )

    # Names of the arguments in intermittent_fit_impl() and the functions that
    # make their tuning parameters. Each engine registers only the arguments
    # it uses; check_args.intermittent_reg() aborts on the others, which
    # parsnip would drop without a message.
    original <- c(
        id                 = "id",
        smooth_level       = "alpha",
        smooth_probability = "beta",
        aggregation_period = "aggregation_period"
    )

    for (eng in names(engines)) {

        # * Model ----
        parsnip::set_model_engine("intermittent_reg", mode = "regression", eng = eng)
        parsnip::set_dependency("intermittent_reg", eng = eng, pkg = "fcflow")

        # * Args ----
        for (arg in engines[[eng]]) {
            parsnip::set_model_arg(
                model        = "intermittent_reg",
                eng          = eng,
                parsnip      = arg,
                original     = original[[arg]],
                func         = list(pkg = "fcflow", fun = arg),
                has_submodel = FALSE
            )
        }

        # * Encoding ----
        parsnip::set_encoding(
            model   = "intermittent_reg",
            eng     = eng,
            mode    = "regression",
            options = list(
                predictor_indicators = "none",
                compute_intercept    = FALSE,
                remove_intercept     = FALSE,
                allow_sparse_x       = FALSE
            )
        )

        # * Fit ----
        parsnip::set_fit(
            model         = "intermittent_reg",
            eng           = eng,
            mode          = "regression",
            value         = list(
                interface = "data.frame",
                protect   = c("x", "y", "method"),
                func      = c(pkg = "fcflow", fun = "intermittent_fit_impl"),
                defaults  = list(method = eng)
            )
        )

        # * Predict ----
        parsnip::set_pred(
            model         = "intermittent_reg",
            eng           = eng,
            mode          = "regression",
            type          = "numeric",
            value         = list(
                pre       = NULL,
                post      = NULL,
                func      = c(fun = "predict"),
                args      =
                    list(
                        object   = rlang::expr(object$fit),
                        new_data = rlang::expr(new_data)
                    )
            )
        )
    }

}

# nocov end
