# IMPORTS ----
# StanHeaders - Used to prevent issues with Prophet dynload error

#' @import StanHeaders
#' @importFrom rlang %||%
NULL

# ON LOAD ----

# The functions below define the model information. These access the model
# environment inside of parsnip so they have to be executed once parsnip has
# been loaded.

.onLoad <- function(libname, pkgname) {

    # This defines the model database
    register_models(pkgname)

}

# The models that the package adds to parsnip, each with the function that
# registers it (R/parsnip-*_data.R), in the order they are registered.
model_registrations <- function() {
    list(
        # Prophet
        prophet_reg        = make_prophet_reg,
        prophet_boost      = make_prophet_boost,
        # ARIMA
        arima_reg          = make_arima_reg,
        arima_boost        = make_arima_boost,
        # Exponential Smoothing
        exp_smoothing      = make_exp_smoothing,
        # TBATS & SEASONAL DECOMP
        seasonal_reg       = make_seasonal_reg,
        # NNETAR
        nnetar_reg         = make_nnetar_reg,
        # BASELINE MODELS
        window_reg         = make_window_reg,
        naive_reg          = make_naive_reg,
        # HIERARCHICAL MODEL
        temporal_hierarchy = make_temporal_hierarchy,
        # ADAM
        adam_reg           = make_adam_reg
    )
}

# parsnip cannot register a model twice. A model that this package registered
# earlier in the session (a second load_all(), or a load after
# unloadNamespace()) keeps that registration. A model that another package
# registered stops the load before anything is registered.
register_models <- function(pkgname, env = parsnip::get_model_env()) {
    makers <- model_registrations()
    todo   <- models_to_register(names(makers), pkgname, env)
    for (model in todo) {
        makers[[model]]()
    }
    invisible(todo)
}

# The models that still have to be registered. Every engine this package
# registers lists the package as a dependency, which is how its own earlier
# registrations are told apart from those of other packages.
models_to_register <- function(models, pkgname, env = parsnip::get_model_env()) {

    known <- intersect(models, env$models)
    deps  <- lapply(known, registered_dependencies, env = env)
    own   <- vapply(deps, function(pkgs) pkgname %in% unlist(pkgs), logical(1))

    foreign <- known[!own]
    if (length(foreign)) {
        # The package that registered a model is usually a dependency of every engine
        engine_deps <- unlist(deps[!own], recursive = FALSE)
        common      <- if (length(engine_deps)) Reduce(intersect, engine_deps) else character()
        cli::cli_abort(
            c(
                "Another package already registered these parsnip models: {.val {foreign}}.",
                "i" = if (length(common)) "All of their engines depend on {.pkg {common}}.",
                "i" = paste(
                    "Two packages that define the same models, such as this package and",
                    "upstream modeltime, cannot be loaded in one R session. Restart R and load only one of them."
                )
            ),
            call = NULL
        )
    }

    setdiff(models, known)
}

# The packages each engine of a registered model depends on (a list with one
# character vector per engine)
registered_dependencies <- function(model, env) {
    pkgs <- env[[paste0(model, "_pkgs")]]
    if (is.null(pkgs) || !"pkg" %in% names(pkgs)) return(list())
    lapply(pkgs$pkg, as.character)
}
