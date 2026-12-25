#' Tuning parameters for ADAM models
#'
#' These functions create `dials` parameters for tuning [adam_reg()].
#'
#' @inheritParams dials::learn_rate
#' @param values A vector of possible values.
#'
#' @details
#'  - `ets_model`: The type of ETS model. The defaults select or combine models:
#'      - "ZZZ" selects the model by information criterion.
#'      - "XXX" tests additive components only.
#'      - "YYY" selects between multiplicative components.
#'      - "CCC" combines the forecasts of the models with information criterion weights (Kolassa, 2011).
#'      - "PPP" selects between pure additive and pure multiplicative models.
#'      - "FFF" selects among all 30 types of models.
#'      - You can mix "Z", "X", "Y" and "C" with the classical components. For example, "CAY" combines models with an additive trend and either no or multiplicative seasonality. "P" and "F" do not mix with other letters.
#'      - `adam_reg()` also accepts a vector of models and selects the best, for example `c("ANN", "AAA")`.
#'  - `loss`: The loss function to optimize:
#'      - "likelihood" maximizes the likelihood of the `distribution`.
#'      - "MSE" is the mean squared error.
#'      - "MAE" is the mean absolute error.
#'      - "HAM" is the half absolute moment.
#'      - "LASSO" and "RIDGE" shrink the parameters of the model. The default values omit
#'        them because they need the penalty: combine `set_engine("adam", lambda = 0.1)` with
#'        `loss(values = c("likelihood", "LASSO"))`. With `lambda = 0` they do not shrink.
#'      - "TMSE" (trace mean squared error), "GTMSE" (geometric trace mean squared error),
#'        "MSEh" (error h steps ahead) and "MSCE" (mean squared cumulative error) use several
#'        steps ahead. The default values omit them because they need the horizon:
#'        combine `set_engine("adam", h = 12)` with `loss(values = c("MSE", "TMSE"))`.
#'  - `use_constant`: Whether to include a constant.
#'  - `regressors_treatment`: How to use the regressors.
#'  - `outliers_treatment`: How to treat outliers.
#'  - `outliers_ci`: The confidence level for detecting outliers when `outliers_treatment`
#'    is "use" or "select". The default range is 0.9 to 0.999.
#'  - `probability_model`: The model for the probability of occurrence.
#'  - `distribution`: The density function of the error term.
#'  - `information_criteria`: The information criterion for selecting or combining models.
#'  - `select_order`: Whether to select the ARIMA orders.
#'
#' For the ARIMA orders, use [non_seasonal_ar()], [non_seasonal_differences()],
#' [non_seasonal_ma()], [seasonal_ar()], [seasonal_differences()] and [seasonal_ma()].
#'
#' @returns A `dials` parameter.
#'
#' @examples
#' ets_model()
#'
#' use_constant()
#'
#' regressors_treatment()
#'
#' distribution()
#'
#' outliers_ci()
#'
#' @name adam_params


#' @export
#' @return A parameter
#' @rdname adam_params
ets_model <- function(values = c("ZZZ", "XXX", "YYY", "CCC", "PPP", "FFF")) {
    dials::new_qual_param(
        type      = "character",
        # default   = FALSE,
        values    = values,
        label     = c(ets_model = "ETS Model"),
        finalize  = NULL
    )
}

#' @export
#' @rdname adam_params
loss <- function(values = c("likelihood", "MSE", "MAE", "HAM")) {
    dials::new_qual_param(
        type      = "character",
        # default   = FALSE,
        values    = values,
        label     = c(loss = "Loss Function"),
        finalize  = NULL
    )
}


#' @export
#' @rdname adam_params
use_constant <- function(values = c(FALSE, TRUE)) {
    dials::new_qual_param(
        type      = "logical",
        # default   = FALSE,
        values    = values,
        label     = c(use_constant = "Logical, determining, whether the constant is needed in the model or not"),
        finalize  = NULL
    )
}


#' @export
#' @rdname adam_params
regressors_treatment <- function(values = c("use", "select", "adapt")) {
    dials::new_qual_param(
        type      = "character",
        # default   = "use",
        values    = values,
        label     = c(regressors_treatment = "The variable defines what to do with the provided explanatory variables."),
        finalize  = NULL
    )
}

#' @export
#' @rdname adam_params
outliers_treatment <- function(values = c( "ignore", "use", "select")) {
    dials::new_qual_param(
        type      = "character",
        values    = values,
        # default   = "ignore",
        label     = c(outliers_treatment = "Defines what to do with outliers."),
        finalize  = NULL
    )
}

#' @export
#' @rdname adam_params
outliers_ci <- function(range = c(0.9, 0.999), trans = NULL) {
    dials::new_quant_param(
        type      = "double",
        range     = range,
        inclusive = c(TRUE, TRUE),
        trans     = trans,
        label     = c(outliers_ci = "Confidence Level for Outlier Detection"),
        finalize  = NULL
    )
}

#' @export
#' @rdname adam_params
probability_model <- function(values= c("none", "auto", "fixed", "general", "odds-ratio", "inverse-odds-ratio", "direct")) {
    dials::new_qual_param(
        type      = "character",
        # default   = "none",
        values    = values,
        label     = c(probability_model = "The type of model used in probability estimation."),
        finalize  = NULL
    )
}

#' @export
#' @rdname adam_params
distribution <- function(values = c("default", "dnorm", "dlaplace", "ds", "dgnorm", "dlnorm", "dinvgauss", "dgamma")) {
    dials::new_qual_param(
        type      = "character",
        # default   = "default",
        values    = values,
        label     = c(distribution = "What density function to assume for the error term."),
        finalize  = NULL
    )
}

#' @export
#' @rdname adam_params
information_criteria <- function(values    = c("AICc", "AIC", "BICc", "BIC")) {
    dials::new_qual_param(
        type      = "character",
        values    = values,
        # default   = "AICc",
        label     = c(information_criteria = "The information criterion to use in the model selection / combination procedure."),
        finalize  = NULL
    )
}

#' @export
#' @rdname adam_params
select_order <- function(values = c(FALSE, TRUE)) {
    dials::new_qual_param(
        type      = "logical",
        # default   = FALSE,
        values    = values,
        label     = c(select_order = "If TRUE, then the function will select the most appropriate order."),
        finalize  = NULL
    )
}
