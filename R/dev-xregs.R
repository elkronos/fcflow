#' Create a recipe for external regressors
#'
#' Builds a recipe that turns raw predictors into numeric columns a model can use as
#' external regressors (xregs). Use it in the fit function of a new model.
#'
#' @param data A data frame of predictors.
#' @param prepare `TRUE` (default) runs `recipes::prep()` on the recipe. Set to
#'  `FALSE` to get the unprepared recipe.
#' @param clean_names `TRUE` (default) cleans the column names with
#'  `janitor::make_clean_names()`. Spaces and special characters can otherwise make
#'  the dummy encoding fail.
#' @param dummy_encode `TRUE` (default) converts factor and character columns to
#'  dummy variables.
#' @param one_hot With `dummy_encode = TRUE`, `TRUE` makes one column per level and
#'  `FALSE` (default) makes one column fewer than there are levels.
#'
#' @return A `recipe`, prepared or not, or `NULL` when there are no regressors to
#'  use:
#'
#'  - `data` has a date column and nothing else.
#'  - A prepared recipe leaves no columns, for example because every column is
#'    constant. A message says so, at most once every 8 hours in a session.
#'  - The recipe fails. A warning gives the reason.
#'
#' @details
#'
#' The recipe has these steps:
#'
#' 1. Clean the column names.
#' 2. Remove constant columns.
#' 3. Convert ordered factors to unordered factors.
#' 4. Convert factor and character columns to dummy variables.
#' 5. Remove date columns.
#' 6. Remove columns that are constant after the earlier steps.
#'
#' @examples
#' library(dplyr)
#' library(timetk)
#' library(recipes)
#' library(lubridate)
#'
#' predictors <- m4_monthly %>%
#'     filter(id == "M750") %>%
#'     select(-value) %>%
#'     mutate(month = month(date, label = TRUE))
#' predictors
#'
#' # Create default recipe
#' xreg_recipe_spec <- create_xreg_recipe(predictors, prepare = TRUE)
#'
#' # Get the processed training data (for your fit function)
#' juice_xreg_recipe(xreg_recipe_spec)
#'
#' # Apply the prepared recipe to new data (for your predict function)
#' bake_xreg_recipe(xreg_recipe_spec, new_data = predictors)
#'
#' @export
create_xreg_recipe <- function(data, prepare = TRUE,
                               clean_names = TRUE,
                               dummy_encode = TRUE,
                               one_hot = FALSE) {
    UseMethod("create_xreg_recipe", data)
}

#' @export
create_xreg_recipe.default <- function(data, prepare = TRUE,
                                       clean_names = TRUE,
                                       dummy_encode = TRUE,
                                       one_hot = FALSE) {
    rlang::abort(paste0("No method for class", class(data)[1]))
}

#' @export
create_xreg_recipe.data.frame <- function(data, prepare = TRUE,
                                          clean_names = TRUE,
                                          dummy_encode = TRUE,
                                          one_hot = FALSE) {
    prepare_xreg_recipe_from_predictors(
        data         = data,
        prepare      = prepare,
        clean_names  = clean_names,
        dummy_encode = dummy_encode,
        one_hot      = one_hot)
}


#' Process external regressors with a recipe
#'
#' `juice_xreg_recipe()` returns the processed training data, for your fit function.
#' `bake_xreg_recipe()` processes new data, for your predict function. Both
#' take a recipe from [create_xreg_recipe()].
#'
#' @param recipe A prepared recipe, or `NULL`.
#' @param new_data A data frame to process with the recipe.
#' @param format One of:
#'  - `"tbl"` (default): Returns a tibble.
#'  - `"matrix"`: Returns a matrix. Logical data become numeric, and a column named
#'    `drift` or `intercept` becomes `xreg_drift` or `xreg_intercept`, because ARIMA
#'    models reserve these names.
#'
#' @return A tibble or a matrix, or `NULL` when `recipe` is `NULL`.
#'
#'  When the recipe leaves no columns, `juice_xreg_recipe()` returns `NULL` with a
#'  message (at most once every 8 hours in a session), and `bake_xreg_recipe()`
#'  returns data with no columns. When the recipe fails, `juice_xreg_recipe()`
#'  returns `NULL` with a warning, and `bake_xreg_recipe()` stops.
#'
#' @examples
#' library(dplyr)
#' library(timetk)
#' library(recipes)
#' library(lubridate)
#'
#' predictors <- m4_monthly %>%
#'     filter(id == "M750") %>%
#'     select(-value) %>%
#'     mutate(month = month(date, label = TRUE))
#' predictors
#'
#' # Create default recipe
#' xreg_recipe_spec <- create_xreg_recipe(predictors, prepare = TRUE)
#'
#' # Get the processed training data (for your fit function)
#' juice_xreg_recipe(xreg_recipe_spec)
#'
#' # Apply the prepared recipe to new data (for your predict function)
#' bake_xreg_recipe(xreg_recipe_spec, new_data = predictors)
#'
#' @name recipe_helpers
NULL

#' @export
#' @rdname recipe_helpers
juice_xreg_recipe <- function(recipe, format = c("tbl", "matrix")) {

    xreg_recipe <- recipe
    format      <- format[1]

    if (!is.null(xreg_recipe)) {

        xreg_juiced <- tryCatch({
            xreg_juiced <- recipes::bake(xreg_recipe, new_data = NULL)
        }, error = function(e) {
            warning(
                call. = FALSE,
                "Failed to process regressors. Proceeding without regressors.\n",
                conditionMessage(e)
            )
            xreg_juiced <- NULL
            return(xreg_juiced)
        })

        # A recipe that removed every regressor gives an n x 0 table, which
        # the forecast engines reject as xreg
        if (!is.null(xreg_juiced) && ncol(xreg_juiced) == 0) {
            inform_no_xregs()
            xreg_juiced <- NULL
        }

    } else {
        xreg_juiced <- NULL
    }

    if (!is.null(xreg_juiced)) {
        if (format == "tbl") {
            xreg_juiced <- tibble::as_tibble(xreg_juiced)
        }
        if (format == "matrix") {
            xreg_juiced <- xreg_as_matrix(xreg_juiced)
        }
    }

    return(xreg_juiced)
}

#' @export
#' @rdname recipe_helpers
bake_xreg_recipe <- function(recipe, new_data, format = c("tbl", "matrix")) {

    xreg_recipe <- recipe
    format      <- format[1]

    if (!is.null(xreg_recipe)) {
        xreg_baked <- xreg_recipe %>% recipes::bake(new_data)

        if (format == "tbl") {
            xreg_baked <- tibble::as_tibble(xreg_baked)
        }
        if (format == "matrix") {
            xreg_baked <- xreg_as_matrix(xreg_baked)
        }

    } else {
        xreg_baked <- NULL
    }

    return(xreg_baked)
}


# XREG HELPERS ----

# as.matrix() gives a logical matrix when every column is logical, which
# forecast::Arima() and auto.arima() reject
xreg_as_matrix <- function(data) {
    mat <- as.matrix(data)
    if (is.logical(mat)) storage.mode(mat) <- "double"
    # forecast.Arima() takes a coefficient named "drift" as its own drift term
    # and predict.Arima() one named "intercept" as the mean
    reserved <- colnames(mat) %in% c("drift", "intercept")
    colnames(mat)[reserved] <- paste0("xreg_", colnames(mat)[reserved])
    mat
}

prepare_xreg_recipe_from_predictors <- function(data, prepare = TRUE,
                                                clean_names = TRUE,
                                                dummy_encode = TRUE,
                                                one_hot = FALSE) {

    xregs <- TRUE
    if (ncol(data) == 1) {
        possible_idx <- dplyr::pull(data, 1)
        if (timetk::is_date_class(possible_idx)) {
            xregs <- FALSE
        }
    }

    # Make a copy of the data to ensure names align if cleaned
    data_copy <- data
    if (clean_names) {
        data_copy <- janitor::clean_names(data)
    }

    if (xregs) {

        recipe_spec <- tryCatch({

            # Create recipe for dummy variables. The steps select columns
            # with xreg_selector() so that they keep no reference to the
            # training data in this frame.
            recipe_spec <- recipes::recipe(~ ., data = data)

            # Clean names
            if (clean_names) {
                recipe_spec <- recipe_spec %>%
                    recipes::step_rename_at(
                        !!xreg_selector(dplyr::everything()),
                        fn = janitor::make_clean_names
                    )

            }

            # Remove constant columns first: step_dummy() fails on a column
            # with one level, and the model would lose every regressor. The
            # `id` keeps recipes from drawing a random one, which would change
            # the results of engines that use random numbers.
            recipe_spec <- recipe_spec %>%
                recipes::step_zv(!!xreg_selector(recipes::all_predictors()), id = "zv_constant")

            # Convert any ordered factors to factors
            names_ordered <- names(data_copy)[purrr::map_lgl(data_copy, is.ordered)]

            if (length(names_ordered) > 0) {
                recipe_spec <- recipe_spec %>%
                    recipes::step_mutate(
                        !!xreg_selector(dplyr::across(dplyr::any_of(!!names_ordered), !!factor_unordered))
                    )
            }

            # Convert factors to dummies
            names_factor <- names(data_copy)[purrr::map_lgl(data_copy, is.factor)]

            names_character <- names(data_copy)[purrr::map_lgl(data_copy, is.character)]

            if (length(c(names_factor, names_character)) > 0 && dummy_encode) {
                recipe_spec <- recipe_spec %>%
                    recipes::step_dummy(!!xreg_selector(recipes::all_nominal()), one_hot = one_hot)
            }

            # Drop any date features
            names_date <- names(data_copy)[purrr::map_lgl(data_copy, timetk::is_date_class)]

            if (length(c(names_date)) > 0) {
                recipe_spec <- recipe_spec %>%
                    recipes::step_rm(!!xreg_selector(dplyr::any_of(!!names_date)))
            }

            # Remove any zero variance predictors
            recipe_spec <- recipe_spec %>%
                recipes::step_zv(!!xreg_selector(recipes::all_predictors()))

            if (prepare) {
                recipe_spec <- recipe_spec %>%
                    recipes::prep()
            }

            recipe_spec

        }, error = function(e) {
            msg <- conditionMessage(e)
            cli::cli_warn(c(
                "Failed to return valid external regressors. Proceeding without regressors.",
                x = "{msg}"
            ))
            return(NULL)
        })

        # Every regressor removed (for example all constant in the training
        # window): return NULL so the engines fit without xreg
        if (prepare && !is.null(recipe_spec) && ncol(recipes::bake(recipe_spec, new_data = NULL)) == 0) {
            inform_no_xregs()
            recipe_spec <- NULL
        }

    } else {
        recipe_spec <- NULL
    }

    return(recipe_spec)

}

# Column selector for the steps of the xreg recipe. A step keeps its
# selectors as quosures, and a quosure keeps the environment it was created
# in. Created in prepare_xreg_recipe_from_predictors(), that environment holds
# the training data and the recipe itself, and every fitted model would carry
# them. These quosures keep the base environment instead, so column names go
# into the expression with `!!`.
xreg_selector <- function(expr) {
    rlang::new_quosure(rlang::enexpr(expr), env = baseenv())
}

# Ordered factors become regular factors before dummy encoding. The function
# is made with the base environment: one written in
# prepare_xreg_recipe_from_predictors() would keep that frame. It goes into
# the step_mutate(dplyr::across()) call as a value.
factor_unordered <- rlang::new_function(
    rlang::exprs(x = ),
    quote(factor(x, ordered = FALSE)),
    env = baseenv()
)

# A fitted model keeps its xreg recipe only to bake new data. After prep(),
# the template holds the processed training data, and bake() uses only its
# columns, so fitted models store the recipe with a zero-row template and
# retained = FALSE. (This is what prep(retain = FALSE) stores, but that warns
# when a step has skip = TRUE.) juice() and bake(new_data = NULL) then fail
# with recipes' own error instead of returning zero rows.
drop_recipe_training_data <- function(recipe) {
    if (!is.null(recipe) && !is.null(recipe$template)) {
        recipe$template <- recipe$template[0, ]
        recipe$retained <- FALSE
    }
    recipe
}

# Dropping constant regressors leaves the model unchanged for the engines
# that accept them, so this is a message rather than a warning. rlang shows
# it at most once every 8 hours in a session.
inform_no_xregs <- function() {
    rlang::inform(
        "Every external regressor is constant in the training data, so the model is fit without regressors.",
        .frequency    = "regularly",
        .frequency_id = "fcflow_no_xregs"
    )
}




# OLD ----

# prep_xreg_matrix_from_df_fit <- function(xreg_df) {
#     xreg_matrix <- NULL
#     if (ncol(xreg_df) > 0) {
#
#         # Checks
#         validate_non_bad_class_data(xreg_df, bad_classes = c("character"))
#         validate_non_unique_contrasts(xreg_df)
#         validate_unused_factor_levels(xreg_df)
#
#         xreg_model_frame   <- hardhat::model_frame(~ ., xreg_df)
#         xreg_model_matrix  <- hardhat::model_matrix(xreg_model_frame$terms, xreg_model_frame$data)
#
#         xreg_matrix <- xreg_model_matrix %>%
#             drop_columns_with_single_value() %>%
#             as.matrix()
#
#     }
#     return(xreg_matrix)
# }
#
# prep_xreg_matrix_from_df_predict <- function(xreg_df, xreg_terms) {
#     xreg_matrix <- NULL
#     if (ncol(xreg_df) > 0) {
#
#         xreg_model_frame   <- hardhat::model_frame(~ ., xreg_df)
#         xreg_model_matrix  <- hardhat::model_matrix(xreg_model_frame$terms, xreg_model_frame$data)
#
#         xreg_matrix <- xreg_model_matrix %>%
#             as.matrix()
#
#         xreg_matrix <- xreg_matrix[,xreg_terms]
#
#         if (length(xreg_matrix) == 0) {
#             xreg_matrix <- NULL
#         } else if (ncol(xreg_matrix) == 0) {
#             xreg_matrix <- NULL
#         }
#
#     }
#     return(xreg_matrix)
# }
#
#
# drop_columns_with_single_value <- function(data) {
#
#     results_tbl <- check_non_unique_contrasts(data)
#
#     names_failed <- results_tbl %>%
#         dplyr::filter(fail_check) %>%
#         dplyr::pull(key)
#
#     data %>%
#         dplyr::select(-dplyr::one_of(names_failed))
#
# }
