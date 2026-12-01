# RECURSIVE ----

#' Create a Recursive Time Series Model from a Parsnip or Workflow Regression Model
#'
#' @param object An object of `model_fit` or a fitted `workflow` class
#' @param transform A transformation performed on `new_data` after
#' each step of recursive algorithm.
#'
#' * __Transformation Function:__ Must have one argument `data` (see examples)
#'
#' @param train_tail A tibble with tail of training data set.
#' In most cases it'll be required to create some variables
#' based on dependent variable.
#' @param ... Not currently used.
#' @param id (Optional) An identifier that can be provided to perform a panel forecast.
#'  A single quoted column name (e.g. `id = "id"`).
#' @param chunk_size The size of the smallest lag used in `transform`. If the
#' smallest lag necessary is n, the forecasts can be computed in chunks of n,
#' which can dramatically improve performance. Defaults to 1. Non-integers are
#' coerced to integer, e.g. `chunk_size = 3.5` will be coerced to integer via
#' `as.integer()`.
#'
#' `chunk_size` must not be larger than the smallest lag. The rows of a chunk
#' are predicted together, so a lag that points to an earlier row of the same
#' chunk has no value yet and is `NA`. Models that propagate missing values
#' return `NA` for those predictions, and for later ones that depend on them,
#' with a warning. Models that accept missing predictors (for example
#' xgboost) return predictions from the missing lags without a warning. The
#' outcome values in `new_data` are never used after the first chunk. The
#' first chunk is predicted from the lags already in `new_data`, so with a
#' larger `chunk_size` its later rows use lags of actual values when
#' calibrating on test data, which a real forecast does not have.
#'
#' @return An object with added `recursive` class
#'
#' @details
#'
#' __What is a Recursive Model?__
#'
#' A _recursive model_ uses predictions to generate
#' new values for independent features. These features are typically
#' lags used in autoregressive models. It's important to understand that
#' a recursive model is only needed when the __Lag Size < Forecast Horizon.__
#'
#'
#' __Why is Recursive needed for Autoregressive Models with Lag Size < Forecast Horizon?__
#'
#' When the lag length is less than the forecast horizon,
#' a problem exists were missing values (`NA`) are
#' generated in the future data. A solution that `recursive()` implements
#' is to iteratively fill these missing values in with values generated
#' from predictions.
#'
#' __Recursive Process__
#'
#' When producing forecast, the following steps are performed:
#'
#' 1. Computing forecast for first row of new data.
#' The first row cannot contain NA in any required column.
#' 2. Filling i-th place of the dependent variable column with
#' already computed forecast.
#' 3. Computing missing features for next step, based on
#' already calculated prediction. These features are computed
#' with on a tibble object made from binded `train_tail` (i.e. tail of
#' training data set) and `new_data` (which is an argument of predict function).
#' 4. Jumping into point 2., and repeating rest of steps till the for-loop is ended.
#'
#' Because each step uses the point prediction of the previous step,
#' `predict()` returns numeric point predictions only (`type = NULL` or
#' `type = "numeric"`) and errors for other types such as `"pred_int"`. Use
#' [fc_calibrate()] to get prediction intervals.
#'
#' __Recursion for Panel Data__
#'
#' Panel data is time series data with multiple groups identified by an ID column.
#' The `recursive()` function can be used for Panel Data with the following modifications:
#'
#' 1. Supply an `id` column as a quoted column name
#'
#' 2. Replace [tail()] with [panel_tail()] to use tails for each time series group.
#'
#' 3. Every `id` in `new_data` needs its last rows in `train_tail`. `predict()`
#' errors when no `id` of `new_data` has rows there and an `id` has more than
#' `chunk_size` rows in `new_data`. For an `id` without rows, the lags after
#' its first chunk are `NA`, so its predictions there are usually `NA`, with a
#' warning.
#'
#' __Data Order__
#'
#' Lags are computed from `train_tail` followed by `new_data` in row order.
#' Both must be sorted by date (within each `id` for panel data), and
#' `new_data` must start one time step after the last date in `train_tail`.
#' `predict()`, [fc_calibrate()] and [fc_forecast()] warn when
#' `train_tail` or `new_data` is out of date order, or when `new_data` starts
#' on or before the last `train_tail` date. They do not detect missing dates
#' between `train_tail` and `new_data`, because series that skip weekends,
#' holidays or nights have regular jumps between dates.
#'
#' [fc_refit()] replaces `train_tail` with the last rows of the refit
#' data in date order. It keeps the number of rows of the old `train_tail`;
#' for panel data it keeps, for every `id`, as many rows as the longest old
#' tail. After a refit, `train_tail` ends where the refit data ends, so
#' calibrating on data from inside the refit period gives lags from the wrong
#' dates and triggers the warning.
#'
#' @seealso
#' - [panel_tail()] - Used to generate tails for multiple time series groups.
#'
#' @examples
#'
#' \donttest{
#' # Libraries & Setup ----
#' library(parsnip)
#' library(dplyr)
#' library(tidyr)
#' library(timetk)
#'
#' # ---- SINGLE TIME SERIES (NON-PANEL) -----
#'
#' m750
#'
#' FORECAST_HORIZON <- 24
#'
#' m750_extended <- m750 %>%
#'     group_by(id) %>%
#'     future_frame(
#'         .length_out = FORECAST_HORIZON,
#'         .bind_data  = TRUE
#'     ) %>%
#'     ungroup()
#'
#' # TRANSFORM FUNCTION ----
#' # - Function runs recursively that updates the forecasted dataset
#' lag_roll_transformer <- function(data){
#'     data %>%
#'         # Lags
#'         tk_augment_lags(value, .lags = 1:12) %>%
#'         # Rolling Features
#'         mutate(rolling_mean_12 = lag(slidify_vec(
#'             value, .f = mean, .period = 13, .align = "right", .partial = TRUE
#'         ), 1))
#' }
#'
#' # Data Preparation
#' m750_rolling <- m750_extended %>%
#'     lag_roll_transformer() %>%
#'     select(-id)
#'
#' train_data <- m750_rolling %>%
#'     drop_na()
#'
#' future_data <- m750_rolling %>%
#'     filter(is.na(value))
#'
#' # Modeling
#'
#' # Straight-Line Forecast
#' model_fit_lm <- linear_reg() %>%
#'     set_engine("lm") %>%
#'     # Use only date feature as regressor
#'     fit(value ~ date, data = train_data)
#'
#' # Autoregressive Forecast
#' model_fit_lm_recursive <- linear_reg() %>%
#'     set_engine("lm") %>%
#'     # Use date plus all lagged features
#'     fit(value ~ ., data = train_data) %>%
#'     # Add recursive() w/ transformer and train_tail
#'     recursive(
#'         transform  = lag_roll_transformer,
#'         train_tail = tail(train_data, FORECAST_HORIZON)
#'     )
#'
#' model_fit_lm_recursive
#'
#' # Forecasting
#' fc_table(
#'     model_fit_lm,
#'     model_fit_lm_recursive
#' ) %>%
#'     update_model_description(2, "LM - Lag Roll") %>%
#'     fc_forecast(
#'         new_data    = future_data,
#'         actual_data = m750
#'     ) %>%
#'     plot_fc_forecast(
#'         .interactive        = FALSE,
#'         .conf_interval_show = FALSE
#'     )
#'
#' # MULTIPLE TIME SERIES (PANEL DATA) -----
#'
#' m4_monthly
#'
#' FORECAST_HORIZON <- 24
#'
#' m4_extended <- m4_monthly %>%
#'     group_by(id) %>%
#'     future_frame(
#'         .length_out = FORECAST_HORIZON,
#'         .bind_data  = TRUE
#'     ) %>%
#'     ungroup()
#'
#' # TRANSFORM FUNCTION ----
#' # - NOTE - We create lags by group
#' lag_transformer_grouped <- function(data){
#'     data %>%
#'         group_by(id) %>%
#'         tk_augment_lags(value, .lags = 1:FORECAST_HORIZON) %>%
#'         ungroup()
#' }
#'
#' m4_lags <- m4_extended %>%
#'     lag_transformer_grouped()
#'
#' train_data <- m4_lags %>%
#'     drop_na()
#'
#' future_data <- m4_lags %>%
#'     filter(is.na(value))
#'
#' # Modeling Autoregressive Panel Data
#' model_fit_lm_recursive <- linear_reg() %>%
#'     set_engine("lm") %>%
#'     fit(value ~ ., data = train_data) %>%
#'     recursive(
#'         id         = "id", # We add an id = "id" to specify the groups
#'         transform  = lag_transformer_grouped,
#'         # We use panel_tail() to grab tail by groups
#'         train_tail = panel_tail(train_data, id, FORECAST_HORIZON)
#'     )
#'
#' fc_table(
#'     model_fit_lm_recursive
#' ) %>%
#'     fc_forecast(
#'         new_data    = future_data,
#'         actual_data = m4_monthly,
#'         keep_data   = TRUE
#'     ) %>%
#'     group_by(id) %>%
#'     plot_fc_forecast(
#'         .interactive = FALSE,
#'         .conf_interval_show = FALSE
#'     )
#'
#' }
#'
#' @export
recursive <- function(object, transform, train_tail, id = NULL, chunk_size = 1, ...){
    UseMethod("recursive")
}

# Classes that recursive() adds
recursive_classes <- c("recursive", "recursive_panel")

#' @export
recursive.model_fit <- function(object, transform, train_tail, id = NULL, chunk_size = 1, ...) {

    dot_list <- list(...)

    .class_obj <- if(!is.null(id)){"recursive_panel"} else {"recursive"}

    if (!is.numeric(chunk_size) || chunk_size < 1){
        rlang::abort("'chunk_size' must be an integer >= 1.")
    }

    object$spec[["forecast"]]   <- .class_obj
    object$spec[["transform"]]  <- if(!is.null(id)){.prepare_panel_transform(transform)} else {.prepare_transform(transform)}
    object$spec[["train_tail"]] <- train_tail
    object$spec[["id"]]         <- id
    object$spec[["chunk_size"]] <- as.integer(chunk_size)

    # Workflow: Need to pass in the y_var
    object$spec[["y_var"]]      <- dot_list$y_var # Could be NULL or provided by workflow

    # Drop a recursive class from an earlier call so classes do not stack up
    .class <- setdiff(class(object), recursive_classes)

    class(object) <- c(.class[1], .class_obj, .class[-1])

    object
}

#' @export
recursive.workflow <- function(object, transform, train_tail, id = NULL, chunk_size = 1, ...) {

    # object$fit$fit$fit$spec[["forecast"]] <- "recursive"
    # object$fit$fit$fit$spec[["transform"]] <- .prepare_transform(transform)
    # object$fit$fit$fit$spec[["train_tail"]] <- train_tail

    mld         <- object %>% workflows::extract_mold()
    y_var       <- names(mld$outcomes)

    if (!is.numeric(chunk_size) || chunk_size < 1){
        rlang::abort("'chunk_size' must be an integer >= 1.")
    }

    if (is.null(id)){

        object$fit$fit <- recursive(
            object     = object$fit$fit,
            transform  = transform,
            train_tail = train_tail,
            chunk_size = as.integer(chunk_size),
            y_var      = y_var
        )
        # Refitting calls recursive() again, so drop any earlier recursive class
        class(object) <- c("recursive", setdiff(class(object), recursive_classes))
    } else {

        object$fit$fit <- recursive(
            object     = object$fit$fit,
            transform  = transform,
            train_tail = train_tail,
            id         = id,
            chunk_size = as.integer(chunk_size),
            y_var      = y_var
        )
        class(object) <- c("recursive_panel", setdiff(class(object), recursive_classes))

    }


    object
}



#' @export
print.recursive <- function(x, ...) {

    if (inherits(x, "model_fit")) {
        cat("Recursive [parsnip model]\n\n")
    } else if (inherits(x, "workflow")) {
        cat("Recursive [workflow]\n\n")
    } else {
        cat("Recursive [ensemble]\n\n")
    }

    y <- x
    class(y) <- class(y)[class(y) %>% stringr::str_detect("recursive", negate = TRUE)]
    print(y)
    invisible(x)
}

#' @export
print.recursive_panel <- function(x, ...) {

    if (inherits(x, "model_fit")) {
        cat("Recursive [parsnip model]\n\n")
    } else if (inherits(x, "workflow")) {
        cat("Recursive [workflow]\n\n")
    } else {
        cat("Recursive [ensemble]\n\n")
    }

    y <- x
    class(y) <- class(y)[class(y) %>% stringr::str_detect("recursive_panel", negate = TRUE)]
    print(y)
    invisible(x)
}


#' @export
predict.recursive <- function(object, new_data, type = NULL, opts = list(), ...) {

    check_recursive_type(type)

    if (nrow(new_data) == 0) {
        return(tibble::tibble(.pred = numeric(0)))
    }

    if (inherits(object, "model_fit")) {
        # print("Recursive Model fit")
        ret <- predict_recursive_model_fit(object, new_data, type = type, opts = opts, ...)
    } else if (inherits(object, "workflow")) {
        # print("Recursive Workflow")
        ret <- predict_recursive_workflow(object, new_data, type = type, opts = opts, ...)
    } else {
        cli::cli_abort(
            "Recursive prediction needs a fitted parsnip model or a workflow, not {.obj_type_friendly {object}}."
        )
    }

    return(ret)

}


#' @export
predict.recursive_panel <- function(object, new_data, type = NULL, opts = list(), ...) {

    check_recursive_type(type)

    if (nrow(new_data) == 0) {
        return(tibble::tibble(.pred = numeric(0)))
    }

    if (inherits(object, "model_fit")) {
        # print("Recursive Model fit")
        ret <- predict_recursive_panel_model_fit(object, new_data, type = type, opts = opts, ...)
    } else if (inherits(object, "workflow")) {
        # print("Recursive Workflow")
        ret <- predict_recursive_panel_workflow(object, new_data, type = type, opts = opts, ...)
    } else {
        cli::cli_abort(
            "Recursive prediction needs a fitted parsnip model or a workflow, not {.obj_type_friendly {object}}."
        )
    }

    return(ret)

}

# SINGLE TIME SERIES DISPATCH ----

predict_recursive_model_fit <- function(object, new_data, type = NULL, opts = list(), ...,
                                        .check_order = TRUE) {

    recursive_predict_fit(
        object,
        new_data,
        pred_fun     = recursive_model_pred_fun(object, type = type, opts = opts, ...),
        .check_order = .check_order
    )
}

predict_recursive_workflow <- function(object, new_data, type = NULL, opts = list(), ...) {
    workflow <- object

    if (!workflow$trained) {
        rlang::abort("Workflow has not yet been trained. Do you need to call `fit()`?")
    }

    fit <- workflow$fit$fit

    # Check date order on the raw new_data. The forged predictors often do
    # not include the date column.
    check_recursive_continuity(fit$spec$train_tail, new_data)

    mld          <- get_workflow_mold(workflow)
    forged       <- hardhat::forge(new_data, mld$blueprint)
    new_data     <- forged$predictors

    predict_recursive_model_fit(fit, new_data, type = type, opts = opts, ..., .check_order = FALSE)
}

# PANEL DISPATCH ----

predict_recursive_panel_model_fit <- function(object, new_data, type = NULL, opts = list(), ...,
                                              .check_order = TRUE) {

    recursive_predict_fit(
        object,
        new_data,
        pred_fun     = recursive_model_pred_fun(object, type = type, opts = opts, ...),
        panel        = TRUE,
        .check_order = .check_order
    )
}

predict_recursive_panel_workflow <- function(object, new_data, type = NULL, opts = list(), ...) {
    workflow <- object

    # Fix - When ID is dummied
    id <- workflow$fit$fit$spec$id
    df_id = new_data %>% dplyr::select(dplyr::all_of(id))

    if (!workflow$trained) {
        rlang::abort("Workflow has not yet been trained. Do you need to call `fit()`?")
    }

    # Check date order on the raw new_data. The forged predictors often do
    # not include the date column.
    check_recursive_continuity(workflow$fit$fit$spec$train_tail, new_data, id = id)

    mld          <- get_workflow_mold(workflow)
    forged       <- hardhat::forge(new_data, mld$blueprint)
    new_data     <- forged$predictors

    # Fix - When ID is dummied
    if (!is.null(id)) {
        if (!id %in% names(new_data)) {
            new_data <- new_data %>%
                dplyr::bind_cols(df_id)
            workflow$fit$fit$spec$remove_id <- TRUE
        }
    }

    # print(new_data)

    fit <- workflow$fit$fit

    predict_recursive_panel_model_fit(fit, new_data, type = type, opts = opts, ..., .check_order = FALSE)
}

# RECURSIVE LOOP ----

#' Recursive prediction loop
#'
#' The one loop behind every recursive prediction: `predict()` of recursive
#' parsnip models and workflows, for a single series and for panel data.
#' Code that changes how each step is predicted passes its own `pred_fun`
#' and leaves the loop as it is.
#'
#' The loop predicts `new_data` in chunks of `chunk_size` rows (per series
#' for panel data). The first chunk is predicted from `new_data` as given.
#' For each later chunk, the loop writes the predictions so far into the
#' outcome column of `train_tail` followed by `new_data`, with the outcome
#' of the rows not predicted yet set to `NA`, recomputes the chunk's features
#' with `transform` and predicts the chunk.
#'
#' The prediction function is called once per chunk as
#' `pred_fun(data, horizon = horizon)`:
#'
#' * `data` holds the rows of the chunk with the columns of the first chunk:
#'   the columns of `new_data`, for panel data without the internal row
#'   number `rowid..`, and without the id column when `remove_id` is `TRUE`.
#'   A panel chunk is ordered by id, not in the row order of `new_data`.
#' * `horizon` is an integer vector with the position of each row of `data`
#'   within its series in `new_data` (1 for the first row of each series).
#'   It is the forecast horizon when `new_data` starts one step after
#'   `train_tail`.
#' * It returns one numeric prediction per row of `data`, in the same order,
#'   as a vector or as a data frame with a `.pred` column. These values are
#'   the predictions that the loop returns, and later chunks compute their
#'   lags from them. A wrong number of values aborts.
#'
#' `recursive_model_pred_fun()` makes the default prediction function, the
#' parsnip predictions of the model. Other uses pass their own:
#'
#' * Post-processing (tailor): predict with the parsnip fit, then apply the
#'   trained post-processor, so later lags read the adjusted values. Pass it
#'   to `recursive_predict_fit()` from `predict_recursive_workflow()` and
#'   `predict_recursive_panel_workflow()`.
#' * Recursive ensembles: predict each member model on `data` and combine
#'   the predictions. The ensemble keeps the settings that `recursive()`
#'   stores and passes them to this loop.
#' * Direct multi-step models: use `horizon` to pick the model of each row.
#'
#' @param new_data The rows to predict.
#' @param pred_fun The prediction function described above.
#' @param transform The transform that `recursive()` stored:
#'   `.prepare_transform()` output for a single series,
#'   `.prepare_panel_transform()` output for panel data. A value that is not
#'   a function aborts.
#' @param train_tail The last rows of the training data (of each series for
#'   panel data).
#' @param y_var Name of the outcome column.
#' @param chunk_size Number of rows (per series) predicted together.
#' @param id Name of the id column for panel data, `NULL` for a single series.
#' @param remove_id `TRUE` when the model does not take the id column as a
#'   predictor (an id that the workflow's recipe turned into dummy columns).
#' @param .check_order Warn when `train_tail` and `new_data` are out of date
#'   order. Workflows check the raw `new_data` before forging and pass
#'   `FALSE`.
#'
#' @return A tibble with one numeric column `.pred`, one row per row of
#'   `new_data`, in the row order of `new_data`.
#'
#' @noRd
recursive_predict_loop <- function(new_data, pred_fun, transform, train_tail, y_var,
                                   chunk_size = 1L, id = NULL, remove_id = NULL,
                                   .check_order = TRUE) {

    # The frames call transform(). A value that is not a function would make
    # R find base::transform() instead, which returns the window unchanged.
    if (!is.function(transform)) {
        rlang::abort(
            "`transform` must be the function that `.prepare_transform()` or `.prepare_panel_transform()` returns."
        )
    }

    if (nrow(new_data) == 0) {
        return(tibble::tibble(.pred = numeric(0)))
    }

    ids_without_tail <- NULL

    if (!is.null(id)) {

        .id <- rlang::sym(id)

        unique_id_new_data <- new_data %>% dplyr::select(!! .id) %>% unique() %>% dplyr::pull()

        unique_id_train_tail <- train_tail %>% dplyr::select(!! .id) %>% unique() %>% dplyr::pull()

        if (length(dplyr::setdiff(unique_id_train_tail, unique_id_new_data)) >= 1){
            train_tail <- train_tail %>% dplyr::filter(!! .id %in% .env$unique_id_new_data)
        }

        # Ids of new_data without rows in train_tail have no history for their lags.
        # The first chunk uses the lags already in new_data, so the tail is only
        # needed when an id has more rows than chunk_size.
        ids_without_tail <- setdiff(as.character(unique_id_new_data), as.character(unique_id_train_tail))
        if (length(ids_without_tail) == length(unique_id_new_data) &&
            max(table(new_data[[id]], useNA = "ifany")) > chunk_size) {
            rlang::abort(c(
                paste0(
                    "`train_tail` has no rows for any id in `new_data` (id ",
                    format_recursive_ids(ids_without_tail), ")."
                ),
                "i" = paste(
                    "Recursive panel predictions continue each series from its rows in `train_tail`.",
                    "Create `train_tail` with `panel_tail()` from data that includes these ids."
                )
            ))
        }
    }

    if (.check_order) {
        check_recursive_continuity(train_tail, new_data, id = id)
    }

    # Predictions are written into the outcome column
    new_data   <- recursive_double_outcome(new_data, y_var)
    train_tail <- recursive_double_outcome(train_tail, y_var)

    frame <- if (is.null(id)) {
        recursive_frame_single(new_data, train_tail, transform, y_var, chunk_size)
    } else {
        recursive_frame_panel(new_data, train_tail, transform, y_var, chunk_size, id, remove_id)
    }

    # y_hist is the outcome column of train_tail followed by new_data. It
    # receives each chunk's predictions before the next chunk's features are
    # computed. The frame combines train_tail and new_data only after the
    # first chunk is predicted, so the warnings of that prediction come
    # before an error from combining them. history() writes the first chunk,
    # so each chunk is written once.
    #
    # Every row starts as NA. A panel chunk holds the rows that the transform
    # returns, so a row that the transform drops gets no prediction. It stays
    # NA, and the NA warning below reports it.
    .preds <- rep(NA_real_, nrow(new_data))
    y_hist <- NULL

    for (i in seq_len(frame$n_steps)) {
        step    <- frame$step(i, y_hist)
        preds_i <- recursive_pred_column(pred_fun(step$data, horizon = step$horizon))
        check_recursive_preds(preds_i, length(step$rows))

        .preds[step$rows] <- preds_i
        if (i == 1) {
            y_hist <- frame$history(preds_i)
        } else {
            y_hist[frame$n_tail + step$rows] <- preds_i
        }
    }

    warn_recursive_na(.preds[frame$later_rows], chunk_size, ids_without_tail = ids_without_tail)

    tibble::tibble(.pred = .preds)
}

# The loop for a recursive parsnip model_fit, with the settings that
# recursive() stored in its spec. `panel = TRUE` for recursive_panel models.
recursive_predict_fit <- function(object, new_data, pred_fun, panel = FALSE, .check_order = TRUE) {

    y_var <- object$spec$y_var
    if (is.null(y_var)) {
        y_var <- object$preproc$y_var
    }

    recursive_predict_loop(
        new_data     = new_data,
        pred_fun     = pred_fun,
        transform    = object$spec[["transform"]],
        train_tail   = object$spec$train_tail,
        y_var        = y_var,
        chunk_size   = object$spec$chunk_size,
        id           = if (panel) object$spec$id,
        remove_id    = if (panel) object$spec$remove_id,
        .check_order = .check_order
    )
}

# The default prediction function of the loop: the parsnip predictions of a
# model_fit, with the type, options and dots that predict() received
recursive_model_pred_fun <- function(object, type = NULL, opts = list(), ...) {
    function(data, horizon) {
        parsnip::predict.model_fit(object, new_data = data, type = type, opts = opts, ...)
    }
}

# Each step must give one numeric prediction per row
check_recursive_preds <- function(preds, n_rows) {
    if ((is.numeric(preds) || is.logical(preds)) && length(preds) == n_rows) {
        return(invisible(NULL))
    }
    rlang::abort(paste0(
        "A recursive step needs one numeric prediction per row: ",
        "the prediction function returned ", length(preds), " ",
        if (is.numeric(preds) || is.logical(preds)) "value" else paste0("<", class(preds)[1], "> value"),
        if (length(preds) == 1) "" else "s",
        " for ", n_rows, " row", if (n_rows == 1) "" else "s", "."
    ))
}

# LOOP FRAMES ----
# The rows of each chunk and the data that its predictions read. A frame
# holds:
#   n_steps     number of chunks
#   step(i, y_hist)
#               the data, rows and horizons of chunk i, with the features
#               computed from y_hist (chunk 1 uses new_data as given)
#   history(first_preds)
#               combines train_tail and new_data, with the predictions of
#               the first chunk written into the outcome column of new_data,
#               and returns y_hist: the outcome of train_tail followed by
#               new_data, NA after the first chunk. The loop calls it once,
#               after the first chunk is predicted and before step 2.
#   n_tail      number of train_tail rows before new_data in y_hist
#   later_rows  rows of new_data after the first chunk

# Single series: chunk i holds rows idx_sets[[i]] of new_data. Its window
# runs from its first row to its last row plus the number of train_tail rows,
# counted in train_tail followed by new_data, and the transform keeps the
# last rows of the window.
recursive_frame_single <- function(new_data, train_tail, transform, y_var, chunk_size) {

    n        <- nrow(new_data)
    idx_sets <- split(x = seq_len(n), f = (seq_len(n) - 1) %/% chunk_size)

    first_slice <- new_data %>%
        dplyr::slice_head(n = chunk_size)

    n_tail <- nrow(train_tail)

    # Without an outcome name (a parsnip fit_xy() with an outcome vector)
    # nothing is written into the outcome column
    write_y <- !is.null(y_var)

    # Rows after the first chunk are not predicted yet. Their outcome values
    # (the actuals when calibrating on test data) must not feed the lags, so
    # they are NA as in a real forecast.
    later_rows <- setdiff(seq_len(n), idx_sets[[1]])

    # train_tail followed by new_data, set by history()
    temp <- NULL

    history <- function(first_preds) {
        if (write_y) {
            # Adds the outcome column when new_data has none
            new_data[idx_sets[[1]], y_var] <- first_preds
        }
        temp <<- dplyr::bind_rows(train_tail, new_data)

        y_hist <- if (write_y) temp[[y_var]] else rep(NA_real_, nrow(temp))
        y_hist[n_tail + later_rows] <- NA
        y_hist
    }

    step <- function(i, y_hist) {
        rows <- idx_sets[[i]]
        if (i == 1) {
            return(list(data = first_slice, rows = rows, horizon = rows))
        }

        if (write_y) {
            temp[[y_var]] <- y_hist
        }

        transform_window_start <- min(rows)
        transform_window_end   <- max(rows) + n_tail

        .nth_slice <- transform(temp[transform_window_start:transform_window_end, ], length(rows))

        list(data = .nth_slice[names(first_slice)], rows = rows, horizon = rows)
    }

    list(
        n_steps    = length(idx_sets),
        step       = step,
        history    = history,
        n_tail     = n_tail,
        later_rows = later_rows
    )
}

# Panel data: chunk i holds the rows numbered idx_sets[[i]] within each id.
# The window of each id runs from that row to the last row of the chunk plus
# the longest train_tail of an id, and the transform keeps the rows of the
# chunk by their row number (rowid..). Predictions are matched back by
# (id, rowid..), so they land on the right rows however new_data is ordered.
recursive_frame_panel <- function(new_data, train_tail, transform, y_var, chunk_size, id, remove_id) {

    .id <- rlang::sym(id)

    group_size <- max(table(new_data[[id]]))

    idx_sets <- split(x = seq_len(group_size),
                      f = (seq_len(group_size) - 1) %/% chunk_size)

    new_data <- new_data %>%
        dplyr::group_by(!! .id) %>%
        dplyr::mutate(rowid.. = dplyr::row_number()) %>%
        dplyr::ungroup()

    # Row lookup: position in new_data of the k-th row of each id
    new_ids    <- as.character(new_data[[id]])
    grp_rows   <- split(seq_len(nrow(new_data)), factor(new_ids, levels = unique(new_ids)))
    flat_rows  <- unlist(grp_rows, use.names = FALSE)
    grp_offset <- stats::setNames(c(0L, cumsum(lengths(grp_rows)))[seq_along(grp_rows)], names(grp_rows))

    row_lookup <- function(data) {
        flat_rows[grp_offset[as.character(data[[id]])] + data$rowid..]
    }

    if (!y_var %in% names(new_data)) {
        new_data[[y_var]] <- NA_real_
    }

    # The columns the model predicts from: without rowid.., and without the
    # id when a recipe turned it into dummy columns
    model_columns <- function(slice) {
        if (isTRUE(remove_id)) {
            slice <- slice %>%
                dplyr::select(-(!! .id))
        }
        if ("rowid.." %in% names(slice)) {
            slice <- slice %>% dplyr::select(-rowid..)
        }
        slice
    }

    .first_slice <- new_data %>%
        dplyr::group_by(!! .id) %>%
        dplyr::slice_head(n = chunk_size) %>%
        dplyr::ungroup()

    first_rows    <- row_lookup(.first_slice)
    first_horizon <- .first_slice$rowid..
    .first_slice  <- model_columns(.first_slice)

    n_tail <- nrow(train_tail)

    # Rows after the first chunk of each id are not predicted yet. Their
    # outcome values (the actuals when calibrating on test data) must not
    # feed the lags, so they are NA as in a real forecast.
    later_rows <- setdiff(seq_len(nrow(new_data)), first_rows)

    # Set by history(): train_tail followed by new_data, the longest
    # train_tail of an id, and the row positions of each id in temp
    # (computed once instead of regrouping on every step)
    temp          <- NULL
    n_train_tail  <- NULL
    temp_grp_rows <- NULL

    history <- function(first_preds) {
        new_data[[y_var]][first_rows] <- first_preds
        temp <<- dplyr::bind_rows(train_tail, new_data)

        y_hist <- temp[[y_var]]
        y_hist[n_tail + later_rows] <- NA

        n_train_tail  <<- if (nrow(train_tail) == 0) 0L else max(table(train_tail[[id]]))
        temp_grp_rows <<- split(seq_len(nrow(temp)), temp[[id]])

        y_hist
    }

    step <- function(i, y_hist) {
        if (i == 1) {
            return(list(data = .first_slice, rows = first_rows, horizon = first_horizon))
        }

        transform_window_start <- min(idx_sets[[i]])
        transform_window_end   <- max(idx_sets[[i]]) + n_train_tail

        window_rows <- unlist(lapply(temp_grp_rows, function(r) {
            if (transform_window_start > length(r)) return(integer(0))
            r[transform_window_start:min(transform_window_end, length(r))]
        }), use.names = FALSE)

        temp[[y_var]] <- y_hist

        .nth_slice <- transform(temp[window_rows, ] %>%
                                    dplyr::group_by(!! .id),
                                idx_sets[[i]], id)

        list(
            data    = model_columns(.nth_slice)[names(.first_slice)],
            rows    = row_lookup(.nth_slice),
            horizon = .nth_slice$rowid..
        )
    }

    list(
        n_steps    = length(idx_sets),
        step       = step,
        history    = history,
        n_tail     = n_tail,
        later_rows = later_rows
    )
}


# PANEL TAIL ----

#' Filter the last N rows (Tail) for multiple time series
#'
#' @param data A data frame
#' @param id An "id" feature indicating which column differentiates the time series panels
#' @param n The number of rows to filter
#'
#' @return
#' A data frame
#'
#' @seealso
#' - [recursive()] - used to generate recursive autoregressive models
#'
#' @examples
#' library(timetk)
#'
#' # Get the last 6 observations from each group
#' m4_monthly %>%
#'     panel_tail(id = id, n = 6)
#'
#' @export
panel_tail <- function(data, id, n){

    id <- dplyr::ensym(id)

    ret <- data %>%
        tibble::rowid_to_column(var = "..row_id") %>%
        dplyr::group_by(!! id) %>%
        dplyr::slice_tail(n = n) %>%
        dplyr::ungroup() %>%
        dplyr::arrange(..row_id) %>%
        dplyr::select(-..row_id)

    return(ret)

}


# HELPERS ----

#' Prepare Recursive Transformations
#'
#' @param .transform A transformation function
#'
#' @return A function that applies a recursive transformation
#'
#' @rdname dot_prepare_transform
#' @keywords internal
#' @export
.prepare_transform <- function(.transform) {

    if (inherits(.transform, "recipe")) {

        .recipe <- .transform

        if (!is_prepped_recipe(.recipe)) {
            .recipe <- recipes::prep(.recipe)
        }

        # The closure below keeps this frame. It only bakes new data, so keep
        # neither the unprepped recipe (whose template is the data given to
        # recipe()) nor the processed training data in the prepped template.
        .recipe <- drop_recipe_training_data(.recipe)
        rm(.transform)

        .derived_features <- .recipe$term_info %>%
            dplyr::filter(source == "derived") %>%
            .$variable

        .transform_fun <- function(temp_new_data, chunk_size){
            temp_new_data <- temp_new_data %>%
                dplyr::select(-!!.derived_features)

            recipes::bake(.recipe, new_data = temp_new_data) %>%
                dplyr::slice_tail(n = as.integer(chunk_size))
                #dplyr::slice_tail(n = as.integer(new_data_size)) %>%
                #.[slice_idx, ]
        }
    } else if (inherits(.transform, "function")){
        .transform_fun <- function(temp_new_data, chunk_size){
            .transform(temp_new_data) %>%
                dplyr::slice_tail(n = as.integer(chunk_size))
                #dplyr::slice_tail(n = as.integer(new_data_size)) %>%
                #.[slice_idx, ]
        }
    }
    .transform_fun
}

#' @rdname dot_prepare_transform
#' @export
.prepare_panel_transform <- function(.transform) {

    if (inherits(.transform, "function")) {

        .transform_fun <- function(temp_new_data, slice_idx, id) {

            # A single ungrouped filter returns the same rows in the same
            # (original) order as splitting by id, filtering each group and
            # re-sorting by row id
            .transform(temp_new_data) %>%
                dplyr::ungroup() %>%
                dplyr::filter(rowid.. %in% .env$slice_idx)
        }
    } else if (inherits(.transform, "recipe")) {
        rlang::abort("Recursive Panel Data cannot use a recipe. Please use a transform function.")
    }

    .transform_fun
}

# PREDICTION TYPE ----
# Each step feeds its point prediction back into the lags of the next step,
# so recursive models can only return numeric point predictions.

check_recursive_type <- function(type) {
    if (!is.null(type) && !identical(type, "numeric")) {
        rlang::abort(paste0(
            "Recursive models only support numeric predictions ",
            "(`type = NULL` or `type = \"numeric\"`), not `type = \"",
            paste(type, collapse = "\", \""), "\"`. ",
            "Each step uses the point prediction of the previous step as a lag. ",
            "Use `fc_calibrate()` to get prediction intervals."
        ))
    }
    invisible(NULL)
}

# The `.pred` column of a parsnip prediction
recursive_pred_column <- function(ret) {
    if (!is.data.frame(ret)) return(ret)
    if (!".pred" %in% names(ret)) {
        rlang::abort("Recursive models need a numeric `.pred` column from the model's `predict()` method.")
    }
    ret$.pred
}

# NA PREDICTIONS ----
# Predictions after the first chunk use lags built from earlier predictions.
# They are NA when a lag points to a row that has no value yet: a row of the
# same chunk (chunk_size larger than the smallest lag) or a row before
# train_tail (train_tail shorter than the largest lag).

warn_recursive_na <- function(later_preds, chunk_size, ids_without_tail = NULL) {
    n_na <- sum(is.na(later_preds))
    if (n_na == 0) return(invisible(NULL))
    msg <- c(
        paste0(
            n_na, " recursive prediction", if (n_na == 1) " is" else "s are",
            " NA after the first chunk of `chunk_size` rows."
        ),
        "i" = paste0(
            "Lags computed during the recursion are NA when `chunk_size` (", chunk_size,
            ") is larger than the smallest lag in `transform`, or when `train_tail` ",
            "has fewer rows than the largest lag."
        )
    )
    if (length(ids_without_tail) > 0) {
        msg <- c(msg, "i" = paste0(
            "`train_tail` has no rows for id ", format_recursive_ids(ids_without_tail), "."
        ))
    }
    rlang::warn(msg)
}

# Integer or logical (all NA) outcome columns become double, so that
# predictions can be written into them
recursive_double_outcome <- function(data, y_var) {
    if (!is.null(y_var) && y_var %in% names(data)) {
        y <- data[[y_var]]
        if (is.integer(y) || is.logical(y)) {
            data[[y_var]] <- as.double(y)
        }
    }
    data
}

# DATE ORDER AND CONTINUITY ----
# Recursive predictions compute lags from train_tail followed by new_data in
# row order. That only gives the right lags when both are in date order and
# new_data starts one step after the last train_tail date.

# Name of the first date or date-time column, or NULL when there is none
recursive_index_col <- function(data) {
    idx_col <- tryCatch(
        timetk::tk_get_timeseries_variables(data)[1],
        error = function(e) NA_character_
    )
    if (length(idx_col) == 0 || is.na(idx_col)) NULL else idx_col
}

# Last n rows of data (per id for panel data) in date order. Refit stores
# these as the tail that recursive predictions continue from. Without a date
# column the row order is kept.
recursive_refit_tail <- function(data, n, id = NULL) {
    idx_col <- recursive_index_col(data)
    if (!is.null(idx_col)) {
        data <- data[order(data[[idx_col]], method = "radix"), , drop = FALSE]
    }
    if (is.null(id)) {
        dplyr::slice_tail(data, n = n)
    } else {
        panel_tail(data, id = !! id, n = n)
    }
}

format_recursive_ids <- function(ids, max_show = 5) {
    ids <- as.character(ids)
    if (length(ids) > max_show) {
        paste0(paste(ids[seq_len(max_show)], collapse = ", "), " and ", length(ids) - max_show, " more")
    } else {
        paste(ids, collapse = ", ")
    }
}

# Warns when new_data does not continue a series after its train_tail: rows
# out of date order, or new_data starting on or before the last tail date.
# Gaps after the tail are not checked. Series that skip weekends, holidays or
# nights have regular jumps between dates that look like gaps.
check_recursive_continuity <- function(train_tail, new_data, id = NULL) {

    idx_col <- recursive_index_col(train_tail)
    if (is.null(idx_col) || !idx_col %in% names(new_data)) return(invisible(NULL))
    if (nrow(train_tail) == 0 || nrow(new_data) == 0) return(invisible(NULL))

    tail_idx <- train_tail[[idx_col]]
    new_idx  <- new_data[[idx_col]]
    if (!identical(class(tail_idx), class(new_idx))) return(invisible(NULL))

    tail_idx <- as.numeric(tail_idx)
    new_idx  <- as.numeric(new_idx)

    if (is.null(id)) {
        tail_grp <- rep("1", length(tail_idx))
        new_grp  <- rep("1", length(new_idx))
    } else {
        tail_grp <- as.character(train_tail[[id]])
        new_grp  <- as.character(new_data[[id]])
    }

    tail_split <- split(tail_idx, factor(tail_grp, levels = unique(tail_grp)))
    new_split  <- split(new_idx, factor(new_grp, levels = unique(new_grp)))
    ids        <- intersect(names(new_split), names(tail_split))

    issues <- lapply(ids, function(g) {
        t_idx <- tail_split[[g]]
        n_idx <- new_split[[g]]
        if (all(is.na(t_idx)) || all(is.na(n_idx))) {
            return(c(unsorted = FALSE, overlap = FALSE))
        }
        last_tail <- max(t_idx, na.rm = TRUE)
        first_new <- min(n_idx, na.rm = TRUE)
        c(
            unsorted = is.unsorted(t_idx, na.rm = TRUE) || is.unsorted(n_idx, na.rm = TRUE),
            overlap  = first_new <= last_tail
        )
    })
    if (length(issues) == 0) return(invisible(NULL))
    issues <- do.call(rbind, issues)

    for_ids <- function(flag) {
        if (is.null(id)) "" else paste0(" for id ", format_recursive_ids(ids[issues[, flag]]))
    }

    msgs <- character(0)
    if (any(issues[, "unsorted"])) {
        msgs <- c(msgs, "*" = paste0("`train_tail` or `new_data` is not in date order", for_ids("unsorted"), "."))
    }
    if (any(issues[, "overlap"])) {
        msgs <- c(msgs, "*" = paste0("`new_data` starts on or before the last `train_tail` date", for_ids("overlap"), "."))
    }

    if (length(msgs) > 0) {
        rlang::warn(c(
            "Recursive predictions may use lags from the wrong dates:",
            msgs,
            "i" = paste(
                "Lags are computed from `train_tail` followed by `new_data` in row order,",
                "so both must be sorted by date and `new_data` must start one step after `train_tail`.",
                "After `fc_refit()`, `train_tail` holds the last rows of the refit data,",
                "so calibrating on data from before the end of the refit data is affected."
            )
        ))
    }

    invisible(NULL)
}

is_prepped_recipe <- function(recipe) {
    is_prepped <- FALSE
    if ("orig_lvls" %in% names(recipe)) {
        is_prepped <- TRUE
    }
    return(is_prepped)
}
