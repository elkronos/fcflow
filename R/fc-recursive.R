# RECURSIVE ----

#' Make a regression model recursive
#'
#' Lets a fitted model that uses lags of the outcome forecast further ahead than its smallest
#' lag. You do not need it when the smallest lag is at least as long as the forecast horizon.
#'
#' @param object A fitted parsnip model (`model_fit`) or `workflow`. Fit a parsnip model with a
#'  formula: `recursive()` does not accept models from `fit_xy()`. It also does not accept
#'  workflows with a tailor postprocessor.
#' @param transform A function with one argument, `data`, that returns the data with the lags
#'  and other features (see Examples). `predict()` runs it after each step.
#'
#'  * It may only look back. A feature that uses later rows, such as a centered rolling mean,
#'    differs between training and forecasting, because later rows are not known yet.
#'  * It must keep the rows to predict. Use steps such as `drop_na()` on the training data only.
#'  * It can leave out columns that the model does not use, but keep the id and date columns.
#'  * Define the values it uses, such as a vector of lags, inside the function. Parallel
#'    workers do not see a variable of your workspace, unless you copy it with
#'    `parallel_start(.export_vars = )`.
#'  * For a single series, it can also be a recipe.
#' @param train_tail A tibble with the last rows of the training data. It must cover the
#'  longest lag or window of `transform`. With fewer rows, `predict()` warns when a model that
#'  accepts missing predictors used lags that are missing, but that more rows would fill in.
#'  A series that is too young for a lag gives no warning. `predict()` recognizes it by the lags
#'  in `new_data`, which are then missing from the first row on, so compute these from the whole
#'  series. A rolling mean with `.partial = TRUE` or `na.rm = TRUE` can use too few values
#'  without a message.
#' @param ... Not used.
#' @param id The name of the column that identifies each time series, as a string (e.g.
#'  `id = "id"`). Needed for panel data only.
#' @param chunk_size The number of rows to predict in each step, a whole number. Default: 1. If
#'  the smallest lag in `transform` is n, set `chunk_size = n` to predict in fewer, faster steps.
#'
#' `chunk_size` must not be larger than the smallest lag, because a lag that points to an
#' earlier row of the same chunk is `NA`. Models that propagate missing values then return `NA`
#' for those rows, and for later rows that depend on them, with a warning. Models that accept
#' missing predictors (for example xgboost) return predictions without a warning.
#' @param date_var The name of the date column of the rows, as a string. The models keep it.
#'  It also tells the order of the rows, from which the lags are computed. `NULL` (the default)
#'  keeps the choice made earlier, if any. See [fc_calibrate()].
#'
#' @return The model with the added class `recursive`, or `recursive_panel` if you give an
#'  `id`.
#'
#' @details
#'
#' __How the Forecast Works__
#'
#' 1. `predict()` predicts the first chunk of `new_data` from the lags already in `new_data`.
#'    These rows cannot have `NA` in a column that the model needs.
#' 2. It writes the predictions into the outcome column.
#' 3. It applies `transform` to `train_tail` followed by `new_data`, which gives the features of
#'    the next chunk.
#' 4. It predicts that chunk and repeats from step 2 until all rows have a prediction.
#'
#' After the first chunk, `predict()` ignores the outcome values in `new_data`. If you calibrate
#' on test data with a larger `chunk_size`, the later rows of the first chunk use lags of
#' actual values, which a real forecast does not have.
#'
#' `predict()` returns numeric point predictions only (`type = NULL` or `type = "numeric"`) and
#' stops with an error for other types such as `"pred_int"`. Use [fc_calibrate()] to get
#' confidence intervals.
#'
#' Transform the outcome in the data before you compute the lags. A transformation in the model
#' formula or recipe, such as `log(value) ~ .`, mixes two scales in the lags, with a warning.
#'
#' __Panel Data__
#'
#' For several time series, set `id` to the name of the ID column, compute the lags by group in
#' `transform`, and create `train_tail` with [panel_tail()] instead of [tail()].
#'
#' `train_tail` needs the last rows of every `id` in `new_data`. For an `id` without rows, the
#' predictions after its first chunk are usually `NA`, with a warning. Models that accept missing
#' predictors return predictions, with a warning when they used lags that are missing because
#' of the missing rows. `predict()` stops with an error when `train_tail` has no rows for any
#' `id` and an `id` has more than `chunk_size` rows in `new_data`, and when an `id` in
#' `new_data` is `NA`.
#'
#' A feature that combines several series, such as the lag of the total over all ids, is right
#' only when `new_data` has the same dates for every `id` that the feature uses. When an `id` is
#' absent from `new_data` or has fewer rows than others, the feature is wrong without a warning.
#'
#' __Data Order__
#'
#' Sort `train_tail` and `new_data` by date (within each `id` for panel data), and start
#' `new_data` one time step after the last date in `train_tail`. `predict()` computes the lags
#' in row order.
#'
#' `predict()`, [fc_calibrate()] and [fc_forecast()] warn when the dates are out of order, or
#' when `new_data` starts on or before the last `train_tail` date. They do not detect missing
#' dates between the two, because series that skip weekends or holidays have regular jumps.
#'
#' [fc_refit()] replaces `train_tail` with the same number of last rows of the refit data, in
#' date order. For panel data, every `id` gets as many rows as the longest old tail. If you then
#' calibrate on data from inside the refit period, the lags come from the wrong dates and you
#' get the warning above.
#'
#' @seealso
#' - [panel_tail()] - Gets the last rows of each time series.
#'
#' @examples
#'
#' \donttest{
#' # Libraries & Setup
#' library(parsnip)
#' library(dplyr)
#' library(tidyr)
#' library(timetk)
#'
#' # Single time series (non-panel)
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
#' # Transform function
#' # - Runs after each step to update the features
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
#' # Multiple time series (panel data)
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
#' # Transform function
#' # - Computes the lags by group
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
recursive <- function(object, transform, train_tail, id = NULL, chunk_size = 1, ..., date_var = NULL){
    check_date_var_arg(date_var)
    UseMethod("recursive")
}

# The model with the name `date_var`. This name, or an earlier one, has to be a date of
# `train_tail` or one that the recipe makes.
name_recursive_date <- function(object, date_var, train_tail, call = rlang::caller_env()) {
    if (!is.null(date_var)) attr(object, "fc_date_var") <- date_var
    check_named_dates(list(object), dplyr::ungroup(train_tail), "train_tail", call = call)
    object
}

# Classes that recursive() adds
recursive_classes <- c("recursive", "recursive_panel")

#' @export
recursive.model_fit <- function(object, transform, train_tail, id = NULL, chunk_size = 1, ..., date_var = NULL) {

    dot_list   <- list(...)
    train_tail <- posixlt_to_posixct(train_tail)
    object     <- name_recursive_date(object, date_var, train_tail)

    .class_obj <- if(!is.null(id)){"recursive_panel"} else {"recursive"}

    check_chunk_size(chunk_size)
    transform <- if (!is.null(id)) .prepare_panel_transform(transform) else .prepare_transform(transform)
    check_recursive_id(id, train_tail)

    # fit_xy() does not store the name of the outcome
    if (length(dot_list$y_var %||% object$preproc$y_var) == 0) {
        cli::cli_abort(c(
            "{.fn recursive} cannot tell which column of {.arg train_tail} is the outcome of this model.",
            i = "Fit the model with {.fn fit} and a formula, or in a workflow, instead of {.fn fit_xy}."
        ), call = NULL)
    }

    warn_recursive_outcome(outcome_transform_model_fit(object, train_tail))

    object$spec[["forecast"]]   <- .class_obj
    object$spec[["transform"]]  <- transform
    object$spec[["train_tail"]] <- train_tail
    object$spec[["id"]]         <- id
    object$spec[["chunk_size"]] <- as.integer(chunk_size)

    object$spec[["index_col"]]  <- dot_list$index_col %||% recursive_model_index_col(object, train_tail, id)

    # Workflow: Need to pass in the y_var
    object$spec[["y_var"]]      <- dot_list$y_var # Could be NULL or provided by workflow

    # Drop a recursive class from an earlier call so classes do not stack up
    .class <- setdiff(class(object), recursive_classes)

    class(object) <- c(.class[1], .class_obj, .class[-1])

    object
}

#' @export
recursive.workflow <- function(object, transform, train_tail, id = NULL, chunk_size = 1, ..., date_var = NULL) {

    # object$fit$fit$fit$spec[["forecast"]] <- "recursive"
    # object$fit$fit$fit$spec[["transform"]] <- .prepare_transform(transform)
    # object$fit$fit$fit$spec[["train_tail"]] <- train_tail

    check_recursive_postprocessor(object)

    mld         <- object %>% workflows::extract_mold()
    y_var       <- names(mld$outcomes)
    train_tail  <- posixlt_to_posixct(train_tail)
    object      <- name_recursive_date(object, date_var, train_tail)

    check_recursive_id(id, train_tail)

    warn_recursive_outcome(outcome_transform_workflow(mld, train_tail))

    check_chunk_size(chunk_size)

    index_col <- recursive_model_index_col(object, train_tail, id)

    if (is.null(id)){

        object$fit$fit <- recursive(
            object     = object$fit$fit,
            transform  = transform,
            train_tail = train_tail,
            chunk_size = as.integer(chunk_size),
            y_var      = y_var,
            index_col  = index_col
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
            y_var      = y_var,
            index_col  = index_col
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

# `new_data` holds the predictors of the parsnip fit. For a workflow these are
# the forged ones, and `.raw` is a function that returns the raw rows behind
# them and forges updated rows (see recursive_raw_data()). `transform` works on
# raw rows, like the ones it was written for, and each later chunk then goes
# through the workflow's preprocessing before it is predicted.
predict_recursive_model_fit <- function(object, new_data, type = NULL, opts = list(), ...,
                                        .check_order = TRUE, .raw = NULL) {

    # SETUP ----
    y_var <- object$spec$y_var
    if (is.null(y_var)) {
        y_var      <- object$preproc$y_var
    }
    pred_fun   <- parsnip::predict.model_fit
    .transform <- object$spec[["transform"]]
    train_tail <- dplyr::ungroup(object$spec$train_tail)
    new_data   <- dplyr::ungroup(new_data)
    chunk_size <- object$spec$chunk_size

    if (.check_order) {
        check_recursive_continuity(train_tail, new_data, idx_col = object$spec$index_col)
    }

    idx_sets <- split(x = seq_len(nrow(new_data)),
                      f = (seq_len(nrow(new_data)) - 1) %/% chunk_size)

    # print({
    #     list(
    #         object,
    #         y_var,
    #         class(object),
    #         new_data,
    #         train_tail
    #     )
    # })


    # LOOP LOGIC ----
    .preds <- tibble::tibble(.pred = numeric(nrow(new_data)))

    pred_values <- function(new_data) {
        preds <- recursive_pred_column(pred_fun(object, new_data = new_data, type = type, opts = opts, ...))
        check_prediction_count(length(preds), nrow(new_data))
        preds
    }

    .first_slice <- new_data %>%
        dplyr::slice_head(n = chunk_size)

    raw <- NULL
    if (!is.null(.raw) && length(idx_sets) > 1) {
        raw      <- .raw(train_tail)
        new_data <- raw$data
    }

    # Predictions are written into the outcome column
    new_data   <- recursive_double_outcome(new_data, y_var)
    train_tail <- recursive_double_outcome(train_tail, y_var)

    .preds[idx_sets[[1]],] <- new_data[idx_sets[[1]], y_var] <- pred_values(.first_slice)

    # Rows after the first chunk are not predicted yet. Their outcome values
    # (the actuals when calibrating on test data) must not feed the lags, so
    # they are NA as in a real forecast.
    later_rows <- setdiff(seq_len(nrow(new_data)), idx_sets[[1]])
    new_data[later_rows, y_var] <- NA

     .temp_new_data <- dplyr::bind_rows(
         train_tail,
         new_data
     )

     n_train_tail <- nrow(train_tail)
     lag_cols     <- if (is.null(raw)) setdiff(model_fit_predictors(object, names(.first_slice)), y_var) else raw$used
     any_missing  <- FALSE

     if (length(idx_sets) > 1){
         for (i in 2:length(idx_sets)) {

             transform_window_start <- min(idx_sets[[i]])
             transform_window_end   <- max(idx_sets[[i]]) + n_train_tail

             transform_from <- function(start) {
                 .transform(.temp_new_data[start:transform_window_end,], length(idx_sets[[i]]))
             }
             .nth_slice <- tryCatch(
                 transform_from(transform_window_start),
                 fc_recursive_rows_removed = function(e) NULL
             )

             # The window holds as many earlier rows as train_tail. When
             # train_tail is shorter than the longest lag, a lag can point to
             # an earlier row that is known but outside the window.
             if (is.null(.nth_slice) || lacks_history(.nth_slice, lag_cols)) {
                 .nth_slice  <- transform_from(1L)
                 any_missing <- any_missing || lacks_history(.nth_slice, lag_cols)
             }

             .nth_slice <- if (is.null(raw)) {
                 .nth_slice[intersect(names(.first_slice), names(.nth_slice))]
             } else {
                 raw$forge(.nth_slice, idx_sets[[i]])
             }

             .preds[idx_sets[[i]],] <- .temp_new_data[idx_sets[[i]] + n_train_tail, y_var] <-
                 pred_values(.nth_slice)
         }
     }

    warn_recursive_na(.preds$.pred[later_rows], chunk_size)

    if (any_missing) {
        short <- find_short_tail(
            .temp_new_data, new_data, rep("1", nrow(.temp_new_data)),
            transform_rows = function(data) .transform(data, length(later_rows)),
            rows = later_rows, predicted = !is.na(.preds$.pred[later_rows]), cols = lag_cols,
            y_var = y_var, idx_col = object$spec$index_col, forge = raw$forge
        )
        if (length(short$rows) > 0) warn_recursive_short_tail(short$cols)
    }

    return(.preds)

}

predict_recursive_workflow <- function(object, new_data, type = NULL, opts = list(), ...) {
    workflow <- object

    if (!workflow$trained) {
        rlang::abort("Workflow has not yet been trained. Do you need to call `fit()`?")
    }

    check_recursive_postprocessor(workflow)

    fit <- workflow$fit$fit

    # Check date order on the raw new_data. The forged predictors often do
    # not include the date column.
    check_recursive_continuity(fit$spec$train_tail, new_data, idx_col = fit$spec$index_col)

    mld          <- get_workflow_mold(workflow)
    forged       <- hardhat::forge(new_data, mld$blueprint)
    raw          <- recursive_raw_data(new_data, forged$predictors, mld$blueprint, y_var = fit$spec$y_var)

    predict_recursive_model_fit(
        fit, forged$predictors, type = type, opts = opts, ..., .check_order = FALSE, .raw = raw
    )
}

# PANEL DISPATCH ----

# See predict_recursive_model_fit() for `.raw`
predict_recursive_panel_model_fit <- function(object, new_data, type = NULL, opts = list(), ...,
                                              .check_order = TRUE, .raw = NULL) {

    # SETUP ----
    y_var <- object$spec$y_var

    if (is.null(y_var)) {
        y_var <- object$preproc$y_var
    }

    pred_fun   <- parsnip::predict.model_fit
    .transform <- object$spec[["transform"]]
    train_tail <- object$spec$train_tail
    id         <- object$spec$id
    chunk_size <- object$spec$chunk_size

    .id <- dplyr::ensym(id)

    # Rows are grouped and looked up by the raw ids, because a recipe can
    # change the ids (factor(), step_normalize() on a numeric id)
    raw         <- NULL
    forged_data <- NULL
    if (!is.null(.raw)) {
        raw         <- .raw(train_tail)
        forged_data <- new_data
        new_data    <- raw$data
    }

    check_recursive_missing_id(new_data[[id]], id)

    unique_id_new_data <- new_data %>% dplyr::select(!! .id) %>% unique() %>% dplyr::pull()

    unique_id_train_tail <- train_tail %>% dplyr::select(!! .id) %>% unique() %>% dplyr::pull()

    if (length(dplyr::setdiff(unique_id_train_tail, unique_id_new_data)) >= 1){
        train_tail <- train_tail %>% dplyr::filter(!! .id %in% .env$unique_id_new_data)
    }

    # Ids of new_data without rows in train_tail have no history for their lags.
    # The first chunk uses the lags already in new_data, so the tail is only
    # needed when an id has more rows than chunk_size.
    ids_without_tail <- setdiff(refit_key_string(unique_id_new_data), refit_key_string(unique_id_train_tail))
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

    if (.check_order) {
        check_recursive_continuity(train_tail, new_data, id = id, idx_col = object$spec$index_col)
    }

    # Predictions are written into the outcome column
    new_data   <- recursive_double_outcome(new_data, y_var)
    train_tail <- recursive_double_outcome(train_tail, y_var)

    n_groups <- dplyr::n_distinct(new_data[[id]])
    group_size <- max(table(new_data[[id]]))

    idx_sets <- split(x = seq_len(group_size),
                      f = (seq_len(group_size) - 1) %/% chunk_size)

    # LOOP LOGIC ----
    new_data <- new_data %>%
        dplyr::group_by(!! .id) %>%
        dplyr::mutate(rowid.. = dplyr::row_number()) %>%
        dplyr::ungroup()

    # Row lookup: position in new_data of the k-th row of each id. Predictions
    # are matched back by (id, rowid..) so they land on the right rows no
    # matter how new_data is ordered.
    new_ids    <- refit_key_string(new_data[[id]])
    grp_rows   <- split(seq_len(nrow(new_data)), factor(new_ids, levels = unique(new_ids)))
    flat_rows  <- unlist(grp_rows, use.names = FALSE)
    grp_offset <- c(0L, cumsum(lengths(grp_rows, use.names = FALSE)))[seq_along(grp_rows)]

    row_lookup <- function(data) {
        # match(), because an empty string finds no element by name
        flat_rows[grp_offset[match(refit_key_string(data[[id]]), names(grp_rows))] + data$rowid..]
    }

    pred_values <- function(new_data) {
        preds <- recursive_pred_column(pred_fun(object, new_data = new_data, type = type, opts = opts, ...))
        check_prediction_count(length(preds), nrow(new_data))
        preds
    }

    # A row that `transform` removes gets no prediction, and stays NA
    .preds   <- rep(NA_real_, nrow(new_data))
    n_missed <- 0L

    if (!y_var %in% names(new_data)) {
        new_data[[y_var]] <- NA_real_
    }

    .first_slice <- new_data %>%
        dplyr::group_by(!! .id) %>%
        dplyr::slice_head(n = chunk_size) %>%
        dplyr::ungroup()

    target_rows <- row_lookup(.first_slice)

    if (!is.null(raw)) .first_slice <- forged_data[target_rows, , drop = FALSE]

    # Fix - When ID is dummied
    if (!is.null(object$spec$remove_id)) {
        if (object$spec$remove_id) {
            .first_slice <- .first_slice %>%
                dplyr::select(-(!! .id))
        }
    }

    if ("rowid.." %in% names(.first_slice)) {
        .first_slice <- .first_slice %>% dplyr::select(-rowid..)
    }

    preds_i <- pred_values(.first_slice)
    .preds[target_rows] <- preds_i
    new_data[[y_var]][target_rows] <- preds_i

    .temp_new_data <- dplyr::bind_rows(train_tail, new_data)
    n_tail_rows    <- nrow(train_tail)
    y_temp         <- .temp_new_data[[y_var]]

    # Rows after the first chunk of each id are not predicted yet. Their
    # outcome values (the actuals when calibrating on test data) must not
    # feed the lags, so they are NA as in a real forecast.
    later_rows <- setdiff(seq_len(nrow(new_data)), target_rows)
    y_temp[n_tail_rows + later_rows] <- NA

    n_train_tail <- if (nrow(train_tail) == 0) 0L else max(table(train_tail[[id]]))

    # Row positions of each id in .temp_new_data (train tail first, then new
    # data), computed once instead of regrouping on every step
    temp_grp_rows <- split(seq_len(nrow(.temp_new_data)), .temp_new_data[[id]])
    n_tail_by_id  <- purrr::map_int(temp_grp_rows, function(r) sum(r <= n_tail_rows))
    lag_cols      <- if (is.null(raw)) setdiff(model_fit_predictors(object, names(.first_slice)), y_var) else raw$used
    any_missing   <- FALSE

    if (length(idx_sets) > 1){
        for (i in 2:length(idx_sets)) {

            # The rows of the chunk and up to `n_before` rows before them,
            # counted from the end of each id's own tail: the tails can have
            # different lengths
            window_rows <- function(n_before) {
                unlist(purrr::map2(temp_grp_rows, n_tail_by_id, function(r, n_tail) {
                    first <- n_tail + min(idx_sets[[i]])
                    last  <- min(n_tail + max(idx_sets[[i]]), length(r))
                    if (first > last) return(integer(0))
                    r[max(1, first - n_before):last]
                }), use.names = FALSE)
            }

            .temp_new_data[[y_var]] <- y_temp

            transform_window <- function(n_before) {
                .transform(.temp_new_data[window_rows(n_before), ] %>%
                               dplyr::group_by(!! .id),
                           idx_sets[[i]], id)
            }
            .nth_slice <- transform_window(n_train_tail)
            n_expected <- length(window_rows(0))

            # When every tail is shorter than the longest lag, a lag can point
            # to an earlier row that is known but outside the window
            if (min(idx_sets[[i]]) > 1 &&
                (nrow(.nth_slice) < n_expected || lacks_history(.nth_slice, lag_cols))) {
                .nth_slice  <- transform_window(Inf)
                any_missing <- any_missing || lacks_history(.nth_slice, lag_cols)
            }

            n_missed <- n_missed + max(0L, n_expected - nrow(.nth_slice))
            if (nrow(.nth_slice) == 0) next

            target_rows <- row_lookup(.nth_slice)

            .nth_slice <- if (is.null(raw)) {
                .nth_slice[intersect(names(.first_slice), names(.nth_slice))]
            } else {
                raw$forge(.nth_slice, target_rows)
            }

            preds_i <- pred_values(.nth_slice)
            .preds[target_rows] <- preds_i
            y_temp[n_tail_rows + target_rows] <- preds_i
        }
    }

    if (n_missed > 0) {
        rlang::warn(c(
            paste0("`transform` removed ", n_missed, " of the rows to predict. Their predictions are NA."),
            "i" = recursive_dropped_rows_hint
        ), class = "fc_recursive_rows_removed")
    }
    if (sum(is.na(.preds[later_rows])) > n_missed) {
        warn_recursive_na(.preds[later_rows], chunk_size, ids_without_tail = ids_without_tail)
    }

    if (any_missing) {
        # With the ids that are not in new_data: a feature can use their rows
        new_data[[y_var]] <- utils::tail(y_temp, nrow(new_data))
        data <- dplyr::bind_rows(recursive_double_outcome(dplyr::ungroup(object$spec$train_tail), y_var), new_data)
        short <- find_short_tail(
            data, new_data, refit_key_string(data[[id]]),
            transform_rows = function(data) {
                data$rowid.. <- seq_len(nrow(data))
                wanted       <- nrow(data) - nrow(new_data) + later_rows
                out          <- .transform(dplyr::group_by(data, !! .id), wanted, id)
                vctrs::vec_slice(out, match(wanted, out$rowid..))
            },
            rows = later_rows, predicted = !is.na(.preds[later_rows]), cols = lag_cols,
            y_var = y_var, idx_col = object$spec$index_col, forge = raw$forge
        )
        if (length(short$rows) > 0) {
            warn_recursive_short_tail(short$cols, unique(new_ids[short$rows]), ids_without_tail)
        }
    }

    return(tibble::tibble(.pred = .preds))

}

predict_recursive_panel_workflow <- function(object, new_data, type = NULL, opts = list(), ...) {
    workflow <- object

    # Fix - When ID is dummied
    id <- workflow$fit$fit$spec$id
    df_id = new_data %>% dplyr::select(dplyr::all_of(id))

    if (!workflow$trained) {
        rlang::abort("Workflow has not yet been trained. Do you need to call `fit()`?")
    }

    check_recursive_postprocessor(workflow)

    # Check date order on the raw new_data. The forged predictors often do
    # not include the date column.
    check_recursive_continuity(
        workflow$fit$fit$spec$train_tail, new_data, id = id, idx_col = workflow$fit$fit$spec$index_col
    )

    mld          <- get_workflow_mold(workflow)
    forged       <- hardhat::forge(new_data, mld$blueprint)
    row_map      <- recursive_row_map(new_data, forged$predictors, mld$blueprint)
    df_id        <- df_id[row_map, , drop = FALSE]
    raw          <- recursive_raw_data(
        new_data, forged$predictors, mld$blueprint,
        y_var = workflow$fit$fit$spec$y_var, row_map = row_map
    )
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

    predict_recursive_panel_model_fit(
        fit, new_data, type = type, opts = opts, ..., .check_order = FALSE, .raw = raw
    )
}


# PANEL TAIL ----

#' Get the last rows of each time series
#'
#' Returns the last `n` rows of each series in panel data. Use it to create the `train_tail`
#' of a panel model in [recursive()].
#'
#' @param data A data frame, sorted by date within each series.
#' @param id The column that identifies the time series, unquoted.
#' @param n The number of rows to keep per series.
#'
#' @return
#' An ungrouped data frame with the selected rows in their original order.
#'
#' @seealso
#' - [recursive()] - Makes an autoregressive model recursive.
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

#' Prepare recursive transformations
#'
#' Wraps the `transform` of [recursive()] so that it returns only the rows to predict.
#'
#' @param .transform A transformation function. `.prepare_transform()` also accepts a recipe.
#'
#' @return A function that applies the transformation and keeps the rows to predict.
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

            rows_to_predict(temp_new_data, chunk_size, function(data) {
                recipes::bake(.recipe, new_data = data)
            })
        }
    } else if (inherits(.transform, "function")){
        .transform_fun <- function(temp_new_data, chunk_size){
            rows_to_predict(temp_new_data, chunk_size, .transform)
        }
    } else {
        abort_recursive_transform("a function or a recipe", .transform)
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
                restore_panel_rowid(temp_new_data, id) %>%
                dplyr::filter(rowid.. %in% .env$slice_idx)
        }
    } else if (inherits(.transform, "recipe")) {
        rlang::abort("Recursive Panel Data cannot use a recipe. Please use a transform function.")
    } else {
        abort_recursive_transform("a function", .transform)
    }

    .transform_fun
}

# A panel transform can drop the column that numbers the rows, for example with
# select(). It is put back when the rows are still the same ones in the same order.
restore_panel_rowid <- function(ret, data, id) {

    if ("rowid.." %in% names(ret)) return(ret)

    data      <- dplyr::ungroup(data)
    idx_col   <- recursive_index_col(data)
    key_cols  <- c(id, idx_col)
    same_rows <- nrow(ret) == nrow(data) && all(key_cols %in% names(ret)) &&
        all(vapply(key_cols, function(col) {
            identical(refit_key_string(ret[[col]]), refit_key_string(data[[col]]))
        }, logical(1)))

    if (!same_rows) {
        rlang::abort(c(
            "The rows that `transform` returned could not be matched to the rows to predict.",
            i = "Keep all columns, or keep the id and date columns and return the rows in the same order."
        ), call = NULL)
    }

    ret$rowid.. <- data$rowid..
    ret
}

# The last `n` rows of `data` after `transform`. Stops when `transform` removed some
# of them: the rows before would take their place.
#
# A transform that returns fewer rows may only have removed old ones. The dates
# of the last rows tell. When they differ, `transform` runs again on numbered
# rows. It can fail on the extra column, drop it or change it, so it runs only
# then, and its errors do not count. Without dates and numbers in the result, removed
# rows are not found.
rows_to_predict <- function(data, n, transform) {

    n   <- as.integer(n)
    ret <- dplyr::ungroup(transform(data))
    if (nrow(ret) >= nrow(data)) return(dplyr::slice_tail(ret, n = n))

    idx_col  <- recursive_index_col(data)
    has_date <- !is.null(idx_col) && idx_col %in% names(ret)
    dates    <- if (has_date) as.numeric(ret[[idx_col]])
    known    <- if (has_date) as.numeric(data[[idx_col]])
    if (has_date && identical(utils::tail(dates, n), utils::tail(known, n))) {
        return(dplyr::slice_tail(ret, n = n))
    }

    marks         <- as.character(seq_len(nrow(data)))
    data$rowid..  <- marks
    kept <- withr::with_preserve_seed(suppressMessages(suppressWarnings(
        tryCatch(as.list(transform(data))[["rowid.."]], error = function(e) NULL)
    )))
    removed <- if (is.null(kept)) {
        has_date && all(dates %in% known)
    } else {
        !all(utils::tail(marks, n) %in% kept)
    }
    if (removed) {
        rlang::abort(c(
            "`transform` removed rows that are to be predicted.",
            "i" = recursive_dropped_rows_hint
        ), class = "fc_recursive_rows_removed", call = NULL)
    }
    dplyr::slice_tail(ret, n = n)
}

recursive_dropped_rows_hint <- paste(
    "Steps such as `drop_na()` belong in the preparation of the training data, not in `transform`:",
    "the outcome of a row to predict is NA, and so is a lag that reaches back further than `train_tail`."
)

# ARGUMENT CHECKS ----

check_chunk_size <- function(chunk_size) {
    if (!is.numeric(chunk_size) || length(chunk_size) != 1 || !is.finite(chunk_size) ||
        chunk_size < 1 || chunk_size %% 1 != 0) {
        rlang::abort("'chunk_size' must be an integer >= 1.")
    }
    invisible(NULL)
}

check_recursive_id <- function(id, train_tail) {
    if (is.null(id)) return(invisible(NULL))
    if (!rlang::is_string(id)) {
        rlang::abort("`id` must be a quoted character string that is the name of an identifier column.", call = NULL)
    }
    if (!id %in% names(train_tail)) {
        cli::cli_abort(c(
            "`id` is not a column of `train_tail`: {.val {id}}.",
            i = "The columns of `train_tail` are {.val {names(train_tail)}}."
        ), call = NULL)
    }
    invisible(NULL)
}

# Rows without an id belong to no series, so there is no history to continue.
# Rows of train_tail without an id are not used.
check_recursive_missing_id <- function(ids, id) {
    n_na <- sum(is.na(refit_key_string(ids)))
    if (n_na == 0) return(invisible(NULL))
    rlang::abort(c(
        paste0(
            "The id column `", id, "` of `new_data` is missing (NA) in ", n_na,
            if (n_na == 1) " row." else " rows."
        ),
        "i" = "Recursive panel predictions continue each series by its id. Fill in the ids or remove these rows."
    ), call = NULL)
}

# Recursion predicts with the parsnip fit of a workflow, so a tailor would be
# skipped. fc_forecast() stops for the same workflows.
check_recursive_postprocessor <- function(object) {
    if ("tailor" %in% names(object$post$actions)) {
        rlang::abort(c(
            "Workflows with a tailor postprocessor are not supported.",
            i = "Recursive predictions would skip the postprocessor. Remove it with `workflows::remove_tailor()`."
        ), call = NULL)
    }
    invisible(NULL)
}

abort_recursive_transform <- function(expected, transform) {
    cli::cli_abort(
        "{.arg transform} must be {expected}, not {.obj_type_friendly {transform}}.",
        call = NULL
    )
}

# TRANSFORMED OUTCOMES ----
# Predictions are on the scale of the model's outcome and become lags of the
# rows in train_tail. When the model transforms the outcome itself (a formula
# such as log(value) ~ ., or step_log() on the outcome), train_tail holds
# untransformed values, and the lags mix both scales.

warn_recursive_outcome <- function(transformed) {
    if (!isTRUE(transformed)) return(invisible(NULL))
    rlang::warn(c(
        "The model transforms its outcome, so its recursive predictions are on the transformed scale.",
        "x" = "`transform` computes the lags after the first chunk from these predictions and from the outcome in `train_tail`. If `train_tail` holds untransformed values, the lags mix two scales and the forecast is wrong.",
        "i" = "Transform the outcome in the data before you compute the lags, fit the model and create `train_tail`, and leave the transformation out of the formula or recipe."
    ), class = "fc_recursive_outcome_transformed")
}

outcome_transform_model_fit <- function(object, train_tail) {
    lhs <- find_formula_lhs(object$preproc)
    # The formula interface keeps the formula in the fit only. A workflow's fit
    # has the outcome name `..y` there, and is checked by recursive.workflow().
    if (is.null(lhs) && identical(object$spec$method$fit$interface, "formula")) {
        lhs <- find_formula_lhs(object$fit)
    }
    if (is.null(lhs) || is.symbol(lhs)) return(FALSE)

    # as.numeric(value) is not another scale
    y_var  <- intersect(all.vars(lhs), names(train_tail))
    values <- if (length(y_var) > 0) tryCatch(
        suppressWarnings(suppressMessages(rlang::eval_tidy(lhs, data = train_tail, env = globalenv()))),
        error = function(e) NULL
    )
    if (!is.numeric(values)) return(TRUE)
    has_other_values(values, train_tail[[y_var[1]]])
}

# TRUE for a trained recipe step that is not run on new data, or that gives a
# row the same result whatever the other rows are. Steps not listed, such as
# step_mutate() and step_lag(), can use other rows.
is_row_wise_step <- function(step) {
    isTRUE(step$skip) || inherits(step, paste0("step_", c(
        "normalize", "center", "scale", "range", "log", "sqrt", "BoxCox", "YeoJohnson", "box_cox",
        "date", "time", "holiday", "timeseries_signature", "holiday_signature", "fourier",
        "dummy", "novel", "other", "unknown", "string2factor", "num2factor", "zv", "nzv", "corr", "lincomb",
        "rm", "select", "rename", "interact", "ns", "bs", "poly", "pca",
        "impute_mean", "impute_median", "impute_mode"
    )))
}

# TRUE for a recipe step that cleans or imputes values, or picks rows. These
# keep the scale of the outcome.
is_scale_keeping_step <- function(step) {
    grepl("impute|ts_clean|smooth|window|slidify|naomit|filter|slice|sample", class(step)[1])
}

# TRUE when `processed` holds values that are not in `raw`
has_other_values <- function(processed, raw) {
    processed <- processed[!is.na(processed)]
    length(processed) > 0 &&
        !all(signif(as.numeric(processed), 10) %in% signif(as.numeric(raw), 10))
}

# TRUE when the preprocessing of a workflow changes the outcome values of
# train_tail. Steps with skip = TRUE run on the training data only, but the
# model learns from their result, so they count. Values are compared as a set,
# because steps can also drop or reorder rows. FALSE when this cannot be told.
outcome_transform_workflow <- function(mld, train_tail) {

    y_var     <- names(mld$outcomes)
    blueprint <- mld$blueprint
    if (length(y_var) != 1) return(FALSE)

    # `train_tail` can lack the lags that `transform` computes
    ptypes <- blueprint$ptypes$predictors
    for (nm in setdiff(names(ptypes), names(train_tail))) {
        train_tail[[nm]] <- vctrs::vec_init(ptypes[[nm]], nrow(train_tail))
    }

    if (!inherits(blueprint$recipe, "recipe")) {
        # A formula names a transformed outcome by its expression
        if (y_var %in% names(train_tail)) return(FALSE)
        processed <- tryCatch(
            suppressWarnings(suppressMessages(
                hardhat::forge(train_tail, blueprint, outcomes = TRUE)$outcomes[[1]]
            )),
            error = function(e) NULL
        )
        raw <- intersect(names(blueprint$ptypes$outcomes), names(train_tail))
        if (!is.numeric(processed) || length(raw) == 0) return(TRUE)
        return(has_other_values(processed, train_tail[[raw[1]]]))
    }
    if (!y_var %in% names(train_tail) || !is.numeric(train_tail[[y_var]])) return(FALSE)

    blueprint$recipe$steps <- lapply(blueprint$recipe$steps, function(step) {
        # Removing rows would remove those without lags
        step$skip <- is_scale_keeping_step(step)
        step
    })
    processed <- tryCatch(
        suppressWarnings(suppressMessages(
            hardhat::forge(train_tail, blueprint, outcomes = TRUE)$outcomes[[1]]
        )),
        error = function(e) NULL
    )
    is.numeric(processed) && has_other_values(processed, train_tail[[y_var]])
}

# RAW ROWS OF A WORKFLOW ----

# Row of new_data behind each forged row. Recursion needs it to continue the
# right rows.
recursive_row_map <- function(new_data, predictors, blueprint) {
    ts_col <- row_date_name(predictors)
    map    <- forged_row_map(new_data, predictors, ts_col, blueprint)
    if (is.null(map)) {
        rlang::abort(c(
            "Recursive prediction could not match the preprocessed rows to the rows of `new_data`.",
            i = "The recipe removed, added or reordered rows. Sort and filter `new_data` before predicting instead."
        ))
    }
    map
}

# Returns a function of train_tail that gives
# - data: the raw rows behind `predictors`, in the same order, for `transform`
# - forge(slice, rows): the predictors of `rows` after their columns took the
#   values that `transform` returned in `slice`
# All rows are forged again for each chunk, so steps that look at other rows
# see the same rows as in the first forge.
recursive_raw_data <- function(new_data, predictors, blueprint, y_var, outcomes = FALSE, row_map = NULL) {

    force(new_data); force(predictors); force(blueprint); force(y_var); force(outcomes)

    if (nrow(predictors) < nrow(new_data)) {
        rlang::warn(c(
            paste0("The recipe removed ", nrow(new_data) - nrow(predictors), " of ", nrow(new_data), " rows of `new_data`, which get no prediction."),
            "i" = "Lags of future rows are missing until the recursion fills them in. Use `step_naomit(skip = TRUE)`, the default, for a recursive model."
        ), class = "fc_recursive_rows_removed")
    }

    function(train_tail) {

        if (is.null(row_map)) row_map <- recursive_row_map(new_data, predictors, blueprint)

        current <- tibble::as_tibble(dplyr::ungroup(new_data))[row_map, , drop = FALSE]
        forged  <- tibble::as_tibble(predictors)

        # The rows are in the order of the forged rows already
        if (inherits(blueprint$recipe, "recipe")) blueprint <- without_row_order_steps(blueprint)

        # Steps that treat each row on its own need only the rows of the chunk
        by_row <- inherits(blueprint$recipe, "recipe") &&
            all(purrr::map_lgl(blueprint$recipe$steps, is_row_wise_step))

        # Lags of an integer outcome become double with the first prediction
        ptypes <- blueprint$ptypes$predictors
        is_int <- vapply(ptypes, function(x) is.integer(x) && !is.object(x), logical(1))
        ptypes[is_int] <- lapply(ptypes[is_int], as.double)
        blueprint$ptypes$predictors <- ptypes

        # `transform` also sees the columns that only the recipe creates
        data        <- current
        forged_only <- setdiff(names(forged), names(current))
        data[forged_only] <- forged[forged_only]

        # A column that the model does not use may have another type in train_tail
        needed <- c(names(blueprint$ptypes$predictors), y_var)
        for (nm in setdiff(intersect(names(data), names(train_tail)), needed)) {
            if (!index_types_combine(train_tail[[nm]], data[[nm]])) data[[nm]] <- NULL
        }

        used <- setdiff(names(blueprint$ptypes$predictors), y_var)

        forge <- function(slice, rows) {

            # The recipe reads only its own predictors. Other columns can have
            # types that differ between windows, such as the levels of an
            # ordered factor that `transform` creates.
            for (nm in intersect(intersect(names(slice), names(current)), used)) {
                current[[nm]] <<- replace_rows(current[[nm]], rows, slice[[nm]])
            }

            # The first forge raised the warnings of the recipe already
            input <- if (by_row) current[rows, , drop = FALSE] else current
            out   <- suppressWarnings(suppressMessages(
                hardhat::forge(input, blueprint, outcomes = outcomes)$predictors
            ))
            if (nrow(out) != nrow(input)) {
                rlang::abort("The recipe removed or added rows during the recursion. Recursive prediction needs one row for each row of `new_data`.")
            }
            if (!by_row) out <- out[rows, , drop = FALSE]

            # Columns that new_data does not have, but `transform` computes
            for (nm in intersect(forged_only, names(slice))) {
                if (!identical(slice[[nm]], forged[[nm]][rows])) out[[nm]] <- slice[[nm]]
            }
            out
        }

        list(data = data, forge = forge, used = used)
    }
}

# x[rows] <- value with the common type of both. Unchanged values keep x as is.
replace_rows <- function(x, rows, value) {
    if (identical(vctrs::vec_slice(x, rows), value)) return(x)
    # Ordered factors with other levels have no common type. The values are
    # matched by label.
    if (is.ordered(x) && is.factor(value) && !identical(levels(x), levels(value))) {
        value <- factor(as.character(value), levels = levels(x), ordered = TRUE)
    }
    ptype <- vctrs::vec_ptype_common(x, value)
    vctrs::vec_assign(vctrs::vec_cast(x, ptype), rows, vctrs::vec_cast(value, ptype))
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

# TRUE when a predictor that `transform` returned for the current chunk is
# missing, so a longer window may fill it
#
# Columns of `slice` that a fitted parsnip model predicts from, or all of them
# when the model does not say
model_fit_predictors <- function(object, columns) {
    preproc <- object$preproc
    used    <- if (!is.null(preproc$ptype)) {
        names(preproc$ptype)
    } else if (!is.null(preproc$terms)) {
        all.vars(stats::delete.response(stats::terms(preproc$terms)))
    } else {
        preproc$x_var %||% preproc$x_names
    }
    used <- intersect(columns, used)
    if (length(used) > 0) used else columns
}

lacks_history <- function(slice, cols) {
    any(vapply(intersect(cols, names(slice)), function(nm) anyNA(slice[[nm]]), logical(1)))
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

# Models that accept missing predictors return a prediction for these rows
# too, so the check needs another sign that `train_tail` is too short: `transform`
# runs once on `data` (train_tail, then new_data with the predictions), and again
# with made-up older rows before it. A predictor that is missing in the first run only
# needs more rows than `train_tail` has. When the tail covers the lags, older rows
# change nothing, whatever else is missing: a predictor of new_data, a gap in the
# history, a lead() at the end or 0 / 0.
#
# Whether older rows exist is not in `data`. `new_data` tells, because its lags come
# from the whole series: see has_older_rows().
#
# - ids: the ids of `data`
# - transform_rows: a function of `data`, with or without older rows, that returns
#   the transformed `rows`, in the same order
# - rows, predicted: positions in new_data after the first chunk, and whether they
#   have a prediction
# - forge: for a workflow, gives the predictors that reach the model. The recipe
#   can remove a lag, or replace it by columns such as principal components.
#
# Returns the rows that were predicted without a lag, and the names of these lags. This
# is a check only, so its errors do not count.
find_short_tail <- function(data, new_data, ids, transform_rows, rows, predicted, cols,
                            y_var, idx_col = NULL, forge = NULL) {

    quietly <- function(expr) {
        withr::with_preserve_seed(suppressMessages(suppressWarnings(
            tryCatch(expr, error = function(e) NULL)
        )))
    }
    none <- list(rows = integer(0), cols = character(0))

    slice <- quietly(transform_rows(data))
    if (is.null(slice)) return(none)

    n_tail  <- nrow(data) - nrow(new_data)
    new_ids <- utils::tail(ids, nrow(new_data))
    cols    <- Filter(
        function(nm) is.atomic(slice[[nm]]) && is.null(dim(slice[[nm]])) && anyNA(slice[[nm]]),
        intersect(cols, intersect(names(slice), names(new_data)))
    )
    open <- lapply(stats::setNames(nm = cols), function(nm) {
        predicted & is.na(slice[[nm]]) & has_older_rows(new_data[[nm]], new_ids)[rows]
    })
    lost   <- lapply(open, function(x) x & FALSE)
    filled <- slice

    # A value that is missing after a known one, as in a predictor with gaps
    after_known <- lapply(stats::setNames(nm = cols), function(nm) {
        known <- !is.na(slice[[nm]])
        for (r in split(seq_along(rows), new_ids[rows])) known[r] <- cummax(known[r]) == 1
        known
    })

    # The longest lag is not known, so the number of older rows grows. To save time it
    # does not grow for the values in `after_known`, because a longer lag would be
    # missing from the start. Large panels go in batches, those with the fewest rows
    # in train_tail first.
    n_by_id <- table(factor(ids[seq_len(n_tail)], levels = unique(new_ids)))
    n_older <- max(n_by_id, 8)
    sizes   <- unique(c(n_older, pmin(n_older * 8^(1:4), max(n_older, 1e4))))
    for (n in sizes) {
        is_open <- Reduce(`|`, open, rep(FALSE, length(rows)))
        if (!any(is_open)) break
        open_ids <- names(sort(n_by_id[unique(new_ids[rows[is_open]])]))
        batches  <- split(open_ids, (seq_along(open_ids) - 1) %/% max(1, 1e5 %/% n))
        for (batch in batches) {
            longer <- quietly(transform_rows(add_older_rows(data, ids, batch, n, y_var, idx_col)))
            found  <- FALSE
            for (nm in intersect(cols, names(longer))) {
                now <- open[[nm]] & !is.na(longer[[nm]])
                if (!any(now)) next
                found        <- TRUE
                filled[[nm]] <- replace_rows(filled[[nm]], which(now), longer[[nm]][now])
                lost[[nm]]   <- lost[[nm]] | now
                open[[nm]]   <- open[[nm]] & !now
            }
            if (!found) break
        }
        open <- Map(function(x, after) x & !after, open, after_known)
    }

    is_lost <- Reduce(`|`, lost, rep(FALSE, length(rows)))
    if (any(is_lost) && !is.null(forge)) {
        # A recipe step can fail when all values are missing. Then it reads the lag.
        same    <- quietly(vctrs::vec_equal(forge(filled, rows), forge(slice, rows), na_equal = TRUE))
        is_lost <- is_lost & !(same %||% FALSE)
    }
    is_lost <- which(is_lost)
    if (length(is_lost) == 0) return(none)
    list(rows = rows[is_lost], cols = names(Filter(function(x) any(x[is_lost]), lost)))
}

# TRUE for the rows whose value of a predictor needs no older rows than the series
# has. `x` is the predictor in new_data: it was computed from the whole series, but
# before the forecast, so a lag of a later row is NA. A row can be computed when
# new_data has its value, or has one for a row before it and none from there on. The lags of
# a young series are missing from the first row on.
has_older_rows <- function(x, ids) {
    known <- !is.na(x)
    ret   <- known
    for (r in split(seq_along(ids), ids)) {
        ret[r] <- known[r] | (cummax(known[r]) == 1 & rev(cummax(rev(known[r]))) == 0)
    }
    ret
}

# `n` made-up rows before the rows of `data`, for each of `add_ids`: repeated rows of
# the series without missing values, on earlier dates. The outcome rises, so lags differ.
add_older_rows <- function(data, ids, add_ids, n, y_var, idx_col = NULL) {
    series <- split(seq_along(ids), ids)[add_ids]
    older  <- vctrs::vec_slice(data, unlist(lapply(series, rep_len, length.out = n), use.names = FALSE))

    for (nm in names(older)) {
        gaps <- is.atomic(older[[nm]]) && is.null(dim(older[[nm]])) && anyNA(older[[nm]])
        if (gaps && !all(is.na(data[[nm]]))) {
            older[[nm]][is.na(older[[nm]])] <- data[[nm]][!is.na(data[[nm]])][1]
        }
    }
    older[[y_var]] <- older[[y_var]] + (1 + abs(older[[y_var]])) * rep(seq_len(n) / n, length(add_ids))

    idx_col <- recursive_index_col(data, idx_col)
    if (!is.null(idx_col)) {
        older[[idx_col]] <- do.call(c, unname(lapply(series, function(r) earlier_dates(data[[idx_col]][r], n))))
    }
    dplyr::bind_rows(older, data)
}

# `n` dates before the first of `x`, with the same step. Months, quarters and years
# have no fixed length.
earlier_dates <- function(x, n) {
    first <- min(x)
    back  <- n:1
    if (inherits(x, c("Date", "POSIXct"))) {
        months    <- stats::median(diff(sort(12 * lubridate::year(x) + lubridate::month(x))))
        month_end <- all(lubridate::mday(x) == lubridate::days_in_month(x))
        if (months >= 1 && (month_end || length(unique(lubridate::mday(x))) == 1)) {
            shift <- lubridate::days(if (month_end) 1 else 0)
            return(lubridate::add_with_rollback(first + shift, lubridate::period(month = -months * back)) - shift)
        }
    }
    steps <- diff(sort(unique(as.numeric(x))))
    first - back * (if (length(steps) > 0) stats::median(steps) else 1)
}

warn_recursive_short_tail <- function(cols, ids = NULL, ids_without_tail = NULL) {
    no_tail <- intersect(ids, ids_without_tail)
    msg <- c(
        paste0(
            "Recursive predictions", if (!is.null(ids)) paste0(" for id ", format_recursive_ids(ids)),
            " used missing lags, because `train_tail` has too few rows for ", format_recursive_ids(cols), "."
        ),
        "i" = paste(
            "The model or its recipe accepts missing predictors, so these predictions are not NA, but they can be wrong.",
            "`train_tail` needs at least as many rows", if (!is.null(ids)) "for each id", "as the longest lag or window in `transform`.",
            "If a series is shorter than that, `transform` must fill in its lags as they are filled in `new_data`."
        )
    )
    if (length(no_tail) > 0) {
        msg <- c(msg, "i" = paste0("`train_tail` has no rows for id ", format_recursive_ids(no_tail), "."))
    }
    rlang::warn(msg, class = "fc_recursive_short_tail")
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

# Name of the date column that orders the rows, or NULL when there is none. With
# several, such as the date a row was loaded, the one that the model uses. Lags are
# often its only predictors, and then it is the first one in whose order the rows of
# `train_tail` are.
recursive_model_index_col <- function(object, train_tail, id = NULL) {

    idx_cols <- timetk::tk_get_timeseries_variables(train_tail)
    if (length(idx_cols) <= 1) return(recursive_index_col(train_tail))
    if (!is.null(named_date(object))) {
        named <- named_index_name(object, train_tail)
        if (named %in% idx_cols) return(named)
    }

    used       <- model_date_columns(object, idx_cols)
    candidates <- if (length(used) > 0) used else idx_cols
    series     <- if (is.null(id)) rep("1", nrow(train_tail)) else refit_key_string(train_tail[[id]])
    ordered    <- vapply(candidates, function(col) {
        steps <- tapply(as.numeric(train_tail[[col]]), series, function(x) all(diff(x) > 0))
        isTRUE(all(steps))
    }, logical(1))
    c(candidates[ordered], candidates)[1]
}

# The date column of a recursive model. Those saved by earlier versions do not store it.
recursive_refit_index_col <- function(object) {
    spec <- if (inherits(object, "workflow")) object$fit$fit$spec else object$spec
    spec$index_col %||% recursive_model_index_col(object, dplyr::ungroup(spec$train_tail), spec$id)
}

# `idx_col` when `data` has it, or else the name of its first date or date-time
# column, or NULL when there is none
recursive_index_col <- function(data, idx_col = NULL) {
    if (!is.null(idx_col) && idx_col %in% names(data)) return(idx_col)
    idx_col <- tryCatch(
        timetk::tk_get_timeseries_variables(data)[1],
        error = function(e) NA_character_
    )
    if (length(idx_col) == 0 || is.na(idx_col)) NULL else idx_col
}

# Last n rows of data (per id for panel data) in date order. Refit stores
# these as the tail that recursive predictions continue from. Without a date
# column the row order is kept.
recursive_refit_tail <- function(data, n, id = NULL, idx_col = NULL) {
    data    <- dplyr::ungroup(data)
    idx_col <- recursive_index_col(data, idx_col)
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
check_recursive_continuity <- function(train_tail, new_data, id = NULL, idx_col = NULL) {

    idx_col <- recursive_index_col(train_tail, idx_col)
    if (is.null(idx_col) || !idx_col %in% names(new_data)) return(invisible(NULL))
    if (nrow(train_tail) == 0 || nrow(new_data) == 0) return(invisible(NULL))

    tail_idx <- train_tail[[idx_col]]
    new_idx  <- new_data[[idx_col]]
    dates    <- comparable_dates(tail_idx, new_idx)
    if (!same_date_type(dates[[1]], dates[[2]])) return(invisible(NULL))

    tail_idx <- as.numeric(dates[[1]])
    new_idx  <- as.numeric(dates[[2]])

    if (is.null(id)) {
        tail_grp <- rep("1", length(tail_idx))
        new_grp  <- rep("1", length(new_idx))
    } else {
        tail_grp <- refit_key_string(train_tail[[id]])
        new_grp  <- refit_key_string(new_data[[id]])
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
