# PER-MODEL RESULTS ----

# TRUE when the class is exactly that of a tibble: not a data.frame, grouped,
# rowwise or another subclass. Base assignment (`[[<-`, `[`, `names<-`) then
# keeps the other attributes, as the dplyr verbs do.
is_tbl_df_class <- function(x) {
    identical(class(x), c("tbl_df", "tbl", "data.frame"))
}

# TRUE for such a tibble without other attributes. The dplyr verbs keep the
# attributes of their input, so code that builds a new tibble in their place
# needs this.
is_plain_tibble <- function(x) {
    is_tbl_df_class(x) &&
        all(names(attributes(x)) %in% c("names", "row.names", "class"))
}

# Forecast, calibrate and accuracy run each model on its own and combine the
# results with
#
#   data %>%
#       dplyr::mutate(.nested.col = results) %>%
#       dplyr::select(-<drop>) %>%
#       tidyr::unnest(cols = .nested.col)
#
# This builds the same tibble with the vctrs calls that tidyr::unnest() makes,
# without the cost of the three verbs. The columns of `data` other than `drop`
# are repeated for each row of the model's result: a data frame gives its
# rows, and NA (a model that failed) gives one row of missing values. When
# every result is NA, they stay as a logical `.nested.col` column.
#
# Returns NULL when the verbs could give something else or fail: results other
# than data frames and NA, a `drop` column that is missing, result columns
# that cannot be combined, or names that are repeated or not allowed. The
# callers then run the verbs, which give their usual result or error.
unnest_model_results <- function(data, results, drop = character(0)) {

    results <- unname(results)
    usable  <- vapply(results, function(x) is.data.frame(x) || identical(x, NA), logical(1))

    if (length(results) == 0 || !all(usable) || length(results) != nrow(data) ||
        !inherits(data, "tbl_df") || inherits(data, c("grouped_df", "rowwise_df")) ||
        anyDuplicated(names(data)) || !all(drop %in% names(data)) ||
        ".nested.col" %in% names(data)) {
        return(NULL)
    }

    rows <- tryCatch(vctrs::list_unchop(results), error = function(e) NULL)
    if (is.null(rows)) return(NULL)

    loc  <- rep(seq_along(results), vctrs::list_sizes(results))
    kept <- setdiff(names(data), drop)
    out  <- c(
        lapply(as.list(data)[kept], vctrs::vec_slice, i = loc),
        if (is.data.frame(rows)) as.list(rows) else list(.nested.col = rows)
    )

    if (!is_check_unique_names(names(out))) return(NULL)

    tibble::new_tibble(out, nrow = length(loc))
}

# TRUE when the names pass the check of tibble::tibble(), tidyr::unnest()
# and tidyr::pivot_wider(): no missing or empty names, none of the form `...`
# or `..1`, and no repeated names
is_check_unique_names <- function(nms) {
    is.character(nms) && tryCatch({
        vctrs::vec_as_names(nms, repair = "check_unique")
        TRUE
    }, error = function(e) FALSE)
}
