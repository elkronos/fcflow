# New data for a recursive forecast that starts after row `n_known` of
# `data` (of each series when `id` names the id column): the next `n_new`
# rows, with the outcome `value` set to NA and the lags that `lag_fun`
# computes from the known rows and these NA values. Recursive tests use it
# instead of rows that keep their true values, so a forecast that reads a
# true value or a lag of one gives NA instead of passing.
recursive_new_data <- function(data, n_known, n_new, lag_fun, id = NULL) {
    id   <- if (is.null(id)) character() else id
    rows <- n_known + seq_len(n_new)
    data %>%
        dplyr::group_by(dplyr::across(dplyr::all_of(id))) %>%
        dplyr::slice_head(n = n_known + n_new) %>%
        dplyr::mutate(value = replace(value, rows, NA)) %>%
        dplyr::ungroup() %>%
        lag_fun() %>%
        dplyr::group_by(dplyr::across(dplyr::all_of(id))) %>%
        dplyr::slice(rows) %>%
        dplyr::ungroup()
}
