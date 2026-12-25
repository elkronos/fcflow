#' Type label of a Model Table in a tibble
#'
#' Sets the label that tibble shows for a list column of Model Tables.
#'
#' @param x	A `fc_tbl` object.
#' @return The string `"fc_tbl"`.
#' @importFrom tibble type_sum
#' @keywords internal
#' @export
type_sum.fc_tbl <- function(x) {
    stringr::str_glue("fc_tbl")
}

#' @importFrom tibble type_sum
#' @export
type_sum.recursive <- function(x) {
    class(x) <- class(x)[stringr::str_detect(class(x), "recursive", negate = TRUE)]
    type_sum(x)
}

#' @importFrom tibble type_sum
#' @export
type_sum.recursive_panel <- function(x) {
    class(x) <- class(x)[stringr::str_detect(class(x), "recursive", negate = TRUE)]
    type_sum(x)
}

#' @importFrom tibble type_sum
#' @export
type_sum.ts_split_indicies <- function(x) {

    stringr::str_glue("split [{length(x$idx_train)}|{length(x$idx_test)}]")
}
