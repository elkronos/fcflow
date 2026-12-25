#' Tidy eval helpers
#'
#' @description
#'
#' * \code{\link[rlang]{sym}()} creates a symbol from a string and
#'   \code{\link[rlang:sym]{syms}()} creates a list of symbols from a
#'   character vector.
#'
#' * \code{\link[rlang:nse-defuse]{enquo}()} and
#'   \code{\link[rlang:nse-defuse]{enquos}()} delay the execution of one or
#'   several function arguments. \code{enquo()} returns a single quoted
#'   expression, a blueprint for the delayed computation.
#'   \code{enquos()} returns a list of such quoted expressions.
#'
#' * \code{\link[rlang:nse-defuse]{expr}()} quotes a new expression _locally_. Use
#'   it to build new expressions around arguments
#'   captured with [enquo()] or [enquos()]:
#'   \code{expr(mean(!!enquo(arg), na.rm = TRUE))}.
#'
#' * \code{\link[rlang]{as_name}()} transforms a quoted variable name
#'   into a string. Any other input is an error.
#'
#'   \code{\link[rlang]{as_label}()} also returns a single string, a label
#'   you can use as a default name. It accepts any R object,
#'   including quoted function calls and vectors.
#'
#'   Use \code{as_label()} when you don't know what a quoted expression
#'   contains: an expression captured with \code{enquo()} could be a variable
#'   name, a function call or an unquoted constant. Use \code{as_name()} when
#'   it must be a variable name.
#'
#' To learn more about tidy eval and how to use these tools, visit the
#' \href{https://adv-r.hadley.nz/metaprogramming.html}{Metaprogramming
#' section} of \href{https://adv-r.hadley.nz}{Advanced R}.
#'
#' @md
#' @name tidyeval
#' @keywords internal
#' @importFrom rlang expr enquo enquos sym syms .data := as_name as_label
#' @aliases expr enquo enquos sym syms .data := as_name as_label
#' @export expr enquo enquos sym syms .data := as_name as_label
NULL

# Inside dplyr verbs, .env$name reads a variable of the calling function even
# when the data has a column of the same name
#' @importFrom rlang .env
NULL
