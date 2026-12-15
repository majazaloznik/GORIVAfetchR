#' Add Two Numbers
#'
#' Computes the sum of two numeric values.
#'
#' @param a A numeric value or vector.
#' @param b A numeric value or vector.
#'
#' @return A numeric value or vector representing the sum of `a` and `b`.
#' @export
#'
#' @examples
#' add_numbers(2, 3)
#' add_numbers(c(1, 2), c(3, 4))
add_numbers <- function(a, b) {
  if (!is.numeric(a) || !is.numeric(b)) {
    stop("Both inputs must be numeric.", call. = FALSE)
  }
  a + b
}
