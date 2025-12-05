#' Standardized Effect Size Between Two Groups
#'
#' Computes Cohen's d between two numeric samples.
#'
#' @param x First vector.
#' @param y Second vector.
#'
#' @return Cohen's d (numeric).
#' @examples
#' effect_size(rnorm(30), rnorm(30, 0.5))
#' @export

effect_size <- function(x, y) {
  nx <- length(x); ny <- length(y)
  s_pooled <- sqrt(((nx - 1) * var(x) + (ny - 1) * var(y)) / (nx + ny - 2))
  (mean(x) - mean(y)) / s_pooled
}
