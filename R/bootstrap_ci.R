#' Bootstrap Confidence Interval
#'
#' Computes a bootstrap confidence interval for any statistic.
#'
#' @param x Numeric vector.
#' @param stat A function applied to the sample (e.g., mean).
#' @param nboot Number of bootstrap samples. Default 2000.
#' @param conf Confidence level. Default 0.95.
#'
#' @return A numeric vector of length 2 (lower, upper).
#' @examples
#' bootstrap_ci(rnorm(10), stat = mean)
#' @export
#'

bootstrap_ci <- function(x, stat = mean, nboot = 2000, conf = 0.95) {
  boots <- replicate(nboot, stat(sample(x, replace = TRUE)))
  alpha <- (1 - conf) / 2
  quantile(boots, probs = c(alpha, 1 - alpha), na.rm = TRUE)
}
