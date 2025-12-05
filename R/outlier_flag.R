#' Flag Outliers in a Numeric Vector
#'
#' Flags outliers using either IQR or Z-score methods.
#'
#' @param x Numeric vector.
#' @param method "iqr" or "zscore". Default "iqr".
#' @param cutoff Cutoff for Z-score. Default 3.
#'
#' @return Logical vector: TRUE = outlier.
#' @examples
#' outlier_flag(rnorm(100))
#' @export
#'

outlier_flag <- function(x, method = "iqr", cutoff = 3) {
  if (method == "iqr") {
    q1 <- quantile(x, 0.25, na.rm = TRUE)
    q3 <- quantile(x, 0.75, na.rm = TRUE)
    iqr <- q3 - q1
    return(x < (q1 - 1.5 * iqr) | x > (q3 + 1.5 * iqr))
  }

  if (method == "zscore") {
    z <- (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
    return(abs(z) > cutoff)
  }

  stop("Invalid method.")
}
