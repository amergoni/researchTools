#' Summary of Missing Data
#'
#' Provides counts and percentages of missing values for each column.
#'
#' @param data A data frame.
#' @return A data frame with columns: variable, missing_n, missing_pct.
#' @examples
#' missing_summary(data.frame(a = c(1, NA), b = c(NA, NA)))
#' @export
#'


missing_summary <- function(data) {
  vars <- names(data)
  missing_n <- sapply(data, function(x) sum(is.na(x)))
  missing_pct <- missing_n / nrow(data) * 100

  data.frame(
    variable = vars,
    missing_n = missing_n,
    missing_pct = missing_pct
  )
}
