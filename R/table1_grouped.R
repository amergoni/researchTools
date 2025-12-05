#' Table 1 Summary by Group
#'
#' Produces mean, sd, and sample size for numeric variables by group.
#'
#' @param data A data frame.
#' @param group The grouping variable (string).
#'
#' @return A summary data frame.
#' @examples
#' table1_grouped(iris, group = "Species")
#' @export
#'

table1_grouped <- function(data, group) {
  grp <- data[[group]]
  numeric_vars <- data[sapply(data, is.numeric)]

  do.call(rbind, lapply(names(numeric_vars), function(var) {
    tapply(data[[var]], grp, function(v) {
      c(n = sum(!is.na(v)),
        mean = mean(v, na.rm = TRUE),
        sd = sd(v, na.rm = TRUE))
    })
  }))
}
