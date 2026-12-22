#' Drop rows with missing values
#'
#' @param d A data.frame.
#' @returns `d` without incomplete rows.
drop_missing <- function(d) {
  d[stats::complete.cases(d), , drop = FALSE]
}

#' Clean the raw data
#'
#' @param raw The raw data, with columns `x` and `y`.
#' @returns The cleaned data.
clean_data <- function(raw) {
  d <- drop_missing(raw)
  d[d$y > 0, , drop = FALSE]
}
