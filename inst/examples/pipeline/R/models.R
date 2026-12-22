#' Fit a model of `y` on `x`
#'
#' @param d The cleaned data.
#' @param method `"lm"` or `"glm"`.
#' @returns The fitted model.
fit_model <- function(d, method) {
  switch(
    method,
    lm = stats::lm(y ~ x, data = d),
    glm = stats::glm(y ~ x, data = d)
  )
}

#' The slope of each model
#'
#' @param models A list of fitted models.
#' @returns A numeric vector of slopes.
summarise_models <- function(models) {
  vapply(models, \(m) stats::coef(m)[["x"]], numeric(1))
}
