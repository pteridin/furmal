#' Greet someone
#'
#' A placeholder function showing the package conventions (roxygen2 docs,
#' input validation, tests). Replace it with real functionality.
#'
#' @param name A single string: the name to greet.
#' @returns A single string.
#' @export
#' @examples
#' hello("world")
hello <- function(name = "world") {
  if (!is.character(name) || length(name) != 1 || is.na(name)) {
    stop("`name` must be a single, non-missing string.", call. = FALSE)
  }
  paste0("Hello, ", name, "!")
}
