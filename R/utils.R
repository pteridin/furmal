# Small internal helpers.

#' Default for `NULL`
#'
#' Base R has `%||%` only from R 4.4.0.
#'
#' @param x,y Any values.
#' @returns `y` if `x` is `NULL`, else `x`.
#' @noRd
`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

#' Fail unless an argument is a single non-empty string
#'
#' @param x The value.
#' @param allow_null Whether `NULL` is allowed too.
#' @param arg Name of the argument, for the message.
#' @param call Calling environment, for the message.
#' @returns `x`, invisibly.
#' @noRd
check_string <- function(
  x,
  allow_null = FALSE,
  arg = rlang_arg(substitute(x)),
  call = parent.frame()
) {
  if (allow_null && is.null(x)) {
    return(invisible(x))
  }
  if (!is.character(x) || length(x) != 1 || is.na(x) || !nzchar(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be a single, non-empty string{if (allow_null) ' or NULL'}.",
      call = call
    )
  }
  invisible(x)
}

#' Check and normalise a project path
#'
#' @param path The path; must be an existing folder.
#' @param arg Name of the argument, for messages.
#' @param call Calling environment, for messages.
#' @returns The normalised path.
#' @noRd
check_project <- function(path, arg = "path", call = parent.frame()) {
  check_string(path, arg = arg, call = call)
  if (!dir.exists(path)) {
    cli::cli_abort("{.arg {arg}} must be an existing folder.", call = call)
  }
  normalizePath(path, winslash = "/")
}

#' An argument expression as text
#'
#' @param expr A quoted expression, from [substitute()].
#' @returns A string.
#' @noRd
rlang_arg <- function(expr) {
  paste(deparse(expr), collapse = "")
}

#' Is a package installed?
#'
#' A wrapper so tests can pretend a suggested package is missing.
#'
#' @param pkg Package name.
#' @returns `TRUE` or `FALSE`.
#' @noRd
has_package <- function(pkg) {
  requireNamespace(pkg, quietly = TRUE)
}
