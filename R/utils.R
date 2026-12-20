# Small internal helpers.

# Base R has `%||%` only from R 4.4.0.
`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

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

check_project <- function(path, arg = "path", call = parent.frame()) {
  check_string(path, arg = arg, call = call)
  if (!dir.exists(path)) {
    cli::cli_abort("{.arg {arg}} must be an existing folder.", call = call)
  }
  normalizePath(path, winslash = "/")
}

rlang_arg <- function(expr) {
  paste(deparse(expr), collapse = "")
}
