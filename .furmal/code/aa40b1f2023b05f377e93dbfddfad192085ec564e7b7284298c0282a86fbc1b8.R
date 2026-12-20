function(
  fn = NULL,
  by = current_user(path),
  path = here::here(),
  file = NULL
) {
  path <- check_project(path)
  check_string(by)
  check_string(file, allow_null = TRUE)
  if (!is.null(fn) && (!is.character(fn) || anyNA(fn) || length(fn) == 0)) {
    cli::cli_abort("{.arg fn} must be a character vector of function names.")
  }
  if (is.null(fn) && is.null(file)) {
    cli::cli_abort(
      "Supply function names in {.arg fn}, a {.arg file}, or both."
    )
  }

  fns <- build_state(path)
  rows <- select_functions(fns, fn, file)
  approve_rows(path, fns, rows, by)
}
