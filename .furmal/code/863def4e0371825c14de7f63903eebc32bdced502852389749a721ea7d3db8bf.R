function(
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
