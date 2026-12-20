function(path, arg = "path", call = parent.frame()) {
  check_string(path, arg = arg, call = call)
  if (!dir.exists(path)) {
    cli::cli_abort("{.arg {arg}} must be an existing folder.", call = call)
  }
  normalizePath(path, winslash = "/")
}
