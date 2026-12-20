function(path = here::here(), implementer = NULL) {
  path <- check_project(path)
  check_string(implementer, allow_null = TRUE)

  fns <- build_state(path, implementer = implementer)
  n <- record_state(path, fns)
  report_state(fns, n)
  invisible(drop_internal_cols(fns))
}
