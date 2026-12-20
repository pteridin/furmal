function(path, args) {
  if (!git_available()) {
    return(NULL)
  }
  out <- tryCatch(
    suppressWarnings(system2(
      "git",
      c("-C", shQuote(path), args),
      stdout = TRUE,
      stderr = FALSE
    )),
    error = function(e) NULL
  )
  status <- attr(out, "status")
  if (is.null(out) || (!is.null(status) && status != 0)) {
    return(NULL)
  }
  out
}
