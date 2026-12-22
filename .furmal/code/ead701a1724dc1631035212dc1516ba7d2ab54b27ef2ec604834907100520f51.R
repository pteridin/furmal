function(expr, names) {
  if (!is.call(expr)) {
    return(list())
  }
  if (is.name(expr[[1]]) && as.character(expr[[1]]) %in% names) {
    return(list(expr))
  }
  unlist(lapply(as.list(expr), outer_calls, names = names), recursive = FALSE)
}
