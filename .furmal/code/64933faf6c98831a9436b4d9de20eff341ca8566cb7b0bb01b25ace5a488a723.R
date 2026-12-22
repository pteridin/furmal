function(expr) {
  if (is.name(expr)) {
    return(as.character(expr))
  }
  if (!is.call(expr)) {
    return(character())
  }
  if (
    identical(expr[[1]], as.name("$")) || identical(expr[[1]], as.name("@"))
  ) {
    return(used_vars(expr[[2]]))
  }
  unlist(lapply(as.list(expr)[-1], used_vars)) %||% character()
}
