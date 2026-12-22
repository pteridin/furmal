function(expr, names, piped = NULL) {
  if (!is.call(expr)) {
    return(list())
  }
  if (identical(expr[[1]], as.name("%>%"))) {
    return(c(
      calls_with_args(expr[[2]], names),
      calls_with_args(expr[[3]], names, piped = expr[[2]])
    ))
  }
  args <- c(as.list(expr)[-1], if (!is.null(piped)) list(piped))
  own <- if (is.name(expr[[1]]) && as.character(expr[[1]]) %in% names) {
    list(list(fn = as.character(expr[[1]]), args = args))
  }
  inner <- lapply(args, calls_with_args, names = names)
  c(own, unlist(inner, recursive = FALSE))
}
