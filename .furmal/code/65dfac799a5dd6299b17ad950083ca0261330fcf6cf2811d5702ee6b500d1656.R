function(expr) {
  if (!is.call(expr) || length(expr) != 3) {
    return(NULL)
  }
  op <- expr[[1]]
  if (!(identical(op, quote(`<-`)) || identical(op, quote(`=`)))) {
    return(NULL)
  }
  if (!is.symbol(expr[[2]])) {
    return(NULL)
  }
  rhs <- expr[[3]]
  while (is.call(rhs) && identical(rhs[[1]], quote(`(`))) {
    rhs <- rhs[[2]]
  }
  if (!is.call(rhs) || !identical(rhs[[1]], quote(`function`))) {
    return(NULL)
  }
  srcref <- if (length(rhs) >= 4) rhs[[4]] else NULL
  if (!inherits(srcref, "srcref")) {
    return(NULL)
  }
  list(name = as.character(expr[[2]]), srcref = srcref)
}
