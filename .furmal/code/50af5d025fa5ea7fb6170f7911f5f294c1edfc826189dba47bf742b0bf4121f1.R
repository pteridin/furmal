function(fns, snapshot) {
  if (is.null(snapshot)) {
    return(FALSE)
  }
  old <- snapshot$functions
  if (nrow(old) != nrow(fns)) {
    return(FALSE)
  }
  for (col in record_cols) {
    a <- fns[[col]]
    b <- old[[col]]
    if (col == "line") {
      a <- as.integer(a)
    }
    if (!identical(a, b)) {
      return(FALSE)
    }
  }
  TRUE
}
