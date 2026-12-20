function(code) {
  pd <- tryCatch(
    utils::getParseData(parse(text = code, keep.source = TRUE)),
    error = function(e) NULL
  )
  if (is.null(pd) || nrow(pd) == 0) {
    return(NULL)
  }
  pd <- pd[pd$terminal, , drop = FALSE]
  pd[order(pd$line1, pd$col1), , drop = FALSE]
}
