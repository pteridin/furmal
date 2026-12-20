function(fns, all = FALSE) {
  keep <- if (all) rep(TRUE, nrow(fns)) else !fns$verified
  fns[keep, , drop = FALSE]
}
