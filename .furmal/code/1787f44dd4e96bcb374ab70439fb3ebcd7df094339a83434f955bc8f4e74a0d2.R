function(fns, feedback) {
  ifelse(
    fns$verified,
    "ok",
    ifelse(fns$hash %in% feedback$hash, "bad", "todo")
  )
}
