function(fns, feedback) {
  fns <- fns[!duplicated(fns$name), , drop = FALSE]
  status <- ifelse(
    fns$verified,
    "ok",
    ifelse(fns$hash %in% feedback$hash, "bad", "todo")
  )
  tip <- vapply(
    seq_len(nrow(fns)),
    \(i) call_tip(fns[i, , drop = FALSE], status[[i]], feedback),
    character(1)
  )
  data.frame(
    name = fns$name,
    key = paste(fns$file, fns$name),
    status = status,
    tip = tip
  )
}
