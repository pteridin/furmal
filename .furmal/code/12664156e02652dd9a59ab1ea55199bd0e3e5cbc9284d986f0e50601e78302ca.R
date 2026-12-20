function(fns, feedback, docs = NULL) {
  fns <- fns[!duplicated(fns$name), , drop = FALSE]
  status <- ifelse(
    fns$verified,
    "ok",
    ifelse(fns$hash %in% feedback$hash, "bad", "todo")
  )
  tip <- vapply(
    seq_len(nrow(fns)),
    function(i) {
      doc <- docs[[paste(fns$file[[i]], fns$name[[i]])]]
      title <- if (length(doc) > 0) roxygen_parse(doc)$title
      call_tip(fns[i, , drop = FALSE], status[[i]], feedback, title)
    },
    character(1)
  )
  data.frame(
    name = fns$name,
    key = paste(fns$file, fns$name),
    status = status,
    tip = tip
  )
}
