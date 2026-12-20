function(path, implementer = NULL, history = NULL) {
  fns <- find_functions(path)
  if (is.null(history)) {
    history <- snapshot_history(path)
  }
  known <- history[!duplicated(history$hash), , drop = FALSE]
  idx <- match(fns$hash, known$hash)

  fns$implementer <- known$implementer[idx]
  fns$verified <- known$verified[idx] %in% TRUE
  fns$verified_by <- known$verified_by[idx]
  fns$verified_at <- known$verified_at[idx]

  for (i in which(is.na(idx))) {
    fns$implementer[[i]] <- implementer %||%
      blame_author(path, fns$file[[i]], fns$line[[i]], fns$end_line[[i]])
    if (is.na(fns$implementer[[i]])) {
      fns$implementer[[i]] <- current_user(path)
    }
  }
  fns
}
