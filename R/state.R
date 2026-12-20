# The current state: scanned functions plus their status, carried over by
# hash from the newest snapshot that contains the same hash.

# All recorded entries across snapshots, newest snapshot first, with a
# `snapshot` column.
snapshot_history <- function(path) {
  numbers <- rev(snapshot_numbers(path))
  entries <- lapply(numbers, function(n) {
    fns <- snapshot_read(path, n)$functions
    fns$snapshot <- rep(n, nrow(fns))
    fns
  })
  empty <- functions_from_yaml(list())
  empty$snapshot <- integer()
  do.call(rbind, c(list(empty), entries))
}

build_state <- function(path, implementer = NULL, history = NULL) {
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
