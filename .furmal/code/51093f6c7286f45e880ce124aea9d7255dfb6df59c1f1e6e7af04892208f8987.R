function(path, fn, history) {
  cand <- history[
    history$name == fn$name & history$hash != fn$hash,
    ,
    drop = FALSE
  ]
  if (nrow(cand) == 0) {
    return(NULL)
  }
  # `history` is ordered newest snapshot first; order() is stable.
  rank <- order(!cand$verified, cand$file != fn$file)
  best <- cand[rank[[1]], ]
  list(
    hash = best$hash,
    code = archive_read(path, best$hash),
    snapshot = best$snapshot,
    verified = isTRUE(best$verified),
    verified_by = best$verified_by,
    verified_at = best$verified_at
  )
}
