# Data behind the review wizard.

# The functions to review: unverified ones (or all), in file/line order.
review_queue <- function(fns, all = FALSE) {
  keep <- if (all) rep(TRUE, nrow(fns)) else !fns$verified
  fns[keep, , drop = FALSE]
}

# The version to compare a function with: the newest recorded version with
# the same name (preferring the same file) and a different hash, preferring
# an approved one. Returns NULL when there is none.
previous_version <- function(path, fn, history) {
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

# Opens `file` (relative to `path`) at `line` in the IDE.
open_in_editor <- function(path, file, line) {
  full <- file.path(path, file)
  opener <- getOption("furmal.open_file")
  if (is.function(opener)) {
    return(invisible(opener(full, line)))
  }
  if (
    requireNamespace("rstudioapi", quietly = TRUE) &&
      rstudioapi::isAvailable()
  ) {
    rstudioapi::navigateToFile(full, line = line, column = 1)
    return(invisible(TRUE))
  }
  utils::file.edit(full)
  invisible(TRUE)
}
