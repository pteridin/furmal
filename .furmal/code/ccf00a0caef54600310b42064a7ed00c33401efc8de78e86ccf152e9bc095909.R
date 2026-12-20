function(path, fns, rows, by, now = Sys.time()) {
  target <- fns[rows, , drop = FALSE]
  needed <- !(target$verified & target$verified_by %in% by)
  if (!any(needed)) {
    n <- record_state(path, fns, created_by = by)
    cli::cli_inform(c(
      "i" = "Already approved by {by}: {.fn {target$name}}."
    ))
    return(invisible(n$n))
  }
  hashes <- unique(target$hash[needed])
  hit <- fns$hash %in% hashes
  fns$verified[hit] <- TRUE
  fns$verified_by[hit] <- by
  fns$verified_at[hit] <- utc_now(now)

  self <- unique(fns$name[hit & fns$implementer %in% by])
  if (length(self) > 0) {
    cli::cli_warn(c(
      "{.fn {self}} {?was/were} approved by {?its/their} implementer ({by}).",
      "i" = "This does not count under the four-eyes principle."
    ))
  }
  n <- record_state(path, fns, created_by = by)
  cli::cli_inform(c(
    "v" = "Approved by {by}: {.fn {unique(fns$name[hit])}} (snapshot {n$n})."
  ))
  invisible(n$n)
}
