function(
  fns,
  show = c("all", "todo", "verified"),
  search = ""
) {
  show <- match.arg(show)
  keep <- switch(
    show,
    all = rep(TRUE, nrow(fns)),
    todo = !fns$verified,
    verified = fns$verified
  )
  search <- trimws(search %||% "")
  if (nzchar(search)) {
    keep <- keep & grepl(tolower(search), tolower(fns$name), fixed = TRUE)
  }
  fns[keep, , drop = FALSE]
}
