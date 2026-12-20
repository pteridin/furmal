function(
  fns,
  show = c("all", "todo", "verified"),
  search = "",
  order = NULL
) {
  show <- match.arg(show)
  if (!is.null(order)) {
    fns <- fns[order, , drop = FALSE]
  }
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
