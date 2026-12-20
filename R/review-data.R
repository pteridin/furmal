# Data behind the review wizard.

#' The functions listed in the review wizard
#'
#' @param fns Functions table, in file/line order.
#' @param show `"all"`, `"todo"` (unverified) or `"verified"`.
#' @param search Text the name must contain, ignoring case.
#' @param order Order to list the functions in (a permutation of the rows,
#'   from `review_order()`), or `NULL` to keep the order of `fns`.
#' @returns The selected rows of `fns`.
#' @noRd
review_queue <- function(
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

#' The version to compare a function with
#'
#' The newest recorded version with the same name (preferring the same file)
#' and a different hash, preferring an approved one.
#'
#' @param path Path to the project root.
#' @param fn One row of the functions table.
#' @param history All recorded entries, from `snapshot_history()`.
#' @returns A list with `hash`, `code`, `snapshot`, `verified`, `verified_by`
#'   and `verified_at`, or `NULL` when there is none.
#' @noRd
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

#' Open a file at a line in the IDE
#'
#' Uses option `furmal.open_file` if set, then rstudioapi, then
#' [utils::file.edit()].
#'
#' @param path Path to the project root.
#' @param file File relative to `path`.
#' @param line Line number.
#' @returns `TRUE`, invisibly.
#' @noRd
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
  # nocov start: opens an editor window.
  utils::file.edit(full)
  invisible(TRUE)
  # nocov end
}
