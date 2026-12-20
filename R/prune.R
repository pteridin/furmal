#' Remove old snapshots
#'
#' Deletes all but the newest `keep` snapshots and every archived code file
#' that the kept snapshots do not reference. Snapshot numbers are never
#' reused. Approvals found only in deleted snapshots are no longer restored
#' when code is changed back to an older version (git history keeps them).
#'
#' @param keep Number of newest snapshots to keep (a whole number >= 1).
#' @param path Path to the project root (the folder that contains `R/`).
#' @returns The numbers of the deleted snapshots, invisibly.
#' @export
#' @examples
#' project <- file.path(tempdir(), "furmal-prune-example")
#' dir.create(file.path(project, "R"), recursive = TRUE)
#' writeLines("f <- function() 1", file.path(project, "R", "a.R"))
#' furmal(project, implementer = "Ada")
#' writeLines("f <- function() 2", file.path(project, "R", "a.R"))
#' furmal(project, implementer = "Ada")
#' furmal_prune(keep = 1, path = project)
furmal_prune <- function(keep = 2, path = here::here()) {
  if (
    !is.numeric(keep) ||
      length(keep) != 1 ||
      is.na(keep) ||
      keep < 1 ||
      keep != round(keep)
  ) {
    cli::cli_abort("{.arg keep} must be a whole number of at least 1.")
  }
  path <- check_project(path)

  numbers <- snapshot_numbers(path)
  kept <- utils::tail(numbers, keep)
  deleted <- setdiff(numbers, kept)
  if (length(deleted) == 0) {
    cli::cli_inform(c(
      "i" = "Nothing to prune: {length(numbers)} snapshot{?s}."
    ))
    return(invisible(integer(0)))
  }

  # The newest snapshot is always kept, so numbers are never reused.
  referenced <- unique(unlist(lapply(
    kept,
    \(n) snapshot_read(path, n)$functions$hash
  )))
  unlink(vapply(deleted, \(n) snapshot_path(path, n), character(1)))
  code_files <- list.files(archive_dir(path), pattern = "\\.R$")
  orphans <- code_files[!sub("\\.R$", "", code_files) %in% referenced]
  unlink(file.path(archive_dir(path), orphans))

  cli::cli_inform(c(
    "v" = "Deleted {cli::qty(length(deleted))}snapshot{?s} {deleted}, and {length(orphans)} unused code file{?s}."
  ))
  cli::cli_warn(c(
    "Approvals recorded only in deleted snapshots are no longer restored.",
    "i" = "If code is changed back to such a version, it needs a new approval."
  ))
  invisible(as.integer(deleted))
}
