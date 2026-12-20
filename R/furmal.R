#' Record the current state of all functions
#'
#' Scans every top-level function in the `R/` folder of a project, computes a
#' hash of its code and carries over implementer and approval from earlier
#' snapshots with the same hash. If anything differs from the latest snapshot,
#' a new numbered snapshot `.furmal/N.yaml` is written, together with the code
#' archive (`.furmal/code/<hash>.R`) and the badge (`.furmal/badge.svg`).
#'
#' @param path Path to the project root (the folder that contains `R/`).
#' @param implementer Name recorded as implementer for code seen for the first
#'   time. `NULL` (default) takes the author of most lines from `git blame`,
#'   or else the current user.
#' @returns The current functions table (a data frame), invisibly.
#' @export
#' @examples
#' project <- file.path(tempdir(), "furmal-example")
#' dir.create(file.path(project, "R"), recursive = TRUE)
#' writeLines("add_one <- function(x) x + 1", file.path(project, "R", "a.R"))
#' furmal(project, implementer = "Ada")
furmal <- function(path = here::here(), implementer = NULL) {
  path <- check_project(path)
  check_string(implementer, allow_null = TRUE)

  fns <- build_state(path, implementer = implementer)
  n <- record_state(path, fns)
  report_state(fns, n)
  invisible(drop_internal_cols(fns))
}

#' Record the state of all functions
#'
#' Writes a snapshot when `fns` differs from the latest one, and always
#' updates the code archive and the badge.
#'
#' @param path Path to the project root.
#' @param fns Functions table, from `build_state()`.
#' @param created_by Name recorded as the snapshot's creator.
#' @returns `list(n = snapshot number, written = TRUE/FALSE)`.
#' @noRd
record_state <- function(path, fns, created_by = current_user(path)) {
  latest <- snapshot_latest(path)
  written <- !same_functions(fns, latest)
  n <- if (written) {
    snapshot_write(path, fns, created_by = created_by)
  } else {
    latest$snapshot
  }
  archive_write(path, fns$hash, fns$code)
  s <- summarise_functions(fns)
  write_badge(path, s$verified, s$functions)
  list(n = as.integer(n), written = written)
}

#' Tell the user what `furmal()` recorded
#'
#' @param fns Functions table.
#' @param n Result of `record_state()`.
#' @returns Nothing; prints messages listing up to 20 unverified functions.
#' @noRd
report_state <- function(fns, n) {
  s <- summarise_functions(fns)
  status <- "{s$verified}/{s$functions} function{?s} verified"
  if (n$written) {
    cli::cli_inform(c("v" = paste0("Snapshot {n$n} written: ", status, ".")))
  } else {
    cli::cli_inform(c(
      "i" = paste0("No changes since snapshot {n$n}: ", status, ".")
    ))
  }
  todo <- fns[!fns$verified, , drop = FALSE]
  if (nrow(todo) > 0) {
    shown <- utils::head(todo, 20)
    items <- paste0("{.fn ", shown$name, "} ({.file ", shown$file, "})")
    items <- vapply(
      seq_along(items),
      \(i) cli::format_inline(items[[i]]),
      character(1)
    )
    names(items) <- rep("*", length(items))
    more <- nrow(todo) - nrow(shown)
    cli::cli_inform(c(
      "Unverified:",
      items,
      if (more > 0) c(" " = paste0("... and ", more, " more."))
    ))
  }
}

#' Drop columns used only internally
#'
#' @param fns Functions table.
#' @returns `fns` without `code` and `end_line`.
#' @noRd
drop_internal_cols <- function(fns) {
  fns[setdiff(names(fns), c("code", "end_line"))]
}
