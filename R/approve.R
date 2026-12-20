#' Approve functions
#'
#' Marks the current code of the selected functions as verified by `by`, now,
#' and records this in a new snapshot. The approval belongs to the hash of the
#' code as it is on disk right now, even if [furmal()] was not re-run after
#' the last edit. Functions whose code is identical share the approval.
#'
#' @param fn Names of the functions to approve. `NULL` approves all functions
#'   in `file`.
#' @param by Name of the person approving. Defaults to option `furmal.user`,
#'   then git `user.name`.
#' @param path Path to the project root (the folder that contains `R/`).
#' @param file Optional file (relative to `path`, e.g. `"R/utils.R"`) to
#'   select functions from, needed when a name is defined in several files.
#' @returns The number of the snapshot that holds the approval, invisibly.
#' @export
#' @examples
#' project <- file.path(tempdir(), "furmal-approve-example")
#' dir.create(file.path(project, "R"), recursive = TRUE)
#' writeLines("add_one <- function(x) x + 1", file.path(project, "R", "a.R"))
#' furmal(project, implementer = "Ada")
#' furmal_approve("add_one", by = "Grace", path = project)
furmal_approve <- function(
  fn = NULL,
  by = current_user(path),
  path = here::here(),
  file = NULL
) {
  path <- check_project(path)
  check_string(by)
  check_string(file, allow_null = TRUE)
  if (!is.null(fn) && (!is.character(fn) || anyNA(fn) || length(fn) == 0)) {
    cli::cli_abort("{.arg fn} must be a character vector of function names.")
  }
  if (is.null(fn) && is.null(file)) {
    cli::cli_abort(
      "Supply function names in {.arg fn}, a {.arg file}, or both."
    )
  }

  fns <- build_state(path)
  rows <- select_functions(fns, fn, file)
  approve_rows(path, fns, rows, by)
}

#' Select functions by name and/or file
#'
#' @param fns Functions table.
#' @param fn Function names, or `NULL` for all functions (in `file`).
#' @param file A file relative to the project root, or `NULL` for all files.
#' @param call Calling environment, for error messages.
#' @returns Row indices of `fns`. Fails for unknown names, an empty `file`, or
#'   names defined in several files when `file` is `NULL`.
#' @noRd
select_functions <- function(fns, fn, file, call = parent.frame()) {
  in_file <- if (is.null(file)) {
    rep(TRUE, nrow(fns))
  } else {
    fns$file == file
  }
  if (!is.null(file) && !any(in_file)) {
    cli::cli_abort("No functions found in {.file {file}}.", call = call)
  }
  if (is.null(fn)) {
    return(which(in_file))
  }
  unknown <- setdiff(fn, fns$name[in_file])
  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "Unknown function{?s}: {.fn {unknown}}.",
        "i" = "Known: {.fn {unique(fns$name[in_file])}}."
      ),
      call = call
    )
  }
  rows <- which(fns$name %in% fn & in_file)
  ambiguous <- unique(fns$name[rows][duplicated(fns$name[rows])])
  if (length(ambiguous) > 0) {
    files <- unique(fns$file[fns$name %in% ambiguous])
    cli::cli_abort(
      c(
        "{.fn {ambiguous}} {?is/are} defined in several files: {.file {files}}.",
        "i" = "Choose one with the {.arg file} argument."
      ),
      call = call
    )
  }
  rows
}

#' Approve functions and record the new state
#'
#' Marks every function sharing a hash with `fns[rows, ]` as verified by `by`,
#' warns about self-approvals and writes a snapshot via `record_state()`.
#'
#' @param path Path to the project root.
#' @param fns Current functions table, from `build_state()`.
#' @param rows Row indices of `fns` to approve.
#' @param by Name of the reviewer.
#' @param now Time of the approval.
#' @returns The snapshot number, invisibly.
#' @noRd
approve_rows <- function(path, fns, rows, by, now = Sys.time()) {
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
