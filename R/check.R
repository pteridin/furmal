ci_levels <- c("report", "strict", "four-eyes")

#' Read `.furmal/config.yaml`
#'
#' @param path Path to the project root.
#' @returns The config as a list, with defaults (`ci_level = "report"`) for
#'   missing entries.
#' @noRd
read_config <- function(path) {
  defaults <- list(ci_level = "report")
  file <- file.path(furmal_dir(path), "config.yaml")
  if (!file.exists(file)) {
    return(defaults)
  }
  config <- yaml::read_yaml(file) %||% list()
  utils::modifyList(defaults, config)
}

#' Check that all functions are verified (for CI)
#'
#' Computes the current state of all functions without writing anything and
#' compares it with the required level:
#'
#' * `"report"`: print a summary, never fail.
#' * `"strict"`: fail if any function is unverified.
#' * `"four-eyes"`: also fail if any function is verified only by its own
#'   implementer.
#'
#' @param path Path to the project root (the folder that contains `R/`).
#' @param level One of `"report"`, `"strict"` or `"four-eyes"`. Defaults to
#'   `ci_level` in `.furmal/config.yaml`, or `"report"`.
#' @returns `TRUE`, invisibly, when the check passes. Otherwise an error.
#' @export
#' @examples
#' project <- file.path(tempdir(), "furmal-check-example")
#' dir.create(file.path(project, "R"), recursive = TRUE)
#' writeLines("add_one <- function(x) x + 1", file.path(project, "R", "a.R"))
#' furmal_check(project, level = "report")
furmal_check <- function(path = here::here(), level = NULL) {
  path <- check_project(path)
  level <- level %||% read_config(path)$ci_level
  check_string(level)
  if (!level %in% ci_levels) {
    cli::cli_abort(
      "{.arg level} must be one of {.or {.val {ci_levels}}}, not {.val {level}}."
    )
  }

  fns <- build_state(path)
  s <- summarise_functions(fns)
  unverified <- fns$name[!fns$verified]
  self_only <- fns$name[
    fns$verified & (is.na(fns$verified_by) | fns$verified_by == fns$implementer)
  ]
  cli::cli_inform(c(
    "i" = paste0(
      "furmal ({level}): {s$verified}/{s$functions} function{?s} verified, ",
      "{s$four_eyes} under the four-eyes principle."
    )
  ))

  failures <- character()
  if (level %in% c("strict", "four-eyes") && length(unverified) > 0) {
    failures <- c(failures, "x" = "Unverified: {.fn {unverified}}.")
  }
  if (level == "four-eyes" && length(self_only) > 0) {
    failures <- c(
      failures,
      "x" = "Verified only by their implementer: {.fn {self_only}}."
    )
  }
  if (length(failures) > 0) {
    cli::cli_abort(c("furmal check failed at level {.val {level}}.", failures))
  }
  if (level != "report") {
    cli::cli_inform(c("v" = "furmal check passed at level {.val {level}}."))
  }
  invisible(TRUE)
}
