#' Set up furmal in a project
#'
#' Creates `.furmal/config.yaml` (if it does not exist yet), adds `.furmal`
#' to `.Rbuildignore` in packages, keeps `.furmal/` files at LF line endings
#' in git (`.gitattributes`), records the first snapshot with [furmal()] and
#' prints the Markdown for the README badge.
#'
#' @param path Path to the project root (the folder that contains `R/`).
#' @param ci_level CI strictness written to the config: `"report"`,
#'   `"strict"` or `"four-eyes"`. See [furmal_check()]. Ignored when a config
#'   already exists.
#' @returns `path`, invisibly.
#' @export
#' @examples
#' project <- file.path(tempdir(), "furmal-use-example")
#' dir.create(file.path(project, "R"), recursive = TRUE)
#' writeLines("add_one <- function(x) x + 1", file.path(project, "R", "a.R"))
#' use_furmal(project)
use_furmal <- function(path = here::here(), ci_level = "report") {
  check_string(ci_level)
  if (!ci_level %in% ci_levels) {
    cli::cli_abort(
      "{.arg ci_level} must be one of {.or {.val {ci_levels}}}, not {.val {ci_level}}."
    )
  }
  path <- check_project(path)

  dir.create(furmal_dir(path), showWarnings = FALSE)
  config <- file.path(furmal_dir(path), "config.yaml")
  if (!file.exists(config)) {
    write_yaml_utf8(list(ci_level = ci_level), config)
    cli::cli_inform(c("v" = "Wrote {.file .furmal/config.yaml}."))
  }

  if (file.exists(file.path(path, "DESCRIPTION"))) {
    ignore <- file.path(path, ".Rbuildignore")
    lines <- if (file.exists(ignore)) readLines(ignore, warn = FALSE)
    entry <- "^\\.furmal$"
    if (!entry %in% lines) {
      writeLines(c(lines, entry), ignore)
      cli::cli_inform(c(
        "v" = "Added {.code {entry}} to {.file .Rbuildignore}."
      ))
    }
  }

  attributes <- file.path(path, ".gitattributes")
  lines <- if (file.exists(attributes)) readLines(attributes, warn = FALSE)
  entry <- ".furmal/** text eol=lf"
  if (!entry %in% lines) {
    write_utf8(c(lines, entry), attributes)
    cli::cli_inform(c(
      "v" = "Added {.code {entry}} to {.file .gitattributes}."
    ))
  }

  furmal(path)
  cli::cli_inform(c(
    "i" = "Add the badge to your README:",
    " " = "{.code [![furmal](.furmal/badge.svg)](.furmal)}"
  ))
  invisible(path)
}
