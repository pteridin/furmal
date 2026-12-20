function(path = here::here(), ci_level = "report") {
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
