function(
  path = here::here(),
  verbose_level = c("plain", "intermediate", "full"),
  output_file = NULL,
  snapshot = NULL
) {
  path <- check_project(path)
  verbose_level <- verbose_level[[1]]
  check_string(verbose_level)
  if (!verbose_level %in% report_levels) {
    cli::cli_abort(
      "{.arg verbose_level} must be one of {.or {.val {report_levels}}}."
    )
  }
  check_string(output_file, allow_null = TRUE)
  if (!is.null(snapshot) && (!is.numeric(snapshot) || length(snapshot) != 1)) {
    cli::cli_abort("{.arg snapshot} must be a single snapshot number or NULL.")
  }
  check_quarto()

  data <- report_data(path, snapshot = snapshot, verbose_level = verbose_level)
  if (data$outdated) {
    cli::cli_warn(c(
      "The code differs from snapshot {data$snapshot}.",
      "i" = "Run {.run furmal::furmal()} to record the current state."
    ))
  }
  output_file <- output_file %||%
    file.path(
      path,
      paste0("furmal-report-", data$snapshot, "-", verbose_level, ".pdf")
    )

  dir <- tempfile("furmal-report-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  input <- file.path(dir, "report.qmd")
  writeLines(report_qmd(data), input, useBytes = TRUE)
  quarto::quarto_render(input, output_format = "typst", quiet = TRUE)
  file.copy(file.path(dir, "report.pdf"), output_file, overwrite = TRUE)
  cli::cli_inform(c("v" = "Wrote {.file {output_file}}."))
  invisible(output_file)
}
