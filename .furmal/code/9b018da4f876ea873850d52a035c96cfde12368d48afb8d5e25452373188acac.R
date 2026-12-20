function(data) {
  template <- readLines(
    system.file("report", "report.qmd", package = "furmal"),
    encoding = "UTF-8"
  )
  template <- paste(template, collapse = "\n")
  fill <- list(
    project = yaml_escape(data$project),
    date = substr(data$created_at, 1, 10),
    toc = if (data$verbose_level == "full") "true" else "false",
    body = report_body(data)
  )
  for (key in names(fill)) {
    template <- gsub(
      paste0("{{", key, "}}"),
      fill[[key]],
      template,
      fixed = TRUE
    )
  }
  template
}
