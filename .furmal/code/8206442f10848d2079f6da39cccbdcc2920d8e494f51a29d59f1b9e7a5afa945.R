function(file, lines, encoding) {
  from <- attr(encoding, "from") %||% "default"
  shown <- utils::head(lines, 5)
  utf8 <- toupper(encoding) %in% c("UTF-8", "UTF8")
  cli::cli_abort(
    c(
      "{.file {file}} is not valid {encoding}: invalid bytes on line{?s} {shown}{if (length(lines) > 5) ', ...'}.",
      "i" = if (from == "default") {
        paste0("furmal reads source files as ", encoding, " by default.")
      } else {
        paste0(
          "furmal reads source files as ",
          encoding,
          ", as set in ",
          encoding_origin(from),
          "."
        )
      },
      "i" = paste0(
        "If the file uses another encoding",
        if (utf8) " (often {.val windows-1252} or {.val latin1} on Windows)",
        ", declare it in the {.field Encoding} field of {.file DESCRIPTION} ",
        "or as {.code encoding: <name>} in {.file .furmal/config.yaml}, ",
        "or re-save the file as UTF-8."
      )
    ),
    call = NULL
  )
}
