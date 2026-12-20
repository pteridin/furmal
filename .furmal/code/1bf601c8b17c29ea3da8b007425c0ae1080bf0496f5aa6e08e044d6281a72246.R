function(lines, file) {
  lines <- gsub("\r\n?", "\n", enc2utf8(as.character(lines)))
  con <- file(file, open = "wb")
  on.exit(close(con))
  writeBin(charToRaw(paste0(lines, "\n", collapse = "")), con)
  invisible(file)
}
