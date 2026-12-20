function(path, file, line) {
  full <- file.path(path, file)
  opener <- getOption("furmal.open_file")
  if (is.function(opener)) {
    return(invisible(opener(full, line)))
  }
  if (
    requireNamespace("rstudioapi", quietly = TRUE) &&
      rstudioapi::isAvailable()
  ) {
    rstudioapi::navigateToFile(full, line = line, column = 1)
    return(invisible(TRUE))
  }
  utils::file.edit(full)
  invisible(TRUE)
}
