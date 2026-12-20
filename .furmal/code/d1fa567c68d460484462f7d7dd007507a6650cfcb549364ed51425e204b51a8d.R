function(path, hash) {
  file <- file.path(archive_dir(path), paste0(hash, ".R"))
  if (!file.exists(file)) {
    return(NA_character_)
  }
  paste(readLines(file, encoding = "UTF-8", warn = FALSE), collapse = "\n")
}
