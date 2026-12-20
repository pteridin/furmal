function(path, hashes, codes) {
  dir.create(archive_dir(path), recursive = TRUE, showWarnings = FALSE)
  for (i in seq_along(hashes)) {
    file <- file.path(archive_dir(path), paste0(hashes[[i]], ".R"))
    if (!file.exists(file)) {
      write_utf8(codes[[i]], file)
    }
  }
  invisible(hashes)
}
