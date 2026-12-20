function(path, n_verified, n_total) {
  dir.create(furmal_dir(path), showWarnings = FALSE)
  file <- file.path(furmal_dir(path), "badge.svg")
  writeLines(badge_svg(n_verified, n_total), file)
  invisible(file)
}
