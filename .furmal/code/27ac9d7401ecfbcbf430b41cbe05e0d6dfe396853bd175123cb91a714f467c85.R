function(path) {
  files <- list.files(furmal_dir(path), pattern = "^[0-9]+\\.yaml$")
  sort(as.integer(sub("\\.yaml$", "", files)))
}
