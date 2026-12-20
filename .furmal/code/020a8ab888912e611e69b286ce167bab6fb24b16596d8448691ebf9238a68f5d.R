function(x) {
  if (length(x) == 0 || all(is.na(x))) {
    return(character())
  }
  unlist(strsplit(paste(x, collapse = "\n"), "\n", fixed = TRUE))
}
