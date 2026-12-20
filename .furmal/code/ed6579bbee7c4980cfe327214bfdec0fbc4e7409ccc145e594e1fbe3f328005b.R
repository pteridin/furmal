function(lines, line) {
  k <- line - 1L
  while (k >= 1L && grepl("^\\s*#'", lines[[k]])) {
    k <- k - 1L
  }
  if (k == line - 1L) {
    return(character())
  }
  sub("^\\s*#' ?", "", lines[(k + 1L):(line - 1L)])
}
