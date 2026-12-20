function(line) {
  chars <- strsplit(line, "")[[1]]
  cols <- integer(length(chars))
  cur <- 1L
  for (k in seq_along(chars)) {
    cols[[k]] <- cur
    cur <- if (chars[[k]] == "\t") {
      ((cur - 1L) %/% 8L + 1L) * 8L + 1L
    } else {
      cur + 1L
    }
  }
  cols
}
