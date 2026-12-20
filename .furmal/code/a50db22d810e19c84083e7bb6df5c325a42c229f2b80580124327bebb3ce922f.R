function(id, edges, down = FALSE) {
  if (down) {
    edges <- data.frame(from = edges$to, to = edges$from)
  }
  seen <- character()
  todo <- id
  while (length(todo) > 0) {
    nxt <- setdiff(edges$from[edges$to %in% todo], seen)
    seen <- c(seen, nxt)
    todo <- nxt
  }
  seen
}
