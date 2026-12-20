function(path) {
  numbers <- rev(snapshot_numbers(path))
  entries <- lapply(numbers, function(n) {
    fns <- snapshot_read(path, n)$functions
    fns$snapshot <- rep(n, nrow(fns))
    fns
  })
  empty <- functions_from_yaml(list())
  empty$snapshot <- integer()
  do.call(rbind, c(list(empty), entries))
}
