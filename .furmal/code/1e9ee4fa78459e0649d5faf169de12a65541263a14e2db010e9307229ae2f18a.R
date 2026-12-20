function(path, fns, created_by = current_user(path)) {
  latest <- snapshot_latest(path)
  written <- !same_functions(fns, latest)
  n <- if (written) {
    snapshot_write(path, fns, created_by = created_by)
  } else {
    latest$snapshot
  }
  archive_write(path, fns$hash, fns$code)
  s <- summarise_functions(fns)
  write_badge(path, s$verified, s$functions)
  list(n = as.integer(n), written = written)
}
