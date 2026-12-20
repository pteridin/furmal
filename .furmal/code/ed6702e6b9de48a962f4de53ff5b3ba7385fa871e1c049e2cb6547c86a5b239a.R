function(path, n) {
  file <- snapshot_path(path, n)
  if (!file.exists(file)) {
    cli::cli_abort("Snapshot {.file {file}} does not exist.", call = NULL)
  }
  record <- yaml::read_yaml(file)
  record$functions <- functions_from_yaml(record$functions)
  record
}
