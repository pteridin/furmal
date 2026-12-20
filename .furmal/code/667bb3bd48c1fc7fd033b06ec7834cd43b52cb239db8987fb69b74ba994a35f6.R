function(path, fns, created_by, now = Sys.time()) {
  n <- max(c(snapshot_numbers(path), 0L)) + 1L
  dir.create(furmal_dir(path), showWarnings = FALSE)
  na_null <- \(x) if (is.na(x)) NULL else x
  functions <- lapply(seq_len(nrow(fns)), function(i) {
    list(
      name = fns$name[[i]],
      file = fns$file[[i]],
      line = as.integer(fns$line[[i]]),
      hash = fns$hash[[i]],
      implementer = na_null(fns$implementer[[i]]),
      verified = isTRUE(fns$verified[[i]]),
      verified_by = na_null(fns$verified_by[[i]]),
      verified_at = na_null(fns$verified_at[[i]])
    )
  })
  record <- list(
    furmal_version = as.character(utils::packageVersion("furmal")),
    hash_version = 1L,
    snapshot = n,
    created_at = utc_now(now),
    created_by = created_by,
    summary = summarise_functions(fns),
    functions = functions
  )
  yaml::write_yaml(
    record,
    snapshot_path(path, n),
    handlers = list(logical = yaml_logical)
  )
  n
}
