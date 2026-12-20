function(path, name, file, hash, by, note, now = Sys.time()) {
  old <- feedback_read(path)
  entry <- data.frame(
    name = name,
    file = file,
    hash = hash,
    by = by,
    at = utc_now(now),
    note = note
  )
  all <- rbind(old, entry)
  entries <- lapply(seq_len(nrow(all)), \(i) as.list(all[i, ]))
  dir.create(furmal_dir(path), showWarnings = FALSE)
  yaml::write_yaml(entries, feedback_path(path))
  invisible(all)
}
