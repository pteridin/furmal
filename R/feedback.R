# Review feedback (.furmal/feedback.yaml): notes from reviewers who did not
# approve a function. Append-only; not part of the snapshots or the hashes.

feedback_path <- function(path) {
  file.path(furmal_dir(path), "feedback.yaml")
}

feedback_read <- function(path) {
  file <- feedback_path(path)
  entries <- if (file.exists(file)) yaml::read_yaml(file) else list()
  get <- \(field) {
    vapply(
      entries,
      \(e) if (is.null(e[[field]])) NA_character_ else as.character(e[[field]]),
      character(1)
    )
  }
  data.frame(
    name = get("name"),
    file = get("file"),
    hash = get("hash"),
    by = get("by"),
    at = get("at"),
    note = get("note")
  )
}

feedback_write <- function(path, name, file, hash, by, note, now = Sys.time()) {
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
