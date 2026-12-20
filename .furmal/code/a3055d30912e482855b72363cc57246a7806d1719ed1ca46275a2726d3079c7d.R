function(path) {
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
