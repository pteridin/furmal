function(path, fns) {
  files <- unique(fns$file)
  sources <- lapply(
    files,
    \(f) readLines(file.path(path, f), encoding = "UTF-8", warn = FALSE)
  )
  names(sources) <- files
  docs <- lapply(seq_len(nrow(fns)), function(i) {
    roxygen_above(sources[[fns$file[[i]]]], fns$line[[i]])
  })
  names(docs) <- paste(fns$file, fns$name)
  docs
}
