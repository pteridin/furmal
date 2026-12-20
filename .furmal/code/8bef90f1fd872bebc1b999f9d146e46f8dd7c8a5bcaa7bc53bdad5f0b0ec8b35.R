function(path, fns) {
  files <- unique(fns$file)
  encoding <- source_encoding(path)
  sources <- lapply(files, \(f) read_source(path, f, encoding))
  names(sources) <- files
  docs <- lapply(seq_len(nrow(fns)), function(i) {
    roxygen_above(sources[[fns$file[[i]]]], fns$line[[i]])
  })
  names(docs) <- paste(fns$file, fns$name)
  docs
}
