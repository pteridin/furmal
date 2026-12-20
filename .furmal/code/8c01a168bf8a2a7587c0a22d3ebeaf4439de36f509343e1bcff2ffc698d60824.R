function(path) {
  r_dir <- file.path(path, "R")
  if (!dir.exists(r_dir)) {
    cli::cli_abort("No {.file R/} folder found in {.path {path}}.")
  }
  files <- sort(list.files(r_dir, pattern = "\\.[Rr]$"))
  encoding <- source_encoding(path)
  tables <- lapply(files, \(f) scan_file(path, file.path("R", f), encoding))
  fns <- do.call(rbind, c(list(empty_functions()), tables))
  fns <- fns[order(fns$file, fns$line), , drop = FALSE]
  rownames(fns) <- NULL

  dups <- unique(fns$name[duplicated(fns$name)])
  if (length(dups) > 0) {
    cli::cli_warn(c(
      "{cli::qty(length(dups))}Function{?s} defined more than once: {.fn {dups}}.",
      "i" = "Each definition is recorded separately."
    ))
  }
  fns
}
