function(fns, fn, file, call = parent.frame()) {
  in_file <- if (is.null(file)) {
    rep(TRUE, nrow(fns))
  } else {
    fns$file == file
  }
  if (!is.null(file) && !any(in_file)) {
    cli::cli_abort("No functions found in {.file {file}}.", call = call)
  }
  if (is.null(fn)) {
    return(which(in_file))
  }
  unknown <- setdiff(fn, fns$name[in_file])
  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "Unknown function{?s}: {.fn {unknown}}.",
        "i" = "Known: {.fn {unique(fns$name[in_file])}}."
      ),
      call = call
    )
  }
  rows <- which(fns$name %in% fn & in_file)
  ambiguous <- unique(fns$name[rows][duplicated(fns$name[rows])])
  if (length(ambiguous) > 0) {
    files <- unique(fns$file[fns$name %in% ambiguous])
    cli::cli_abort(
      c(
        "{.fn {ambiguous}} {?is/are} defined in several files: {.file {files}}.",
        "i" = "Choose one with the {.arg file} argument."
      ),
      call = call
    )
  }
  rows
}
