function(path, file) {
  lines <- readLines(file.path(path, file), encoding = "UTF-8", warn = FALSE)
  parsed <- tryCatch(
    parse(
      text = lines,
      keep.source = TRUE,
      srcfile = srcfilecopy(file, lines),
      encoding = "UTF-8"
    ),
    error = function(e) {
      msg <- strsplit(conditionMessage(e), "\n", fixed = TRUE)[[1]][[1]]
      cli::cli_abort(
        c(
          "Can't parse {.file {file}}.",
          "x" = "{msg}"
        ),
        call = NULL
      )
    }
  )
  if (length(parsed) == 0) {
    return(empty_functions())
  }
  pd <- utils::getParseData(parsed, includeText = TRUE)
  pd <- pd[pd$terminal & pd$token != "COMMENT", , drop = FALSE]
  pd <- pd[order(pd$line1, pd$col1), , drop = FALSE]
  srcrefs <- attr(parsed, "srcref")

  rows <- lapply(seq_along(parsed), function(i) {
    def <- as_definition(parsed[[i]])
    if (is.null(def)) {
      return(NULL)
    }
    data.frame(
      name = def$name,
      file = file,
      line = srcrefs[[i]][[1]],
      end_line = srcrefs[[i]][[3]],
      hash = hash_tokens(pd, def$srcref),
      code = paste(as.character(def$srcref), collapse = "\n")
    )
  })
  do.call(rbind, c(list(empty_functions()), rows))
}
