# Scanning R/ for top-level function definitions and hashing them.

#' Find and hash all top-level function definitions in `R/`
#'
#' @param path Path to the project root.
#' @returns The functions table: a data.frame with one row per definition and
#'   columns `name`, `file`, `line`, `end_line`, `hash` and `code`, sorted by
#'   file and line. Warns about names defined more than once.
#' @noRd
find_functions <- function(path) {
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

#' An empty functions table
#'
#' @returns A data.frame with no rows.
#' @noRd
empty_functions <- function() {
  data.frame(
    name = character(),
    file = character(),
    line = integer(),
    end_line = integer(),
    hash = character(),
    code = character()
  )
}

#' Find and hash the function definitions in one file
#'
#' @param path Path to the project root.
#' @param file File relative to `path`, with `/` separators.
#' @param encoding Encoding of the file, from `source_encoding()`.
#' @returns A functions table, as from `find_functions()`.
#' @noRd
scan_file <- function(path, file, encoding = source_encoding(path)) {
  lines <- read_source(path, file, encoding)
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
      code = srcref_text(lines, def$srcref)
    )
  })
  do.call(rbind, c(list(empty_functions()), rows))
}

#' The source text of a srcref
#'
#' Cuts at the srcref's columns (as counted by the parser, see
#' `char_cols()`). `as.character(srcref)` goes wrong on lines with multibyte
#' characters.
#'
#' @param lines Lines of the file, in UTF-8.
#' @param srcref A srcref into `lines`.
#' @returns The text as a string, in UTF-8.
#' @noRd
srcref_text <- function(lines, srcref) {
  text <- lines[srcref[[1]]:srcref[[3]]]
  n <- length(text)
  last <- text[[n]]
  text[[n]] <- substr(last, 1, sum(char_cols(last) <= srcref[[6]]))
  first <- text[[1]]
  text[[1]] <- substr(
    first,
    sum(char_cols(first) < srcref[[5]]) + 1,
    nchar(first)
  )
  paste(text, collapse = "\n")
}

#' Recognise a function definition
#'
#' Handles `name <- function(...)`, `name = function(...)` and
#' `(function(...)) -> name`, with parentheses allowed around the function.
#'
#' @param expr A top-level expression.
#' @returns `list(name, srcref)` with the srcref of the function expression,
#'   or `NULL` when `expr` is not a definition.
#' @noRd
as_definition <- function(expr) {
  if (!is.call(expr) || length(expr) != 3) {
    return(NULL)
  }
  op <- expr[[1]]
  if (!(identical(op, quote(`<-`)) || identical(op, quote(`=`)))) {
    return(NULL)
  }
  if (!is.symbol(expr[[2]])) {
    return(NULL)
  }
  rhs <- expr[[3]]
  while (is.call(rhs) && identical(rhs[[1]], quote(`(`))) {
    rhs <- rhs[[2]]
  }
  if (!is.call(rhs) || !identical(rhs[[1]], quote(`function`))) {
    return(NULL)
  }
  srcref <- if (length(rhs) >= 4) rhs[[4]] else NULL
  if (!inherits(srcref, "srcref")) {
    return(NULL) # nocov: files are parsed with keep.source = TRUE.
  }
  list(name = as.character(expr[[2]]), srcref = srcref)
}

#' Hash of a function's code
#'
#' Hashes the terminal, non-comment tokens within `srcref`. Changing this
#' changes every hash ever recorded (see `hash_version`).
#'
#' @param pd Parse data of the file's terminal, non-comment tokens.
#' @param srcref Srcref of the function expression.
#' @returns The hash as a string.
#' @noRd
hash_tokens <- function(pd, srcref) {
  start <- srcref[[1]] * 1e6 + srcref[[5]]
  end <- srcref[[3]] * 1e6 + srcref[[6]]
  tok_start <- pd$line1 * 1e6 + pd$col1
  tok_end <- pd$line2 * 1e6 + pd$col2
  tok <- pd[tok_start >= start & tok_end <= end, , drop = FALSE]
  text <- utils::getParseText(pd, tok$id)
  cli::hash_sha256(paste(paste0(tok$token, "\t", text), collapse = "\n"))
}
