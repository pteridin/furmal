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
  tables <- lapply(files, \(f) scan_file(path, file.path("R", f)))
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
#' @returns A functions table, as from `find_functions()`.
#' @noRd
scan_file <- function(path, file) {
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
    return(NULL)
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
