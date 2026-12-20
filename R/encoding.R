# Reading source files in their encoding and writing furmal's own files.
# Sources are converted to UTF-8 on reading, so hashes don't depend on the
# encoding or line endings of a file. Everything in .furmal/ is UTF-8 with LF
# line endings on every platform.

#' The encoding of a project's source files
#'
#' `encoding` in `.furmal/config.yaml` comes first, then the `Encoding`
#' field of `DESCRIPTION`, then UTF-8.
#'
#' @param path Path to the project root.
#' @returns The encoding as a string, with attribute `from` (`"config"`,
#'   `"DESCRIPTION"` or `"default"`). Fails for encodings [iconv()] doesn't
#'   know.
#' @noRd
source_encoding <- function(path) {
  enc <- read_config(path)$encoding
  from <- "config"
  if (is.null(enc)) {
    desc <- file.path(path, "DESCRIPTION")
    if (file.exists(desc)) {
      enc <- read.dcf(desc, fields = "Encoding")[1, 1]
      enc <- if (is.na(enc)) NULL else trimws(enc)
      from <- "DESCRIPTION"
    }
  }
  if (is.null(enc)) {
    enc <- "UTF-8"
    from <- "default"
  }
  known <- tryCatch(
    !is.na(iconv("a", enc, "UTF-8")),
    error = function(e) FALSE
  )
  if (!is.character(enc) || length(enc) != 1 || !known) {
    cli::cli_abort(
      c(
        "Unknown encoding {.val {enc}} in {encoding_origin(from)}.",
        "i" = "Use a name {.fn iconv} knows, such as {.val UTF-8} or {.val latin1}."
      ),
      call = NULL
    )
  }
  structure(enc, from = from)
}

#' Where an encoding was declared, for messages
#' @param from Attribute `from` of `source_encoding()`.
#' @returns Inline cli markup.
#' @noRd
encoding_origin <- function(from) {
  switch(
    from,
    config = "{.file .furmal/config.yaml}",
    DESCRIPTION = "the {.field Encoding} field of {.file DESCRIPTION}",
    "furmal's default"
  ) |>
    cli::format_inline()
}

#' Read a source file as UTF-8 lines
#'
#' Drops a UTF-8 byte order mark, splits at LF, CRLF and CR, and converts
#' from `encoding` to UTF-8. Fails with a hint on how to declare the encoding
#' when the file has bytes that are invalid in `encoding`.
#'
#' @param path Path to the project root.
#' @param file File relative to `path`.
#' @param encoding Result of `source_encoding()`.
#' @returns A character vector of lines, marked as UTF-8.
#' @noRd
read_source <- function(path, file, encoding = source_encoding(path)) {
  full <- file.path(path, file)
  bytes <- readBin(full, "raw", file.size(full))
  if (length(bytes) == 0) {
    return(character())
  }
  if (
    length(bytes) >= 3 && identical(bytes[1:3], as.raw(c(0xef, 0xbb, 0xbf)))
  ) {
    bytes <- bytes[-(1:3)]
  }
  lines <- split_raw_lines(bytes)
  if (toupper(encoding) %in% c("UTF-8", "UTF8")) {
    bad <- !validUTF8(lines)
    Encoding(lines) <- "UTF-8"
  } else {
    converted <- iconv(lines, encoding, "UTF-8")
    bad <- is.na(converted)
    lines <- enc2utf8(converted)
  }
  if (any(bad)) {
    encoding_error(file, which(bad), encoding)
  }
  lines
}

#' Split bytes into lines at LF, CRLF and CR
#'
#' Works on the bytes, so it doesn't depend on how the regex engine of the
#' running R version treats strings that aren't valid UTF-8.
#'
#' @param bytes A raw vector.
#' @returns A character vector of lines, without line endings (encoding not
#'   marked). A final line ending doesn't start another line.
#' @noRd
split_raw_lines <- function(bytes) {
  cr <- bytes == as.raw(13)
  crlf <- cr & c(bytes[-1] == as.raw(10), FALSE)
  bytes <- bytes[!crlf]
  bytes[bytes == as.raw(13)] <- as.raw(10)
  lf <- bytes == as.raw(10)
  line <- cumsum(c(TRUE, lf[-length(lf)]))
  vapply(
    split(bytes, line),
    \(x) rawToChar(x[x != as.raw(10)]),
    character(1),
    USE.NAMES = FALSE
  )
}

#' Fail because a file has bytes that are invalid in its encoding
#' @param file File relative to the project root.
#' @param lines Numbers of the invalid lines.
#' @param encoding Result of `source_encoding()`.
#' @returns Nothing; always fails.
#' @noRd
encoding_error <- function(file, lines, encoding) {
  from <- attr(encoding, "from") %||% "default"
  shown <- utils::head(lines, 5)
  utf8 <- toupper(encoding) %in% c("UTF-8", "UTF8")
  cli::cli_abort(
    c(
      "{.file {file}} is not valid {encoding}: invalid bytes on line{?s} {shown}{if (length(lines) > 5) ', ...'}.",
      "i" = if (from == "default") {
        paste0("furmal reads source files as ", encoding, " by default.")
      } else {
        paste0(
          "furmal reads source files as ",
          encoding,
          ", as set in ",
          encoding_origin(from),
          "."
        )
      },
      "i" = paste0(
        "If the file uses another encoding",
        if (utf8) " (often {.val windows-1252} or {.val latin1} on Windows)",
        ", declare it in the {.field Encoding} field of {.file DESCRIPTION} ",
        "or as {.code encoding: <name>} in {.file .furmal/config.yaml}, ",
        "or re-save the file as UTF-8."
      )
    ),
    call = NULL
  )
}

#' Write lines as UTF-8 with LF line endings
#'
#' Writes bytes, so Windows doesn't turn line endings into CRLF. Line
#' endings inside `lines` become LF too.
#'
#' @param lines A character vector.
#' @param file Path of the file.
#' @returns `file`, invisibly.
#' @noRd
write_utf8 <- function(lines, file) {
  lines <- gsub("\r\n?", "\n", enc2utf8(as.character(lines)))
  con <- file(file, open = "wb")
  on.exit(close(con))
  writeBin(charToRaw(paste0(lines, "\n", collapse = "")), con)
  invisible(file)
}

#' Write YAML as UTF-8 with LF line endings
#' @param x An R object.
#' @param file Path of the file.
#' @param ... Passed on to [yaml::as.yaml()].
#' @returns `file`, invisibly.
#' @noRd
write_yaml_utf8 <- function(x, file, ...) {
  write_utf8(sub("\n$", "", yaml::as.yaml(x, ...)), file)
}
