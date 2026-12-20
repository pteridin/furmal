function(path, file, encoding = source_encoding(path)) {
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
  lines <- strsplit(rawToChar(bytes), "\r\n|\r|\n", useBytes = TRUE)[[1]]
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
