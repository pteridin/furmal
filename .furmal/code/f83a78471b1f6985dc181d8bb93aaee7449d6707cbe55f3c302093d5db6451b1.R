function(bytes) {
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
