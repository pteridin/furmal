function(x) {
  out <- ifelse(x, "true", "false")
  class(out) <- "verbatim"
  out
}
