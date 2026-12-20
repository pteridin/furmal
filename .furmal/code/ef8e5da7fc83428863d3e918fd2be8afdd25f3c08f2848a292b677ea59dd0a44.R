function(x) {
  gsub("([\\\\`*_\\[\\]#<>|$@])", "\\\\\\1", x, perl = TRUE)
}
