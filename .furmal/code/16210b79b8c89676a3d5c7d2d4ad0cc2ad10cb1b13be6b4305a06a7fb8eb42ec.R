function(x) {
  sub("\\s+$", "", sub("^\\s*\n", "", x))
}
