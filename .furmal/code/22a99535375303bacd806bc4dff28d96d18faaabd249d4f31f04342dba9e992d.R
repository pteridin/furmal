function(x) {
  ifelse(is.na(x) | x == "", "\u2013", x)
}
