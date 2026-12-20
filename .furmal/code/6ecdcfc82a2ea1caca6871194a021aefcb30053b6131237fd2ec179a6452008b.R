function(x, n = 140) {
  if (nchar(x) > n) paste0(substr(x, 1, n - 1), "\u2026") else x
}
