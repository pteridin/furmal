function(x) {
  runs <- regmatches(x, gregexpr("`+", x))[[1]]
  if (length(runs) == 0) 0L else max(nchar(runs))
}
