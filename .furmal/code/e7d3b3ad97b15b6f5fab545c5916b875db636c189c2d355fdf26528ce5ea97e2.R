function(lines, srcref) {
  text <- lines[srcref[[1]]:srcref[[3]]]
  n <- length(text)
  last <- text[[n]]
  text[[n]] <- substr(last, 1, sum(char_cols(last) <= srcref[[6]]))
  first <- text[[1]]
  text[[1]] <- substr(
    first,
    sum(char_cols(first) < srcref[[5]]) + 1,
    nchar(first)
  )
  paste(text, collapse = "\n")
}
