function(path, file, line, end_line) {
  out <- git_lines(
    path,
    c(
      "blame",
      "--line-porcelain",
      "-L",
      paste0(line, ",", end_line),
      "--",
      shQuote(file)
    )
  )
  authors <- sub("^author ", "", grep("^author ", out, value = TRUE))
  if (length(authors) == 0) {
    return(NA_character_)
  }
  authors[authors == "Not Committed Yet"] <- current_user(path)
  counts <- table(factor(authors, levels = unique(authors)))
  names(counts)[which.max(counts)]
}
