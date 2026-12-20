function(text, targets = NULL) {
  text <- html_escape(text)
  links <- gregexpr("\\[([^]]+)\\](\\(([^)]+)\\))?", text)
  regmatches(text, links) <- list(vapply(
    regmatches(text, links)[[1]],
    md_link,
    character(1),
    targets = targets
  ))
  gsub("\\*\\*([^*]+)\\*\\*", "<strong>\\1</strong>", text)
}
