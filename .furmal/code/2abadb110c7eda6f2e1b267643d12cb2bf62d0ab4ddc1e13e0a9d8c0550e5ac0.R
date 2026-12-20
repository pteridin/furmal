function(text, targets = NULL) {
  code <- gregexpr("`[^`]+`", text)
  plain <- regmatches(text, code, invert = TRUE)[[1]]
  spans <- regmatches(text, code)[[1]]
  plain <- vapply(plain, md_plain, character(1), targets = targets)
  spans <- sprintf(
    "<code>%s</code>",
    html_escape(substr(spans, 2, nchar(spans) - 1))
  )
  paste0(plain, c(spans, ""), collapse = "")
}
