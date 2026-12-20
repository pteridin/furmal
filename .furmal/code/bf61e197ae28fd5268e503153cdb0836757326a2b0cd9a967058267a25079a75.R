function(text, targets = NULL) {
  if (grepl("\n\\s*\n|(^|\n)\\s*[*-] ", text)) {
    md_block(text, targets)
  } else {
    md_inline(gsub("\\s*\n\\s*", " ", text), targets)
  }
}
