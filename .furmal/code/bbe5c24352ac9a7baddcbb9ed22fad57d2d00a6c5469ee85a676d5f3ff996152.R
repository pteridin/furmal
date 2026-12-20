function(text, targets = NULL) {
  blocks <- vapply(
    md_paragraphs(text),
    function(para) {
      lines <- strsplit(para, "\n")[[1]]
      bullet <- grepl("^\\s*[*-] ", lines)
      # Text before the first bullet is a paragraph; each bullet runs on
      # until the next one.
      group <- cumsum(bullet)
      parts <- split(lines, group)
      html <- vapply(
        names(parts),
        function(g) {
          text <- paste(
            trimws(sub("^\\s*[*-] ", "", parts[[g]])),
            collapse = " "
          )
          text <- md_inline(text, targets)
          if (g == "0") {
            paste0("<p>", text, "</p>")
          } else {
            paste0("<li>", text, "</li>")
          }
        },
        character(1)
      )
      items <- names(parts) != "0"
      paste0(
        paste(html[!items], collapse = ""),
        if (any(items)) {
          paste0("<ul>", paste(html[items], collapse = ""), "</ul>")
        }
      )
    },
    character(1)
  )
  paste(blocks, collapse = "")
}
