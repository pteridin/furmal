function(df, code = character(), widths = NULL) {
  widths <- widths %||%
    paste0("(", paste(rep("auto", ncol(df)), collapse = ", "), ")")
  cell <- function(x, col) {
    x <- as.character(x)
    if (col %in% code) {
      paste0("text(size: 8pt, raw(", typst_string(x), "))")
    } else {
      typst_string(x)
    }
  }
  titles <- vapply(names(df), \(n) paste0("strong(", typst_string(n), ")"), "")
  header <- paste0("table.header(", paste(titles, collapse = ", "), ")")
  rows <- vapply(
    seq_len(nrow(df)),
    function(i) {
      paste(
        vapply(names(df), \(col) cell(df[[col]][[i]], col), character(1)),
        collapse = ", "
      )
    },
    character(1)
  )
  c(
    "```{=typst}",
    "#table(",
    paste0("  columns: ", widths, ","),
    "  stroke: none,",
    "  inset: (x: 4pt, y: 3pt),",
    "  table.hline(),",
    paste0("  ", header, ","),
    "  table.hline(stroke: 0.5pt),",
    paste0("  ", rows, ","),
    "  table.hline(),",
    ")",
    "```",
    ""
  )
}
