function(old, new, first_line = 1L, targets = NULL) {
  d <- diff_lines(old, new)
  new_no <- ifelse(is.na(d$new_line), NA, d$new_line + first_line - 1L)
  only_new <- all(is.na(old))
  old_tokens <- if (only_new) list() else highlight_tokens(old, targets)
  new_tokens <- highlight_tokens(new, targets)
  side <- function(text, line, tokens, mark = NULL, mark_class = NULL) {
    if (is.na(line)) {
      return("")
    }
    highlight_line(text, tokens[[line]], targets, mark, mark_class)
  }
  # Character range of the middle part from inline_change().
  middle <- \(p) nchar(p[["prefix"]]) + c(1L, nchar(p[["middle"]]))
  rows <- vapply(
    seq_len(nrow(d)),
    function(i) {
      type <- d$type[[i]]
      old_mark <- new_mark <- NULL
      if (type == "change") {
        parts <- inline_change(d$old_text[[i]], d$new_text[[i]])
        old_mark <- middle(parts$old)
        new_mark <- middle(parts$new)
      }
      old_text <- side(
        d$old_text[[i]],
        d$old_line[[i]],
        old_tokens,
        old_mark,
        "fm-del-word"
      )
      new_text <- side(
        d$new_text[[i]],
        d$new_line[[i]],
        new_tokens,
        new_mark,
        "fm-add-word"
      )
      new_cell <- if (is.na(new_no[[i]])) {
        "<td class='fm-no'></td>"
      } else {
        sprintf(
          "<td class='fm-no fm-no-link' title='Open at line %1$d' onclick=\"Shiny.setInputValue('open_line', %1$d, {priority: 'event'})\">%1$d</td>",
          new_no[[i]]
        )
      }
      old_cells <- if (only_new) {
        ""
      } else {
        sprintf(
          "<td class='fm-no'>%s</td><td class='fm-code fm-old'>%s</td>",
          ifelse(is.na(d$old_line[[i]]), "", d$old_line[[i]]),
          old_text
        )
      }
      sprintf(
        "<tr class='fm-%s'>%s%s<td class='fm-code fm-new'>%s</td></tr>",
        type,
        old_cells,
        new_cell,
        new_text
      )
    },
    character(1)
  )
  paste0(
    "<div class='fm-diff-wrap'><table class='fm-diff",
    if (only_new) " fm-single",
    "'>",
    if (!only_new) {
      "<colgroup><col class='fm-col-no'><col class='fm-col-code'><col class='fm-col-no'><col class='fm-col-code'></colgroup>"
    } else {
      "<colgroup><col class='fm-col-no'><col class='fm-col-code'></colgroup>"
    },
    paste(rows, collapse = ""),
    "</table></div>"
  )
}
