function(old, new, first_line = 1L) {
  d <- diff_lines(old, new)
  esc <- \(x) ifelse(is.na(x), "", html_escape(x))
  new_no <- ifelse(is.na(d$new_line), NA, d$new_line + first_line - 1L)
  only_new <- all(is.na(old))
  rows <- vapply(
    seq_len(nrow(d)),
    function(i) {
      type <- d$type[[i]]
      old_text <- esc(d$old_text[[i]])
      new_text <- esc(d$new_text[[i]])
      if (type == "change") {
        parts <- inline_change(d$old_text[[i]], d$new_text[[i]])
        mark <- \(p, cls) {
          paste0(
            html_escape(p[["prefix"]]),
            "<span class='",
            cls,
            "'>",
            html_escape(p[["middle"]]),
            "</span>",
            html_escape(p[["suffix"]])
          )
        }
        old_text <- mark(parts$old, "fm-del-word")
        new_text <- mark(parts$new, "fm-add-word")
      }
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
