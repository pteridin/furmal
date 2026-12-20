function(doc, targets = NULL) {
  if (length(doc) == 0) {
    return("<div class='fm-doc fm-doc-none'>No roxygen documentation.</div>")
  }
  d <- roxygen_parse(doc)
  chips <- c(
    if ("export" %in% d$flags) "<span class='fm-chip'>exported</span>",
    if ("noRd" %in% d$flags) "<span class='fm-chip'>internal</span>"
  )
  section <- function(heading, body) {
    sprintf(
      "<div class='fm-doc-sec'><div class='fm-doc-h'>%s</div>%s</div>",
      heading,
      body
    )
  }
  params <- if (nrow(d$params) > 0) {
    rows <- sprintf(
      "<tr><td class='fm-doc-arg'>%s</td><td>%s</td></tr>",
      html_escape(d$params$name),
      vapply(d$params$text, md_compact, character(1), targets = targets)
    )
    section(
      "Arguments",
      paste0(
        "<table class='fm-doc-params'>",
        paste(rows, collapse = ""),
        "</table>"
      )
    )
  }
  examples <- if (!is.null(d$examples) && nzchar(d$examples)) {
    lines <- split_lines(d$examples)
    tokens <- highlight_tokens(d$examples, targets)
    html <- vapply(
      seq_along(lines),
      \(i) highlight_line(lines[[i]], tokens[[i]], targets),
      character(1)
    )
    section(
      "Examples",
      paste0(
        "<pre class='fm-doc-ex'>",
        paste(html, collapse = "\n"),
        "</pre>"
      )
    )
  }
  sections <- vapply(
    seq_len(nrow(d$sections)),
    \(i) {
      section(
        html_escape(d$sections$heading[[i]]),
        md_block(d$sections$text[[i]], targets)
      )
    },
    character(1)
  )
  paste0(
    "<details class='fm-doc' open><summary>Documentation",
    paste(chips, collapse = ""),
    "</summary>",
    if (!is.null(d$title)) {
      sprintf("<div class='fm-doc-title'>%s</div>", md_inline(d$title, targets))
    },
    if (!is.null(d$description)) md_block(d$description, targets),
    params,
    if (!is.null(d$returns)) section("Returns", md_compact(d$returns, targets)),
    paste(sections, collapse = ""),
    examples,
    "</details>"
  )
}
