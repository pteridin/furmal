function(
  fn,
  prev,
  feedback,
  by,
  targets = NULL,
  back = NULL,
  doc = character(),
  chain = NULL,
  received = NULL
) {
  tags <- shiny::tags
  waits <- chain_note(chain, targets)
  status <- if (fn$verified) {
    tags$span(
      class = "fm-badge fm-badge-ok",
      paste(
        "verified by",
        fn$verified_by,
        "\u00b7",
        sub("T.*", "", fn$verified_at)
      )
    )
  } else {
    tags$span(class = "fm-badge fm-badge-todo", "unverified")
  }
  own <- if (!fn$verified && identical(fn$implementer, by)) {
    tags$div(
      class = "fm-note fm-note-warn",
      "You implemented this function. Your approval does not count under the four-eyes principle."
    )
  }
  notes <- if (nrow(feedback) > 0) {
    tags$div(
      class = "fm-note fm-note-bad",
      tags$strong("Earlier feedback"),
      lapply(rev(seq_len(nrow(feedback))), function(i) {
        same <- feedback$hash[[i]] == fn$hash
        tags$div(
          class = "fm-feedback",
          tags$span(
            class = "fm-feedback-meta",
            sprintf(
              "%s \u00b7 %s%s",
              feedback$by[[i]],
              sub("T.*", "", feedback$at[[i]]),
              if (same) {
                " \u00b7 this exact code"
              } else {
                " \u00b7 an earlier version"
              }
            )
          ),
          tags$span(feedback$note[[i]])
        )
      })
    )
  }
  caption <- if (is.null(prev)) {
    "New function: no earlier version recorded."
  } else if (prev$verified) {
    sprintf(
      "Left: version approved by %s on %s (snapshot %d). Right: current code.",
      prev$verified_by,
      sub("T.*", "", prev$verified_at),
      prev$snapshot
    )
  } else {
    sprintf(
      "Left: last recorded version (snapshot %d, never approved). Right: current code.",
      prev$snapshot
    )
  }
  old_code <- if (is.null(prev)) NA_character_ else prev$code
  back_link <- if (!is.null(back)) {
    tags$a(
      class = "fm-back",
      href = "#",
      title = "Back to the calling function (b)",
      onclick = "Shiny.setInputValue('back', Date.now(), {priority: 'event'}); return false;",
      paste0("\u2190 Back to ", back, "()")
    )
  }
  tags$div(
    back_link,
    tags$div(
      class = "fm-fn-head",
      tags$h2(class = "fm-fn-name", paste0(fn$name, "()")),
      tags$a(
        class = "fm-fn-file",
        href = "#",
        title = "Open in IDE",
        onclick = "Shiny.setInputValue('open', Date.now(), {priority: 'event'}); return false;",
        sprintf("%s:%d", fn$file, fn$line)
      ),
      status
    ),
    tags$div(
      class = "fm-meta",
      sprintf(
        "Implementer: %s \u00b7 hash %s",
        fn$implementer,
        substr(fn$hash, 1, 12)
      )
    ),
    own,
    waits,
    received,
    notes,
    shiny::HTML(docs_html(doc, targets)),
    tags$div(class = "fm-caption", caption),
    shiny::HTML(diff_html(
      old_code,
      fn$code,
      first_line = fn$line,
      targets = targets
    ))
  )
}
