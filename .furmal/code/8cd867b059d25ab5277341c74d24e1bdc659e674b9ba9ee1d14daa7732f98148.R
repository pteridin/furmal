function(fn, status, feedback, title = NULL) {
  state <- switch(
    status,
    ok = sprintf(
      "&#10003; verified by %s &middot; %s",
      html_escape(fn$verified_by),
      html_escape(sub("T.*", "", fn$verified_at))
    ),
    bad = {
      notes <- feedback$note[feedback$hash == fn$hash]
      paste(
        "&#10007; not OK:",
        html_escape(truncate_text(notes[[length(notes)]]))
      )
    },
    "unverified"
  )
  implementer <- if (is.na(fn$implementer)) "unknown" else fn$implementer
  paste0(
    "<div class='fm-tip-sig'>",
    html_escape(fn_signature(fn$name, fn$code)),
    "</div>",
    if (!is.null(title)) {
      paste0("<div class='fm-tip-title'>", md_inline(title), "</div>")
    },
    "<div class='fm-tip-loc'>",
    html_escape(fn$file),
    ":",
    fn$line,
    "</div><div class='fm-tip-status fm-tip-",
    status,
    "'>",
    state,
    "</div><div class='fm-tip-meta'>implemented by ",
    html_escape(implementer),
    "</div><div class='fm-tip-hint'>Click to review this function</div>"
  )
}
