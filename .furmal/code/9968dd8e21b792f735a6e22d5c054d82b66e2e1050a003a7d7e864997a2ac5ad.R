function(graph) {
  fn <- graph$nodes$status[graph$nodes$kind %in% c("function", "unrecorded")]
  counts <- table(factor(fn, levels = chain_states))
  parts <- vapply(
    names(counts)[counts > 0],
    function(st) {
      sprintf(
        "<span class='fm-lg fm-st-%s'><i></i>%d %s</span>",
        st,
        counts[[st]],
        st
      )
    },
    character(1)
  )
  if (!is.null(graph$targets)) {
    parts <- c(
      parts,
      sprintf(
        "<span class='fm-lg fm-lg-targets'>targets %d/%d validated</span>",
        graph$targets[["validated"]],
        graph$targets[["total"]]
      )
    )
  }
  if (!is.null(graph$data) && nrow(graph$data) > 0) {
    parts <- c(
      parts,
      "<span class='fm-lg fm-lg-data'>- - data passed through a target</span>"
    )
  }
  notice <- if (!is.null(graph$notice)) {
    sprintf("<div class='fm-notice'>%s</div>", html_escape(graph$notice))
  } else {
    ""
  }
  paste0(
    "<div class='fm-legend'>",
    paste(parts, collapse = " \u00b7 "),
    "</div>",
    notice
  )
}
