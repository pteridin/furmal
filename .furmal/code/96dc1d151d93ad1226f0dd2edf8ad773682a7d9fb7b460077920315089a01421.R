function(key, data, targets) {
  data <- data[data$to == paste0("fn:", key), , drop = FALSE]
  if (nrow(data) == 0) {
    return(NULL)
  }
  items <- vapply(
    seq_len(nrow(data)),
    function(i) {
      from <- sub("^fn:", "", data$from[[i]])
      j <- match(from, targets$key)
      sprintf(
        "<span class='fm-call fm-call-%s' data-key='%s'%s>%s()</span> (via <code>%s</code>)",
        if (length(j) == 0 || is.na(j)) "todo" else targets$status[[j]],
        html_escape(from),
        if (length(j) == 0 || is.na(j)) {
          ""
        } else {
          sprintf(" data-tip='%s'", html_escape(targets$tip[[j]]))
        },
        html_escape(sub(".* ", "", from)),
        html_escape(data$via[[i]])
      )
    },
    character(1)
  )
  shiny::tags$div(
    class = "fm-note fm-data-note",
    shiny::HTML(sprintf(
      "Receives data from %s.",
      paste(items, collapse = ", ")
    ))
  )
}
