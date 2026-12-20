function(chain, targets) {
  if (
    is.null(chain) ||
      nrow(chain) != 1 ||
      !chain$chain %in% c("blocked", "waiting") ||
      length(chain$waits_on[[1]]) == 0
  ) {
    return(NULL)
  }
  keys <- chain$waits_on[[1]]
  links <- vapply(
    keys,
    function(key) {
      i <- match(key, targets$key)
      status <- if (is.na(i)) "todo" else targets$status[[i]]
      sprintf(
        "<span class='fm-call fm-call-%s' data-key='%s'%s>%s()</span>",
        status,
        html_escape(key),
        if (is.na(i)) {
          ""
        } else {
          sprintf(" data-tip='%s'", html_escape(targets$tip[[i]]))
        },
        html_escape(sub(".* ", "", key))
      )
    },
    character(1)
  )
  shiny::tags$div(
    class = "fm-note fm-chain-note",
    shiny::HTML(sprintf(
      "Calls unverified %s; this counts as validated only once %s.",
      paste(links, collapse = ", "),
      if (length(keys) == 1) "that is" else "those are"
    ))
  )
}
