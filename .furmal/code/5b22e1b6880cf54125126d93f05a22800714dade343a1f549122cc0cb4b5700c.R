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
  more <- length(keys) - 3
  keys <- utils::head(keys, 3)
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
      "Calls %s%s, which %s not validated yet; this counts as validated only once %s.",
      paste(links, collapse = ", "),
      if (more > 0) sprintf(" +%d more", more) else "",
      if (length(keys) == 1 && more <= 0) "is" else "are",
      if (length(keys) == 1 && more <= 0) "it is" else "they are"
    ))
  )
}
