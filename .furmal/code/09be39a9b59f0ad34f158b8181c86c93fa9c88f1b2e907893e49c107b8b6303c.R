function(graph, targets) {
  nodes <- graph$nodes
  tips <- vapply(
    seq_len(nrow(nodes)),
    function(i) {
      n <- nodes[i, , drop = FALSE]
      if (n$kind == "function") {
        j <- match(n$key, targets$key)
        if (!is.na(j)) {
          return(targets$tip[[j]])
        }
      }
      text <- switch(
        n$kind,
        unrecorded = "Not recorded by furmal: move it to <code>R/</code> to review it.",
        group = paste(
          "A <code>tar_map()</code> group. Click to show its targets.",
          lineage_text[n$status]
        ),
        "function" = chain_titles[n$status],
        lineage_text[n$status]
      )
      if (is.na(text)) {
        text <- n$status
      }
      sprintf("<b>%s</b><br>%s", html_escape(n$label), text)
    },
    character(1)
  )
  stats::setNames(tips, nodes$id)
}
