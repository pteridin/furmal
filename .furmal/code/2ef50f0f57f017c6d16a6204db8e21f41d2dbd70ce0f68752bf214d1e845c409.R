function(graph, id, pipeline, targets = NULL) {
  nodes <- graph$nodes
  node <- nodes[nodes$id == id, , drop = FALSE]
  name <- sub("^tar:", "", id)
  command <- pipeline$targets$command[pipeline$targets$name == name]
  command <- if (length(command) == 1) command else ""
  lines <- split_lines(command)
  tokens <- highlight_tokens(command, targets)
  code <- vapply(
    seq_along(lines),
    \(i) highlight_line(lines[[i]], tokens[[i]], targets),
    character(1)
  )

  up <- upstream(id, graph$edges)
  fns <- nodes[
    nodes$id %in% up & nodes$kind %in% c("function", "unrecorded"),
    ,
    drop = FALSE
  ]
  built_from <- if (nrow(fns) == 0) {
    "<p class='fm-muted'>No recorded functions.</p>"
  } else {
    items <- vapply(
      seq_len(nrow(fns)),
      function(i) {
        f <- fns[i, , drop = FALSE]
        if (f$kind == "unrecorded") {
          return(sprintf(
            "<li><span class='fm-unrec'>%s</span> &mdash; not recorded by furmal: move it to <code>R/</code></li>",
            html_escape(f$label)
          ))
        }
        status <- switch(
          f$status,
          validated = "ok",
          rejected = "bad",
          "todo"
        )
        tip <- targets$tip[match(f$key, targets$key)]
        sprintf(
          "<li><span class='fm-call fm-call-%s' data-key='%s'%s>%s</span> &mdash; %s</li>",
          status,
          html_escape(f$key),
          if (length(tip) == 1 && !is.na(tip)) {
            sprintf(" data-tip='%s'", html_escape(tip))
          } else {
            ""
          },
          html_escape(f$label),
          f$status
        )
      },
      character(1)
    )
    paste0("<ul>", paste(items, collapse = ""), "</ul>")
  }

  down <- graph$edges$to[graph$edges$from == id]
  down <- nodes$label[nodes$id %in% down]
  used_by <- if (length(down) == 0) {
    "<p class='fm-muted'>No other target.</p>"
  } else {
    paste0(
      "<p>",
      paste(sprintf("<code>%s</code>", html_escape(down)), collapse = ", "),
      "</p>"
    )
  }
  group <- if (!is.na(node$group)) {
    sprintf(
      "<p class='fm-muted'>Part of <b>%s</b> (<code>tar_map()</code>).</p>",
      html_escape(sub("^grp:", "", node$group))
    )
  } else {
    ""
  }
  paste0(
    "<div class='fm-target'>",
    sprintf(
      "<h2><span class='fm-pill fm-st-%s'><i></i>%s</span> <span class='fm-target-kind'>target</span></h2>",
      node$status,
      html_escape(name)
    ),
    sprintf("<p>%s</p>", lineage_text[[node$status]]),
    group,
    sprintf(
      "<pre class='fm-code fm-target-cmd'>%s</pre>",
      paste(code, collapse = "\n")
    ),
    "<h3>Built from</h3>",
    built_from,
    "<h3>Used by</h3>",
    used_by,
    "</div>"
  )
}
