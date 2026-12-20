function(node, focus, selected, tips) {
  d <- graph_dims
  id <- node$id
  cls <- c(
    "fm-node",
    paste0("fm-kind-", node$kind),
    paste0("fm-st-", node$status),
    if (!is.null(focus) && !id %in% focus) "fm-dim",
    if (identical(id, selected)) "fm-sel"
  )
  tip <- if (!is.null(tips) && id %in% names(tips)) tips[[id]]
  attrs <- paste0(
    sprintf(" data-id='%s'", html_escape(id)),
    if (!is.na(node$key)) sprintf(" data-key='%s'", html_escape(node$key)),
    if (!is.null(tip)) sprintf(" data-tip='%s'", html_escape(tip))
  )
  x <- node$x
  y <- node$y
  stack <- if (node$kind == "group") {
    sprintf(
      "<rect class='fm-node-stack' x='%g' y='%g' width='%g' height='%g' rx='8'/>",
      x + 4,
      y - 4,
      d$node_w,
      d$node_h
    )
  } else {
    ""
  }
  marker <- if (node$kind %in% c("function", "unrecorded")) {
    "<tspan class='fm-node-fn'>\u0192 </tspan>"
  } else {
    ""
  }
  paste0(
    sprintf("<g class='%s'%s>", paste(cls, collapse = " "), attrs),
    stack,
    sprintf(
      "<rect class='fm-node-box' x='%g' y='%g' width='%g' height='%g' rx='8'/>",
      x,
      y,
      d$node_w,
      d$node_h
    ),
    sprintf(
      "<circle class='fm-node-dot' cx='%g' cy='%g' r='5'/>",
      x + 14,
      y + d$node_h / 2
    ),
    sprintf(
      "<text class='fm-node-label' x='%g' y='%g'>%s%s</text>",
      x + 26,
      y + d$node_h / 2 + 4,
      marker,
      html_escape(truncate_text(node$label, 22))
    ),
    "</g>"
  )
}
