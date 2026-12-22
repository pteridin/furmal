function(graph, selected = NULL, tips = NULL) {
  d <- graph_dims
  nodes <- graph$nodes
  edges <- graph$edges
  focus <- NULL
  if (!is.null(selected) && selected %in% nodes$id) {
    focus <- c(
      selected,
      upstream(selected, edges),
      upstream(selected, edges, TRUE),
      graph$data$from[graph$data$to == selected],
      graph$data$to[graph$data$from == selected]
    )
  }
  n_calls <- nrow(edges)
  edges <- rbind(edges, graph$data[c("from", "to")])
  idx_from <- match(edges$from, nodes$id)
  idx_to <- match(edges$to, nodes$id)
  ok <- !is.na(idx_from) & !is.na(idx_to)
  edge_svg <- vapply(
    which(ok),
    function(k) {
      a <- idx_from[[k]]
      b <- idx_to[[k]]
      x1 <- nodes$x[[a]] + d$node_w
      y1 <- nodes$y[[a]] + d$node_h / 2
      x2 <- nodes$x[[b]]
      y2 <- nodes$y[[b]] + d$node_h / 2
      bend <- max(20, abs(x2 - x1) / 2)
      cls <- c(
        "fm-edge",
        if (k > n_calls) "fm-edge-data",
        if (!nodes$status[[a]] %in% c("validated", "none")) "fm-edge-todo",
        if (
          !is.null(focus) &&
            !(edges$from[[k]] %in% focus && edges$to[[k]] %in% focus)
        ) {
          "fm-dim"
        }
      )
      sprintf(
        "<path class='%s' data-from='%s' data-to='%s' d='M%g %g C%g %g %g %g %g %g'/>",
        paste(cls, collapse = " "),
        html_escape(edges$from[[k]]),
        html_escape(edges$to[[k]]),
        x1,
        y1,
        x1 + bend,
        y1,
        x2 - bend,
        y2,
        x2,
        y2
      )
    },
    character(1)
  )
  node_svg <- vapply(
    seq_len(nrow(nodes)),
    function(i) graph_node_svg(nodes[i, , drop = FALSE], focus, selected, tips),
    character(1)
  )
  paste0(
    sprintf(
      "<svg class='fm-graph' xmlns='http://www.w3.org/2000/svg' viewBox='0 0 %g %g' width='%g' height='%g' role='img' aria-label='Pipeline graph'>",
      graph$width,
      graph$height,
      graph$width,
      graph$height
    ),
    "<g class='fm-viewport'>",
    "<g class='fm-edges'>",
    paste(edge_svg, collapse = ""),
    "</g><g class='fm-nodes'>",
    paste(node_svg, collapse = ""),
    "</g></g></svg>"
  )
}
