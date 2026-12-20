function(graph, sweeps = 4L) {
  d <- graph_dims
  nodes <- graph$nodes
  ids <- nodes$id
  topo <- graph_topo(ids, graph$edges)
  comp <- topo$comp
  from <- comp[match(graph$edges$from, ids)]
  to <- comp[match(graph$edges$to, ids)]
  ok <- !is.na(from) & !is.na(to) & from != to
  clayer <- integer(length(topo$order))
  for (k in topo$order) {
    up <- from[ok & to == k]
    clayer[[k]] <- if (length(up) > 0) max(clayer[up]) + 1L else 0L
  }
  # Then move nodes right, next to their first use, so that sources (raw
  # data, helpers used late) don't stretch edges across the whole graph.
  for (k in rev(topo$order)) {
    down <- to[ok & from == k]
    if (length(down) > 0) {
      clayer[[k]] <- min(clayer[down]) - 1L
    }
  }
  layer <- clayer[comp]
  start <- integer(length(ids))
  start[unlist(lapply(topo$order, \(k) which(comp == k)))] <- seq_along(ids)

  e_from <- match(graph$edges$from, ids)
  e_to <- match(graph$edges$to, ids)
  ke <- !is.na(e_from) & !is.na(e_to)
  e_from <- e_from[ke]
  e_to <- e_to[ke]
  pos <- as.numeric(start)
  # Rows within each layer by `pos`; ties keep the order of `tie`.
  rank_rows <- function(pos, tie = pos) {
    row <- integer(length(ids))
    for (l in unique(layer)) {
      i <- which(layer == l)
      row[i[order(pos[i], tie[i])]] <- seq_along(i) - 1L
    }
    row
  }
  row <- rank_rows(start)
  for (s in seq_len(sweeps)) {
    down <- s %% 2 == 1
    nb_self <- if (down) e_to else e_from
    nb_other <- if (down) e_from else e_to
    bary <- vapply(
      seq_along(ids),
      function(i) {
        o <- nb_other[nb_self == i]
        o <- o[if (down) layer[o] < layer[[i]] else layer[o] > layer[[i]]]
        if (length(o) == 0) row[[i]] else mean(row[o])
      },
      numeric(1)
    )
    row <- rank_rows(bary, row)
  }
  nodes$layer <- layer
  nodes$row <- row
  nodes$x <- d$pad + layer * d$col_w
  nodes$y <- d$pad + row * d$row_h
  graph$nodes <- nodes
  graph$width <- 2 * d$pad + max(c(0L, layer)) * d$col_w + d$node_w
  graph$height <- 2 * d$pad + max(c(0L, row)) * d$row_h + d$node_h
  graph
}
