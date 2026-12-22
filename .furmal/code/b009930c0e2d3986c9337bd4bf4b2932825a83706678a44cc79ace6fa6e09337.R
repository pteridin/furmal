function(fns, feedback, pipeline = NULL, folded = TRUE) {
  cedges <- call_edges(fns)
  chain <- chain_status(fns, cedges, feedback)
  keys <- fn_key(fns)
  nodes <- data.frame(
    id = prefix_ids("fn:", keys),
    kind = rep("function", length(keys)),
    label = sprintf("%s()", fns$name),
    key = keys,
    group = NA_character_,
    status = chain$chain
  )
  nodes$waits_on <- chain$waits_on
  edges <- data.frame(
    from = prefix_ids("fn:", cedges$from),
    to = prefix_ids("fn:", cedges$to)
  )
  notice <- pipeline$error
  counts <- NULL
  if (!is.null(pipeline) && nrow(pipeline$targets) > 0) {
    pg <- pipeline_graph(fns, pipeline)
    nodes <- rbind(nodes, pg$nodes)
    edges <- rbind(edges, pg$edges)
    edges <- edges[!duplicated(edges), , drop = FALSE]
    nodes$status <- unrecorded_upstream(nodes, edges)
    nodes$status <- lineage_status(nodes, edges)
    tg <- nodes$status[nodes$kind == "target"]
    counts <- c(validated = sum(tg == "validated"), total = length(tg))
    nodes <- fold_groups(nodes, edges, pipeline$groups, folded)
    edges <- nodes$edges
    nodes <- nodes$nodes
  }
  rownames(nodes) <- NULL
  rownames(edges) <- NULL
  list(
    nodes = nodes,
    edges = edges,
    data = data_edges(fns, pipeline),
    notice = notice,
    targets = counts
  )
}
