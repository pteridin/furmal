function(nodes, edges, groups, folded) {
  names <- unique(groups$group)
  if (isTRUE(folded)) {
    folded <- names
  } else if (isFALSE(folded)) {
    folded <- character()
  }
  worst <- c("rejected", "unrecorded", "pending", "none", "validated")
  for (g in intersect(names, folded)) {
    gid <- paste0("grp:", g)
    members <- nodes$id[nodes$group %in% gid]
    if (length(members) == 0) {
      next
    }
    st <- nodes$status[nodes$id %in% members]
    grp <- data.frame(
      id = gid,
      kind = "group",
      label = sprintf("%s \u00d7 %d", g, length(members)),
      key = NA_character_,
      group = NA_character_,
      status = worst[min(match(st, worst))]
    )
    grp$waits_on <- list(character())
    nodes <- rbind(nodes[!nodes$id %in% members, , drop = FALSE], grp)
    edges$from[edges$from %in% members] <- gid
    edges$to[edges$to %in% members] <- gid
    edges <- edges[edges$from != edges$to, , drop = FALSE]
    edges <- edges[!duplicated(edges), , drop = FALSE]
  }
  list(nodes = nodes, edges = edges)
}
