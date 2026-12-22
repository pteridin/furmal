function(nodes, edges) {
  status <- nodes$status
  unrec <- nodes$id[nodes$kind == "unrecorded"]
  if (length(unrec) == 0) {
    return(status)
  }
  for (i in which(nodes$kind == "function")) {
    if (any(upstream(nodes$id[[i]], edges) %in% unrec)) {
      status[[i]] <- switch(
        status[[i]],
        validated = "waiting",
        ready = "blocked",
        status[[i]]
      )
    }
  }
  status
}
