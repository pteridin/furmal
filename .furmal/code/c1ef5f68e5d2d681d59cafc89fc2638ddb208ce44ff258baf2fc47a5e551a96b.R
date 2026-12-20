function(nodes, edges) {
  status <- nodes$status
  is_fn <- nodes$kind %in% c("function", "unrecorded")
  for (i in which(nodes$kind == "target")) {
    up <- upstream(nodes$id[[i]], edges)
    st <- status[nodes$id %in% up & is_fn]
    status[[i]] <- if ("rejected" %in% st) {
      "rejected"
    } else if ("unrecorded" %in% st) {
      "unrecorded"
    } else if (length(st) == 0) {
      "none"
    } else if (all(st == "validated")) {
      "validated"
    } else {
      "pending"
    }
  }
  status
}
