function(fns, edges) {
  keys <- fn_key(fns)
  pos <- order(fns$file, fns$line)
  rank <- integer(length(keys))
  rank[pos] <- seq_along(pos)
  topo <- graph_topo(keys, edges, rank)
  unlist(lapply(topo$order, function(k) {
    members <- which(topo$comp == k)
    members[order(rank[members])]
  }))
}
