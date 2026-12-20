function(ids, edges, rank = seq_along(ids)) {
  comp <- graph_scc(ids, edges)
  ncomp <- max(c(0L, comp))
  cf <- comp[match(edges$from, ids)]
  ct <- comp[match(edges$to, ids)]
  keep <- !is.na(cf) & !is.na(ct) & cf != ct
  cedges <- unique(data.frame(from = cf[keep], to = ct[keep]))
  crank <- vapply(seq_len(ncomp), \(k) min(rank[comp == k]), numeric(1))
  indeg <- tabulate(cedges$to, nbins = ncomp)
  done <- logical(ncomp)
  order <- integer()
  while (length(order) < ncomp) {
    avail <- which(!done & indeg == 0)
    k <- avail[which.min(crank[avail])]
    done[[k]] <- TRUE
    order <- c(order, k)
    for (t in cedges$to[cedges$from == k]) {
      indeg[[t]] <- indeg[[t]] - 1L
    }
  }
  list(comp = comp, order = order)
}
