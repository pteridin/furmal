function(fns) {
  first <- fns[!duplicated(fns$name), , drop = FALSE]
  first_key <- stats::setNames(fn_key(first), first$name)
  keys <- fn_key(fns)
  rows <- lapply(seq_len(nrow(fns)), function(i) {
    used <- code_calls(fns$code[[i]], first$name)
    if (length(used) == 0) {
      return(NULL)
    }
    data.frame(from = unname(first_key[used]), to = keys[[i]])
  })
  edges <- do.call(rbind, c(list(empty_edges()), rows))
  edges <- edges[edges$from != edges$to, , drop = FALSE]
  edges <- edges[!duplicated(edges), , drop = FALSE]
  rownames(edges) <- NULL
  edges
}
