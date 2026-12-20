function(fns, edges, feedback) {
  keys <- fn_key(fns)
  own <- own_status(fns, feedback)
  topo <- graph_topo(keys, edges)
  comp <- topo$comp
  verified <- fns$verified
  up_comps <- function(k) {
    members <- keys[comp == k]
    from <- edges$from[edges$to %in% members]
    setdiff(unique(comp[match(from, keys)]), k)
  }
  comp_ok <- logical(length(topo$order))
  outside_ok <- logical(length(topo$order))
  for (k in topo$order) {
    outside_ok[[k]] <- all(comp_ok[up_comps(k)])
    comp_ok[[k]] <- outside_ok[[k]] && all(verified[comp == k])
  }
  chain <- vapply(
    seq_along(keys),
    function(i) {
      k <- comp[[i]]
      others_ok <- all(verified[comp == k & seq_along(keys) != i])
      if (own[[i]] == "bad") {
        "rejected"
      } else if (verified[[i]]) {
        if (comp_ok[[k]]) "validated" else "waiting"
      } else if (outside_ok[[k]] && others_ok) {
        "ready"
      } else {
        "blocked"
      }
    },
    character(1)
  )
  waits_on <- lapply(keys, function(key) {
    from <- unique(edges$from[edges$to == key])
    from[chain[match(from, keys)] != "validated"]
  })
  out <- data.frame(key = keys, chain = chain)
  out$waits_on <- waits_on
  out
}
