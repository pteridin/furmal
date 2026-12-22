function(fns, pipeline) {
  first <- fns[!duplicated(fns$name), , drop = FALSE]
  fn_id <- stats::setNames(paste0("fn:", fn_key(first)), first$name)
  tg <- pipeline$targets
  e <- pipeline$edges
  is_fn <- e$from_type == "function"
  unrec <- unique(e$from[is_fn & !e$from %in% names(fn_id)])
  id_of <- function(name, is_function) {
    ifelse(
      is_function,
      ifelse(
        name %in% names(fn_id),
        fn_id[name],
        paste0("unrec:", name)
      ),
      paste0("tar:", name)
    )
  }
  to_fn <- !e$to %in% tg$name
  ids <- data.frame(
    from = unname(id_of(e$from, is_fn)),
    to = unname(id_of(e$to, to_fn))
  )
  # targets' function -> function edges only count from unrecorded code;
  # among recorded functions furmal's own call edges are used.
  ids <- ids[!(is_fn & to_fn & startsWith(ids$from, "fn:")), , drop = FALSE]
  ids <- ids[!startsWith(ids$to, "unrec:") | startsWith(ids$from, "unrec:"), ]
  cmd <- lapply(seq_len(nrow(tg)), function(i) {
    used <- code_calls(tg$command[[i]] %||% "", first$name)
    if (length(used) == 0) {
      return(NULL)
    }
    data.frame(from = unname(fn_id[used]), to = paste0("tar:", tg$name[[i]]))
  })
  edges <- do.call(rbind, c(list(ids), cmd))
  nodes <- data.frame(
    id = c(prefix_ids("tar:", tg$name), prefix_ids("unrec:", unrec)),
    kind = rep(c("target", "unrecorded"), c(nrow(tg), length(unrec))),
    label = c(tg$name, sprintf("%s()", unrec)),
    key = NA_character_,
    group = NA_character_,
    status = rep(c(NA, "unrecorded"), c(nrow(tg), length(unrec)))
  )
  nodes$waits_on <- rep(list(character()), nrow(nodes))
  idx <- match(paste0("tar:", pipeline$groups$name), nodes$id)
  nodes$group[idx[!is.na(idx)]] <- paste0(
    "grp:",
    pipeline$groups$group[!is.na(idx)]
  )
  list(nodes = nodes, edges = edges)
}
