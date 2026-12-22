function(fns, pipeline) {
  none <- data.frame(from = character(), to = character(), via = character())
  tg <- pipeline$targets
  if (is.null(tg) || nrow(tg) == 0) {
    return(none)
  }
  first <- fns[!duplicated(fns$name), , drop = FALSE]
  fn_id <- stats::setNames(prefix_ids("fn:", fn_key(first)), first$name)
  exprs <- stats::setNames(
    lapply(tg$command, function(command) {
      tryCatch(str2lang(command), error = \(e) NULL)
    }),
    tg$name
  )

  producers <- function(target, seen = character()) {
    calls <- outer_calls(exprs[[target]], first$name)
    if (length(calls) > 0) {
      return(unique(vapply(calls, \(x) as.character(x[[1]]), character(1))))
    }
    seen <- c(seen, target)
    inputs <- setdiff(intersect(used_vars(exprs[[target]]), tg$name), seen)
    unique(unlist(lapply(inputs, producers, seen = seen)))
  }

  rows <- list(none)
  for (target in tg$name) {
    for (call in calls_with_args(exprs[[target]], first$name)) {
      vars <- unlist(lapply(call$args, used_vars))
      for (via in intersect(vars, tg$name)) {
        from <- producers(via)
        if (length(from) > 0) {
          rows <- c(
            rows,
            list(data.frame(
              from = unname(fn_id[from]),
              to = unname(fn_id[[call$fn]]),
              via = via
            ))
          )
        }
      }
    }
  }
  data <- unique(do.call(rbind, rows))
  calls <- call_edges(fns)
  called <- paste(prefix_ids("fn:", calls$from), prefix_ids("fn:", calls$to))
  keep <- data$from != data$to & !paste(data$from, data$to) %in% called
  data <- data[keep, , drop = FALSE]
  rownames(data) <- NULL
  data
}
