function(path) {
  if (!file.exists(file.path(path, "_targets.R"))) {
    return(NULL)
  }
  if (!has_package("targets") || !has_package("callr")) {
    return(empty_pipeline("Install targets to see the pipeline."))
  }
  res <- callr::r(pipeline_read_child, wd = path)
  if (!is.null(res$error)) {
    return(empty_pipeline(res$error))
  }
  pipe <- empty_pipeline()
  v <- res$vertices
  keep <- v$type %in% c("function", "stem", "pattern")
  types <- stats::setNames(v$type[keep], v$name[keep])
  e <- res$edges[res$edges$from %in% names(types), , drop = FALSE]
  e <- e[e$to %in% names(types), , drop = FALSE]
  pipe$edges <- data.frame(
    from = e$from,
    to = e$to,
    from_type = unname(types[e$from])
  )
  is_target <- v$type %in% c("stem", "pattern")
  m <- res$manifest
  pipe$targets <- data.frame(
    name = v$name[is_target],
    type = v$type[is_target],
    command = m$command[match(v$name[is_target], m$name)]
  )
  pipe$groups <- res$groups
  pipe
}
