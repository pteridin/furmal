function(path) {
  config <- file.path(path, "_targets.yaml")
  if (!file.exists(file.path(path, "_targets.R")) && !file.exists(config)) {
    return(NULL)
  }
  if (!has_package("targets") || !has_package("callr")) {
    return(empty_pipeline("Install targets to see the pipeline."))
  }
  script <- "_targets.R"
  if (file.exists(config)) {
    script <- targets::tar_config_get("script", config = config)
  }
  if (!file.exists(file.path(path, script))) {
    return(NULL)
  }
  res <- tryCatch(
    callr::r(pipeline_read_child, args = list(script = script), wd = path),
    error = function(e) list(error = conditionMessage(e))
  )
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
