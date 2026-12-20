function(script = "_targets.R") {
  # nocov start: runs in a callr subprocess, where covr can't see it.
  groups_of <- function(x) {
    out <- list()
    for (i in seq_along(x)) {
      el <- x[[i]]
      nm <- names(x)[i]
      if (!is.list(el) || inherits(el, "tar_target")) {
        next
      }
      is_tar <- vapply(el, \(t) inherits(t, "tar_target"), logical(1))
      if (length(el) > 0 && all(is_tar) && !is.null(nm) && nzchar(nm)) {
        members <- vapply(el, \(t) t$settings$name, character(1))
        out <- c(out, list(data.frame(group = nm, name = unname(members))))
      } else {
        out <- c(out, groups_of(el))
      }
    }
    out
  }
  tryCatch(
    {
      net <- targets::tar_network(
        targets_only = FALSE,
        outdated = FALSE,
        reporter = "silent",
        callr_function = NULL,
        script = script
      )
      manifest <- targets::tar_manifest(
        fields = c("name", "command"),
        callr_function = NULL,
        script = script
      )
      value <- source(script, local = new.env())$value
      found <- groups_of(if (is.list(value)) value else list())
      seen <- character()
      for (i in seq_along(found)) {
        g <- found[[i]]$group[[1]]
        n <- sum(seen == g)
        seen <- c(seen, g)
        if (n > 0) {
          found[[i]]$group <- sprintf("%s (%d)", g, n + 1)
        }
      }
      groups <- do.call(
        rbind,
        c(list(data.frame(group = character(), name = character())), found)
      )
      list(
        vertices = as.data.frame(net$vertices),
        edges = as.data.frame(net$edges),
        manifest = as.data.frame(manifest),
        groups = groups
      )
    },
    error = function(e) list(error = conditionMessage(e))
  )
  # nocov end
}
