# The structure behind the pipeline view: which function calls which, what
# that means for validation ("chain status"), and in which order to review.

#' Keys of functions
#'
#' @param fns Functions table.
#' @returns A character vector `"file name"`, as used across the wizard.
#' @noRd
fn_key <- function(fns) {
  paste(fns$file, fns$name)
}

#' Recorded functions a piece of code calls or refers to
#'
#' Counts calls that are not `pkg::` calls, and bare symbols naming a
#' function (as in `lapply(x, helper)`), except formals of the code and
#' `x$name` / `x@name` lookups.
#'
#' @param code Code as a string.
#' @param names Names of the recorded functions.
#' @returns The names from `names` that `code` uses, unique, in order of
#'   first use.
#' @noRd
code_calls <- function(code, names) {
  pd <- terminal_tokens(code)
  if (is.null(pd)) {
    return(character())
  }
  prev <- c("", pd$token[-nrow(pd)])
  formals <- pd$text[pd$token == "SYMBOL_FORMALS"]
  call <- pd$token == "SYMBOL_FUNCTION_CALL" &
    !prev %in% c("NS_GET", "NS_GET_INT")
  ref <- pd$token == "SYMBOL" &
    !prev %in% c("NS_GET", "NS_GET_INT", "'$'", "'@'") &
    !pd$text %in% formals
  used <- pd$text[call | ref]
  unique(used[used %in% names])
}

#' Which recorded function calls which
#'
#' A name defined more than once refers to its first definition, as in
#' `call_targets()`.
#'
#' @param fns Functions table.
#' @returns A data.frame with columns `from` (key of the called function) and
#'   `to` (key of the caller), without self-calls or duplicates.
#' @noRd
call_edges <- function(fns) {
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

#' Outermost calls to recorded functions in an expression
#'
#' @param expr A parsed expression.
#' @param names Names of the recorded functions.
#' @returns A list of calls; calls inside them are not listed separately.
#' @noRd
outer_calls <- function(expr, names) {
  if (!is.call(expr)) {
    return(list())
  }
  if (is.name(expr[[1]]) && as.character(expr[[1]]) %in% names) {
    return(list(expr))
  }
  unlist(lapply(as.list(expr), outer_calls, names = names), recursive = FALSE)
}

#' All calls to recorded functions in an expression, with their arguments
#'
#' A magrittr pipe counts its left side as an argument. (R's own `|>` is
#' already rewritten by the parser.)
#'
#' @param expr A parsed expression.
#' @param names Names of the recorded functions.
#' @param piped Expression piped into `expr`, or `NULL`.
#' @returns A list of `list(fn = , args = )`.
#' @noRd
calls_with_args <- function(expr, names, piped = NULL) {
  if (!is.call(expr)) {
    return(list())
  }
  if (identical(expr[[1]], as.name("%>%"))) {
    return(c(
      calls_with_args(expr[[2]], names),
      calls_with_args(expr[[3]], names, piped = expr[[2]])
    ))
  }
  args <- c(as.list(expr)[-1], if (!is.null(piped)) list(piped))
  own <- if (is.name(expr[[1]]) && as.character(expr[[1]]) %in% names) {
    list(list(fn = as.character(expr[[1]]), args = args))
  }
  inner <- lapply(args, calls_with_args, names = names)
  c(own, unlist(inner, recursive = FALSE))
}

#' Variables an expression reads
#'
#' @param expr A parsed expression.
#' @returns A character vector of names, without function names and the
#'   element names of `x$name` and `x@name`.
#' @noRd
used_vars <- function(expr) {
  if (is.name(expr)) {
    return(as.character(expr))
  }
  if (!is.call(expr)) {
    return(character())
  }
  if (
    identical(expr[[1]], as.name("$")) || identical(expr[[1]], as.name("@"))
  ) {
    return(used_vars(expr[[2]]))
  }
  unlist(lapply(as.list(expr)[-1], used_vars)) %||% character()
}

#' Data passed between functions through targets
#'
#' A function receives data from another when a target command passes it a
#' target built by that other function. A target whose command calls no
#' recorded function passes on the data of the targets it uses.
#'
#' @param fns Functions table.
#' @param pipeline A pipeline, from `pipeline_read()`, or `NULL`.
#' @returns A data.frame with columns `from` (node id of the function building
#'   the data), `to` (node id of the function receiving it) and `via` (the
#'   target passed), without self-links, duplicates or pairs where `to`
#'   already calls `from`.
#' @noRd
data_edges <- function(fns, pipeline) {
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

#' Prefix strings, keeping empty input empty
#'
#' @param prefix A string.
#' @param x A character vector.
#' @returns `paste0(prefix, x)`, or `character()` when `x` is empty.
#' @noRd
prefix_ids <- function(prefix, x) {
  if (length(x) == 0) character() else paste0(prefix, x)
}

#' An empty edge table
#'
#' @returns A data.frame with character columns `from` and `to`.
#' @noRd
empty_edges <- function() {
  data.frame(from = character(), to = character())
}

#' Own review status of functions
#'
#' @param fns Functions table.
#' @param feedback Review feedback, from `feedback_read()`.
#' @returns `"ok"` (verified), `"bad"` (rejected: feedback on this exact
#'   code) or `"todo"`, per row.
#' @noRd
own_status <- function(fns, feedback) {
  ifelse(
    fns$verified,
    "ok",
    ifelse(fns$hash %in% feedback$hash, "bad", "todo")
  )
}

#' Strongly connected components of a graph
#'
#' Tarjan's algorithm; nodes calling each other (directly or through others)
#' share a component.
#'
#' @param ids Node ids.
#' @param edges Edges with columns `from` and `to`; edges to unknown ids are
#'   ignored.
#' @returns An integer vector: the component of each id.
#' @noRd
graph_scc <- function(ids, edges) {
  n <- length(ids)
  from <- match(edges$from, ids)
  to <- match(edges$to, ids)
  ok <- !is.na(from) & !is.na(to)
  succ <- split(to[ok], factor(from[ok], levels = seq_len(n)))
  index <- rep(NA_integer_, n)
  low <- integer(n)
  on_stack <- logical(n)
  stack <- integer()
  comp <- rep(NA_integer_, n)
  counter <- 0L
  ncomp <- 0L

  visit <- function(v) {
    counter <<- counter + 1L
    index[[v]] <<- counter
    low[[v]] <<- counter
    stack <<- c(stack, v)
    on_stack[[v]] <<- TRUE
    for (w in succ[[v]]) {
      if (is.na(index[[w]])) {
        visit(w)
        low[[v]] <<- min(low[[v]], low[[w]])
      } else if (on_stack[[w]]) {
        low[[v]] <<- min(low[[v]], index[[w]])
      }
    }
    if (low[[v]] == index[[v]]) {
      ncomp <<- ncomp + 1L
      repeat {
        w <- stack[[length(stack)]]
        stack <<- stack[-length(stack)]
        on_stack[[w]] <<- FALSE
        comp[[w]] <<- ncomp
        if (w == v) break
      }
    }
  }
  for (v in seq_len(n)) {
    if (is.na(index[[v]])) visit(v)
  }
  comp
}

#' Topological order of the components of a graph
#'
#' Upstream (`from`) before downstream (`to`); among the components that are
#' ready, the one with the lowest `rank` comes first.
#'
#' @param ids Node ids.
#' @param edges Edges with columns `from` and `to`.
#' @param rank A number per id; lower comes first when there is a choice.
#' @returns A list with `comp` (component per id, from `graph_scc()`) and
#'   `order` (component numbers, upstream first).
#' @noRd
graph_topo <- function(ids, edges, rank = seq_along(ids)) {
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

#' Chain status of functions
#'
#' A function is `"validated"` once it and everything it calls, directly or
#' through other functions, are verified. Functions calling each other are
#' validated together, and are ready for review together.
#'
#' @param fns Functions table.
#' @param edges Call edges, from `call_edges()`.
#' @param feedback Review feedback, from `feedback_read()`.
#' @returns A data.frame with `key`, `chain` (`"validated"`, `"waiting"`
#'   (verified, but something it calls is not validated), `"ready"`
#'   (unverified, everything it calls validated), `"blocked"` or
#'   `"rejected"`) and `waits_on` (a list: keys of the functions it calls
#'   directly that are not validated).
#' @noRd
chain_status <- function(fns, edges, feedback) {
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
      if (own[[i]] == "bad") {
        "rejected"
      } else if (verified[[i]]) {
        if (comp_ok[[k]]) "validated" else "waiting"
      } else if (outside_ok[[k]]) {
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

#' The order to review functions in
#'
#' Called functions come before their callers; otherwise file and line order
#' is kept. Functions calling each other stay together.
#'
#' @param fns Functions table.
#' @param edges Call edges, from `call_edges()`.
#' @returns A permutation of `seq_len(nrow(fns))`.
#' @noRd
review_order <- function(fns, edges) {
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

#' An empty pipeline, as from `pipeline_read()`
#'
#' @param error An error message, or `NULL`.
#' @returns A list with zero-row `targets`, `edges` and `groups`, and `error`.
#' @noRd
empty_pipeline <- function(error = NULL) {
  list(
    targets = data.frame(
      name = character(),
      type = character(),
      command = character()
    ),
    edges = data.frame(
      from = character(),
      to = character(),
      from_type = character()
    ),
    groups = data.frame(group = character(), name = character()),
    error = error
  )
}

#' Read the structure of a targets pipeline
#'
#' Reads the pipeline script (`_targets.R`, or the one set in
#' `_targets.yaml`) in a separate R process: [targets::tar_network()],
#' [targets::tar_manifest()], and the target list the script returns, for
#' the groups [tarchetypes::tar_map()] creates. Nothing is built, and no
#' `_targets/` store is created.
#'
#' @param path Path to the project root.
#' @returns `NULL` without a pipeline script. Otherwise a list with
#'   - `targets`: `name`, `type` (`"stem"` or `"pattern"`), `command`;
#'   - `edges`: `from`, `to`, `from_type` (`"function"`, `"stem"` or
#'     `"pattern"`), for edges between functions and targets;
#'   - `groups`: `group`, `name`, one row per target of a named list of
#'     targets (as from `tar_map()`);
#'   - `error`: `NULL`, or why the pipeline could not be read (including
#'     when the R process reading it died).
#' @noRd
pipeline_read <- function(path) {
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

#' Read a targets pipeline (runs in a separate R process)
#'
#' Must not use furmal's own functions: it runs in a fresh R session, with
#' the project root as the working directory.
#'
#' @param script Path of the pipeline script, relative to the project root.
#' @returns A list with `vertices`, `edges`, `manifest` and `groups` as
#'   data.frames, or with `error`, a message. Groups with the same name (two
#'   `tar_map()` calls reusing a target name) get a suffix: `f1 (2)`.
#' @noRd
pipeline_read_child <- function(script = "_targets.R") {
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

#' The graph behind the pipeline view
#'
#' Recorded functions, and with a pipeline its targets and the functions it
#' uses that furmal does not record (`"unrecorded"`, e.g. defined in
#' `_targets.R`). Targets get a lineage status from all the functions they
#' depend on, directly or through other functions and targets.
#'
#' @param fns Functions table.
#' @param feedback Review feedback, from `feedback_read()`.
#' @param pipeline A pipeline, from `pipeline_read()`, or `NULL`.
#' @param folded Which groups (from `tar_map()`) to show as one node: `TRUE`
#'   (all), `FALSE` (none) or a character vector of group names.
#' @returns A list with
#'   - `nodes`: `id` (`"fn:<key>"`, `"tar:<name>"`, `"grp:<name>"` or
#'     `"unrec:<name>"`), `kind` (`"function"`, `"target"`, `"group"` or
#'     `"unrecorded"`), `label`, `key` (functions only), `group` (group id of
#'     targets in a group), `status` (chain status for functions, see
#'     `chain_status()`; for targets and groups `"validated"`, `"pending"`,
#'     `"rejected"`, `"unrecorded"` or `"none"` when no function is
#'     upstream) and `waits_on` (a list of keys, functions only);
#'   - `edges`: `from`, `to` (node ids; data flows from `from` to `to`);
#'   - `data`: links between functions passing data through a target, from
#'     `data_edges()`; they don't count towards any status;
#'   - `notice`: why the pipeline could not be read, or `NULL`;
#'   - `targets`: `c(validated = , total = )` counts of targets (groups
#'     unfolded), or `NULL` without targets.
#' @noRd
furmal_graph <- function(fns, feedback, pipeline = NULL, folded = TRUE) {
  cedges <- call_edges(fns)
  chain <- chain_status(fns, cedges, feedback)
  keys <- fn_key(fns)
  nodes <- data.frame(
    id = prefix_ids("fn:", keys),
    kind = rep("function", length(keys)),
    label = sprintf("%s()", fns$name),
    key = keys,
    group = NA_character_,
    status = chain$chain
  )
  nodes$waits_on <- chain$waits_on
  edges <- data.frame(
    from = prefix_ids("fn:", cedges$from),
    to = prefix_ids("fn:", cedges$to)
  )
  notice <- pipeline$error
  counts <- NULL
  if (!is.null(pipeline) && nrow(pipeline$targets) > 0) {
    pg <- pipeline_graph(fns, pipeline)
    nodes <- rbind(nodes, pg$nodes)
    edges <- rbind(edges, pg$edges)
    edges <- edges[!duplicated(edges), , drop = FALSE]
    nodes$status <- unrecorded_upstream(nodes, edges)
    nodes$status <- lineage_status(nodes, edges)
    tg <- nodes$status[nodes$kind == "target"]
    counts <- c(validated = sum(tg == "validated"), total = length(tg))
    nodes <- fold_groups(nodes, edges, pipeline$groups, folded)
    edges <- nodes$edges
    nodes <- nodes$nodes
  }
  rownames(nodes) <- NULL
  rownames(edges) <- NULL
  list(
    nodes = nodes,
    edges = edges,
    data = data_edges(fns, pipeline),
    notice = notice,
    targets = counts
  )
}

#' Target and unrecorded-function nodes of a pipeline
#'
#' @param fns Functions table.
#' @param pipeline A pipeline, from `pipeline_read()`.
#' @returns A list with `nodes` (as in `furmal_graph()`, status `NA` for
#'   targets) and `edges` (node ids).
#' @noRd
pipeline_graph <- function(fns, pipeline) {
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

#' Chain status of functions that rest on unrecorded code
#'
#' A recorded function that calls code furmal does not record (e.g. a
#' helper defined in `_targets.R`), directly or through other functions,
#' cannot be validated: `"validated"` becomes `"waiting"` and `"ready"`
#' becomes `"blocked"`.
#'
#' @param nodes,edges Nodes and edges, as in `furmal_graph()`.
#' @returns `nodes$status`, adjusted for functions.
#' @noRd
unrecorded_upstream <- function(nodes, edges) {
  status <- nodes$status
  unrec <- nodes$id[nodes$kind == "unrecorded"]
  if (length(unrec) == 0) {
    return(status)
  }
  for (i in which(nodes$kind == "function")) {
    if (any(upstream(nodes$id[[i]], edges) %in% unrec)) {
      status[[i]] <- switch(
        status[[i]],
        validated = "waiting",
        ready = "blocked",
        status[[i]]
      )
    }
  }
  status
}

#' Lineage status of the targets in a graph
#'
#' @param nodes,edges Nodes and edges, as in `furmal_graph()`.
#' @returns `nodes$status`, filled in for targets.
#' @noRd
lineage_status <- function(nodes, edges) {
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

#' All nodes upstream of a node
#'
#' @param id A node id.
#' @param edges Edges with columns `from` and `to`.
#' @param down Follow edges downstream instead.
#' @returns The ids of all nodes `id` depends on (or that depend on it), not
#'   including `id` unless it is on a cycle.
#' @noRd
upstream <- function(id, edges, down = FALSE) {
  if (down) {
    edges <- data.frame(from = edges$to, to = edges$from)
  }
  seen <- character()
  todo <- id
  while (length(todo) > 0) {
    nxt <- setdiff(edges$from[edges$to %in% todo], seen)
    seen <- c(seen, nxt)
    todo <- nxt
  }
  seen
}

#' Show groups of targets as one node
#'
#' @param nodes,edges Nodes and edges, as in `furmal_graph()`.
#' @param groups Groups, from `pipeline_read()`.
#' @param folded Which groups to fold, as in `furmal_graph()`.
#' @returns A list with `nodes` and `edges`.
#' @noRd
fold_groups <- function(nodes, edges, groups, folded) {
  names <- unique(groups$group)
  if (isTRUE(folded)) {
    folded <- names
  } else if (isFALSE(folded)) {
    folded <- character()
  }
  worst <- c("rejected", "unrecorded", "pending", "none", "validated")
  for (g in intersect(names, folded)) {
    gid <- paste0("grp:", g)
    members <- nodes$id[nodes$group %in% gid]
    if (length(members) == 0) {
      next
    }
    st <- nodes$status[nodes$id %in% members]
    grp <- data.frame(
      id = gid,
      kind = "group",
      label = sprintf("%s \u00d7 %d", g, length(members)),
      key = NA_character_,
      group = NA_character_,
      status = worst[min(match(st, worst))]
    )
    grp$waits_on <- list(character())
    nodes <- rbind(nodes[!nodes$id %in% members, , drop = FALSE], grp)
    edges$from[edges$from %in% members] <- gid
    edges$to[edges$to %in% members] <- gid
    edges <- edges[edges$from != edges$to, , drop = FALSE]
    edges <- edges[!duplicated(edges), , drop = FALSE]
  }
  list(nodes = nodes, edges = edges)
}

#' Sizes used to lay out and draw the graph, in pixels
#' @noRd
graph_dims <- list(col_w = 250, row_h = 46, pad = 24, node_w = 180, node_h = 32)

#' Lay out a graph left to right
#'
#' Columns ("layers") follow the data flow: a node's layer is the longest
#' path to it from a node with nothing upstream, then nodes move right to
#' just before their first use; nodes on a cycle share a layer. Within a layer, nodes start in review order and are then moved
#' towards their neighbours (barycenter sweeps) to reduce crossing edges.
#'
#' @param graph A graph with `nodes` (column `id`) and `edges`.
#' @param sweeps Number of sweeps, alternating downstream and upstream.
#' @returns `graph`, with `nodes$layer`, `nodes$row` (both from 0),
#'   `nodes$x`, `nodes$y` (top left corner of the node box) and the size
#'   `width`, `height`.
#' @noRd
graph_layout <- function(graph, sweeps = 4L) {
  d <- graph_dims
  nodes <- graph$nodes
  ids <- nodes$id
  topo <- graph_topo(ids, graph$edges)
  comp <- topo$comp
  from <- comp[match(graph$edges$from, ids)]
  to <- comp[match(graph$edges$to, ids)]
  ok <- !is.na(from) & !is.na(to) & from != to
  clayer <- integer(length(topo$order))
  for (k in topo$order) {
    up <- from[ok & to == k]
    clayer[[k]] <- if (length(up) > 0) max(clayer[up]) + 1L else 0L
  }
  # Then move nodes right, next to their first use, so that sources (raw
  # data, helpers used late) don't stretch edges across the whole graph.
  for (k in rev(topo$order)) {
    down <- to[ok & from == k]
    if (length(down) > 0) {
      clayer[[k]] <- min(clayer[down]) - 1L
    }
  }
  layer <- clayer[comp]
  start <- integer(length(ids))
  start[unlist(lapply(topo$order, \(k) which(comp == k)))] <- seq_along(ids)

  e_from <- match(graph$edges$from, ids)
  e_to <- match(graph$edges$to, ids)
  ke <- !is.na(e_from) & !is.na(e_to)
  e_from <- e_from[ke]
  e_to <- e_to[ke]
  pos <- as.numeric(start)
  # Rows within each layer by `pos`; ties keep the order of `tie`.
  rank_rows <- function(pos, tie = pos) {
    row <- integer(length(ids))
    for (l in unique(layer)) {
      i <- which(layer == l)
      row[i[order(pos[i], tie[i])]] <- seq_along(i) - 1L
    }
    row
  }
  row <- rank_rows(start)
  for (s in seq_len(sweeps)) {
    down <- s %% 2 == 1
    nb_self <- if (down) e_to else e_from
    nb_other <- if (down) e_from else e_to
    bary <- vapply(
      seq_along(ids),
      function(i) {
        o <- nb_other[nb_self == i]
        o <- o[if (down) layer[o] < layer[[i]] else layer[o] > layer[[i]]]
        if (length(o) == 0) row[[i]] else mean(row[o])
      },
      numeric(1)
    )
    row <- rank_rows(bary, row)
  }
  nodes$layer <- layer
  nodes$row <- row
  nodes$x <- d$pad + layer * d$col_w
  nodes$y <- d$pad + row * d$row_h
  graph$nodes <- nodes
  graph$width <- 2 * d$pad + max(c(0L, layer)) * d$col_w + d$node_w
  graph$height <- 2 * d$pad + max(c(0L, row)) * d$row_h + d$node_h
  graph
}
