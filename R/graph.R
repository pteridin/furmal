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
#' validated together.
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
#' Reads `_targets.R` in a separate R process: [targets::tar_network()],
#' [targets::tar_manifest()], and the target list the script returns, for
#' the groups [tarchetypes::tar_map()] creates. Nothing is built, and no
#' `_targets/` store is created.
#'
#' @param path Path to the project root.
#' @returns `NULL` without a `_targets.R`. Otherwise a list with
#'   - `targets`: `name`, `type` (`"stem"` or `"pattern"`), `command`;
#'   - `edges`: `from`, `to`, `from_type` (`"function"`, `"stem"` or
#'     `"pattern"`), for edges between functions and targets;
#'   - `groups`: `group`, `name`, one row per target of a named list of
#'     targets (as from `tar_map()`);
#'   - `error`: `NULL`, or why the pipeline could not be read.
#' @noRd
pipeline_read <- function(path) {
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

#' Read a targets pipeline (runs in a separate R process)
#'
#' Must not use furmal's own functions: it runs in a fresh R session, with
#' the project root as the working directory.
#'
#' @returns A list with `vertices`, `edges`, `manifest` and `groups` as
#'   data.frames, or with `error`, a message.
#' @noRd
pipeline_read_child <- function() {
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
        callr_function = NULL
      )
      manifest <- targets::tar_manifest(
        fields = c("name", "command"),
        callr_function = NULL
      )
      value <- source("_targets.R", local = new.env())$value
      groups <- do.call(
        rbind,
        c(
          list(data.frame(group = character(), name = character())),
          groups_of(if (is.list(value)) value else list())
        )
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
