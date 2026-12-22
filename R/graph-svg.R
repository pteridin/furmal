# Drawing the pipeline view: the graph as SVG, its legend, and the panel
# shown for a target.

#' The graph as SVG
#'
#' @param graph A graph laid out by `graph_layout()`.
#' @param selected Id of the selected node, or `NULL`. It and everything up-
#'   and downstream of it stay in focus; the rest is dimmed.
#' @param tips Tooltip HTML by node id, or `NULL`.
#' @returns SVG as a string. Nodes are `<g class='fm-node'>` with `data-id`
#'   (and `data-key` for functions, `data-tip` when there is a tip); edges
#'   are `<path class='fm-edge'>` with `data-from` and `data-to`.
#' @noRd
graph_svg <- function(graph, selected = NULL, tips = NULL) {
  d <- graph_dims
  nodes <- graph$nodes
  edges <- graph$edges
  focus <- NULL
  if (!is.null(selected) && selected %in% nodes$id) {
    focus <- c(
      selected,
      upstream(selected, edges),
      upstream(selected, edges, TRUE),
      graph$data$from[graph$data$to == selected],
      graph$data$to[graph$data$from == selected]
    )
  }
  n_calls <- nrow(edges)
  edges <- rbind(edges, graph$data[c("from", "to")])
  idx_from <- match(edges$from, nodes$id)
  idx_to <- match(edges$to, nodes$id)
  ok <- !is.na(idx_from) & !is.na(idx_to)
  edge_svg <- vapply(
    which(ok),
    function(k) {
      a <- idx_from[[k]]
      b <- idx_to[[k]]
      x1 <- nodes$x[[a]] + d$node_w
      y1 <- nodes$y[[a]] + d$node_h / 2
      x2 <- nodes$x[[b]]
      y2 <- nodes$y[[b]] + d$node_h / 2
      bend <- max(20, abs(x2 - x1) / 2)
      cls <- c(
        "fm-edge",
        if (k > n_calls) "fm-edge-data",
        if (!nodes$status[[a]] %in% c("validated", "none")) "fm-edge-todo",
        if (
          !is.null(focus) &&
            !(edges$from[[k]] %in% focus && edges$to[[k]] %in% focus)
        ) {
          "fm-dim"
        }
      )
      sprintf(
        "<path class='%s' data-from='%s' data-to='%s' d='M%g %g C%g %g %g %g %g %g'/>",
        paste(cls, collapse = " "),
        html_escape(edges$from[[k]]),
        html_escape(edges$to[[k]]),
        x1,
        y1,
        x1 + bend,
        y1,
        x2 - bend,
        y2,
        x2,
        y2
      )
    },
    character(1)
  )
  node_svg <- vapply(
    seq_len(nrow(nodes)),
    function(i) graph_node_svg(nodes[i, , drop = FALSE], focus, selected, tips),
    character(1)
  )
  paste0(
    sprintf(
      "<svg class='fm-graph' xmlns='http://www.w3.org/2000/svg' viewBox='0 0 %g %g' width='%g' height='%g' role='img' aria-label='Pipeline graph'>",
      graph$width,
      graph$height,
      graph$width,
      graph$height
    ),
    "<g class='fm-viewport'>",
    "<g class='fm-edges'>",
    paste(edge_svg, collapse = ""),
    "</g><g class='fm-nodes'>",
    paste(node_svg, collapse = ""),
    "</g></g></svg>"
  )
}

#' One node of the graph as SVG
#'
#' @param node One row of `graph$nodes`, laid out.
#' @param focus Ids in focus, or `NULL` for all.
#' @param selected Id of the selected node, or `NULL`.
#' @param tips Tooltip HTML by node id, or `NULL`.
#' @returns SVG as a string.
#' @noRd
graph_node_svg <- function(node, focus, selected, tips) {
  d <- graph_dims
  id <- node$id
  cls <- c(
    "fm-node",
    paste0("fm-kind-", node$kind),
    paste0("fm-st-", node$status),
    if (!is.null(focus) && !id %in% focus) "fm-dim",
    if (identical(id, selected)) "fm-sel"
  )
  tip <- if (!is.null(tips) && id %in% names(tips)) tips[[id]]
  attrs <- paste0(
    sprintf(" data-id='%s'", html_escape(id)),
    if (!is.na(node$key)) sprintf(" data-key='%s'", html_escape(node$key)),
    if (!is.null(tip)) sprintf(" data-tip='%s'", html_escape(tip))
  )
  x <- node$x
  y <- node$y
  stack <- if (node$kind == "group") {
    sprintf(
      "<rect class='fm-node-stack' x='%g' y='%g' width='%g' height='%g' rx='8'/>",
      x + 4,
      y - 4,
      d$node_w,
      d$node_h
    )
  } else {
    ""
  }
  marker <- if (node$kind %in% c("function", "unrecorded")) {
    "<tspan class='fm-node-fn'>\u0192 </tspan>"
  } else {
    ""
  }
  paste0(
    sprintf("<g class='%s'%s>", paste(cls, collapse = " "), attrs),
    stack,
    sprintf(
      "<rect class='fm-node-box' x='%g' y='%g' width='%g' height='%g' rx='8'/>",
      x,
      y,
      d$node_w,
      d$node_h
    ),
    sprintf(
      "<circle class='fm-node-dot' cx='%g' cy='%g' r='5'/>",
      x + 14,
      y + d$node_h / 2
    ),
    sprintf(
      "<text class='fm-node-label' x='%g' y='%g'>%s%s</text>",
      x + 26,
      y + d$node_h / 2 + 4,
      marker,
      html_escape(truncate_text(node$label, 22))
    ),
    "</g>"
  )
}

#' Chain states in the order the legend lists them
#' @noRd
chain_states <- c(
  "validated",
  "waiting",
  "ready",
  "blocked",
  "rejected",
  "unrecorded"
)

#' Legend of the graph
#'
#' @param graph A graph, from `furmal_graph()`.
#' @returns HTML as a string: how many functions are in each chain state,
#'   how many targets are validated, and the graph's notice.
#' @noRd
graph_legend <- function(graph) {
  fn <- graph$nodes$status[graph$nodes$kind %in% c("function", "unrecorded")]
  counts <- table(factor(fn, levels = chain_states))
  parts <- vapply(
    names(counts)[counts > 0],
    function(st) {
      sprintf(
        "<span class='fm-lg fm-st-%s'><i></i>%d %s</span>",
        st,
        counts[[st]],
        st
      )
    },
    character(1)
  )
  if (!is.null(graph$targets)) {
    parts <- c(
      parts,
      sprintf(
        "<span class='fm-lg fm-lg-targets'>targets %d/%d validated</span>",
        graph$targets[["validated"]],
        graph$targets[["total"]]
      )
    )
  }
  if (!is.null(graph$data) && nrow(graph$data) > 0) {
    parts <- c(
      parts,
      "<span class='fm-lg fm-lg-data'>- - data passed through a target</span>"
    )
  }
  notice <- if (!is.null(graph$notice)) {
    sprintf("<div class='fm-notice'>%s</div>", html_escape(graph$notice))
  } else {
    ""
  }
  paste0(
    "<div class='fm-legend'>",
    paste(parts, collapse = " \u00b7 "),
    "</div>",
    notice
  )
}

#' What a target's lineage status means
#' @noRd
lineage_text <- c(
  validated = "Built only from validated code.",
  pending = "Depends on functions that are not validated yet.",
  rejected = "Depends on rejected code.",
  unrecorded = "Depends on code furmal does not record.",
  none = "Uses no recorded functions."
)

#' The panel shown for a target
#'
#' @param graph A graph, from `furmal_graph()`.
#' @param id Id of the target (`"tar:<name>"`).
#' @param pipeline The pipeline, from `pipeline_read()`.
#' @param targets Functions calls link to, from `call_targets()`, or `NULL`.
#' @returns HTML as a string: status, command, the functions it is built from
#'   and the targets that use it.
#' @noRd
target_panel_html <- function(graph, id, pipeline, targets = NULL) {
  nodes <- graph$nodes
  node <- nodes[nodes$id == id, , drop = FALSE]
  name <- sub("^tar:", "", id)
  command <- pipeline$targets$command[pipeline$targets$name == name]
  command <- if (length(command) == 1) command else ""
  lines <- split_lines(command)
  tokens <- highlight_tokens(command, targets)
  code <- vapply(
    seq_along(lines),
    \(i) highlight_line(lines[[i]], tokens[[i]], targets),
    character(1)
  )

  up <- upstream(id, graph$edges)
  fns <- nodes[
    nodes$id %in% up & nodes$kind %in% c("function", "unrecorded"),
    ,
    drop = FALSE
  ]
  built_from <- if (nrow(fns) == 0) {
    "<p class='fm-muted'>No recorded functions.</p>"
  } else {
    items <- vapply(
      seq_len(nrow(fns)),
      function(i) {
        f <- fns[i, , drop = FALSE]
        if (f$kind == "unrecorded") {
          return(sprintf(
            "<li><span class='fm-unrec'>%s</span> &mdash; not recorded by furmal: move it to <code>R/</code></li>",
            html_escape(f$label)
          ))
        }
        status <- switch(
          f$status,
          validated = "ok",
          rejected = "bad",
          "todo"
        )
        tip <- targets$tip[match(f$key, targets$key)]
        sprintf(
          "<li><span class='fm-call fm-call-%s' data-key='%s'%s>%s</span> &mdash; %s</li>",
          status,
          html_escape(f$key),
          if (length(tip) == 1 && !is.na(tip)) {
            sprintf(" data-tip='%s'", html_escape(tip))
          } else {
            ""
          },
          html_escape(f$label),
          f$status
        )
      },
      character(1)
    )
    paste0("<ul>", paste(items, collapse = ""), "</ul>")
  }

  down <- graph$edges$to[graph$edges$from == id]
  down <- nodes$label[nodes$id %in% down]
  used_by <- if (length(down) == 0) {
    "<p class='fm-muted'>No other target.</p>"
  } else {
    paste0(
      "<p>",
      paste(sprintf("<code>%s</code>", html_escape(down)), collapse = ", "),
      "</p>"
    )
  }
  group <- if (!is.na(node$group)) {
    sprintf(
      "<p class='fm-muted'>Part of <b>%s</b> (<code>tar_map()</code>).</p>",
      html_escape(sub("^grp:", "", node$group))
    )
  } else {
    ""
  }
  paste0(
    "<div class='fm-target'>",
    sprintf(
      "<h2><span class='fm-pill fm-st-%s'><i></i>%s</span> <span class='fm-target-kind'>target</span></h2>",
      node$status,
      html_escape(name)
    ),
    sprintf("<p>%s</p>", lineage_text[[node$status]]),
    group,
    sprintf(
      "<pre class='fm-code fm-target-cmd'>%s</pre>",
      paste(code, collapse = "\n")
    ),
    "<h3>Built from</h3>",
    built_from,
    "<h3>Used by</h3>",
    used_by,
    "</div>"
  )
}

#' Tooltips for the nodes of the graph
#'
#' @param graph A graph, from `furmal_graph()`.
#' @param targets Functions calls link to, from `call_targets()`: their tips
#'   are reused for functions.
#' @returns Tooltip HTML, named by node id.
#' @noRd
graph_tips <- function(graph, targets) {
  nodes <- graph$nodes
  tips <- vapply(
    seq_len(nrow(nodes)),
    function(i) {
      n <- nodes[i, , drop = FALSE]
      if (n$kind == "function") {
        j <- match(n$key, targets$key)
        if (!is.na(j)) {
          return(targets$tip[[j]])
        }
      }
      text <- switch(
        n$kind,
        unrecorded = "Not recorded by furmal: move it to <code>R/</code> to review it.",
        group = paste(
          "A <code>tar_map()</code> group. Click to show its targets.",
          lineage_text[n$status]
        ),
        "function" = chain_titles[n$status],
        lineage_text[n$status]
      )
      if (is.na(text)) {
        text <- n$status
      }
      sprintf("<b>%s</b><br>%s", html_escape(n$label), text)
    },
    character(1)
  )
  stats::setNames(tips, nodes$id)
}
