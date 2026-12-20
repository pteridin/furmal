chain_fixture <- function(verified = c(h = FALSE, g = FALSE, f = FALSE)) {
  p <- local_project(
    list(
      "R/a.R" = c(
        "h <- function(x) x + 1",
        "g <- function(x) h(x)",
        "f <- function(x) g(x)"
      )
    ),
    env = parent.frame()
  )
  fns <- fixture_state(p)
  fns$verified <- unname(verified[fns$name])
  fns
}

no_feedback <- function() data.frame(hash = character())

test_that("call_edges finds calls and function references", {
  p <- local_project(list(
    "R/a.R" = c(
      "h <- function(x) x + 1",
      "g <- function(x) h(x)",
      "f <- function(xs) lapply(xs, g)",
      "k <- function(h) h + base::max(1) + xs$g"
    )
  ))
  edges <- call_edges(fixture_state(p))
  expect_equal(edges$from, c("R/a.R h", "R/a.R g"))
  expect_equal(edges$to, c("R/a.R g", "R/a.R f"))
})

test_that("call_edges uses the first definition of a name", {
  p <- local_project(list(
    "R/a.R" = "h <- function() 1",
    "R/b.R" = c("h <- function() 2", "g <- function() h() + h()")
  ))
  # find_functions() warns about the duplicate name.
  edges <- call_edges(suppressWarnings(fixture_state(p)))
  expect_equal(edges$from, "R/a.R h")
  expect_equal(edges$to, "R/b.R g")
})

test_that("call_edges drops self-calls", {
  p <- local_project(list("R/a.R" = "f <- function(n) if (n) f(n - 1)"))
  expect_equal(nrow(call_edges(fixture_state(p))), 0)
})

test_that("own_status tells verified, unverified and rejected apart", {
  fns <- chain_fixture(c(h = TRUE, g = FALSE, f = FALSE))
  feedback <- data.frame(hash = fns$hash[fns$name == "f"])
  expect_equal(own_status(fns, feedback), c("ok", "todo", "bad"))
})

test_that("chain_status follows the chain", {
  fns <- chain_fixture(c(h = TRUE, g = TRUE, f = FALSE))
  chain <- chain_status(fns, call_edges(fns), no_feedback())
  expect_equal(chain$chain, c("validated", "validated", "ready"))

  fns <- chain_fixture(c(h = FALSE, g = TRUE, f = FALSE))
  chain <- chain_status(fns, call_edges(fns), no_feedback())
  expect_equal(chain$chain, c("ready", "waiting", "blocked"))
  expect_equal(chain$waits_on[[2]], "R/a.R h")
  expect_equal(chain$waits_on[[3]], "R/a.R g")
  expect_equal(chain$waits_on[[1]], character())
})

test_that("chain_status marks rejected functions", {
  fns <- chain_fixture()
  feedback <- data.frame(hash = fns$hash[fns$name == "h"])
  chain <- chain_status(fns, call_edges(fns), feedback)
  expect_equal(chain$chain, c("rejected", "blocked", "blocked"))
})

test_that("chain_status treats a cycle as one unit", {
  p <- local_project(list(
    "R/a.R" = c(
      "f <- function(n) if (n) g(n - 1)",
      "g <- function(n) f(n)"
    )
  ))
  fns <- fixture_state(p)
  fns$verified <- c(TRUE, FALSE)
  chain <- chain_status(fns, call_edges(fns), no_feedback())
  expect_equal(chain$chain, c("waiting", "ready"))

  fns$verified <- c(TRUE, TRUE)
  chain <- chain_status(fns, call_edges(fns), no_feedback())
  expect_equal(chain$chain, c("validated", "validated"))
})

test_that("graph_scc groups cycles", {
  edges <- data.frame(from = c("a", "b", "b"), to = c("b", "a", "c"))
  scc <- graph_scc(c("a", "b", "c", "d"), edges)
  expect_equal(scc[[1]], scc[[2]])
  expect_length(unique(scc), 3)
})

test_that("review_order puts callees first", {
  p <- local_project(list(
    "R/a.R" = c(
      "f <- function(x) g(x)",
      "x <- function() 1",
      "g <- function(x) h(x)",
      "h <- function(x) x"
    )
  ))
  fns <- fixture_state(p)
  ord <- review_order(fns, call_edges(fns))
  expect_equal(fns$name[ord], c("x", "h", "g", "f"))
})

test_that("review_order keeps file order without calls", {
  p <- local_project(list(
    "R/b.R" = "b <- function() 1",
    "R/a.R" = c("a2 <- function() 1", "a1 <- function() 1")
  ))
  fns <- fixture_state(p)
  ord <- review_order(fns, call_edges(fns))
  expect_equal(fns$name[ord], c("a2", "a1", "b"))
})

test_that("pipeline_read returns NULL without _targets.R", {
  expect_null(pipeline_read(local_project()))
})

test_that("pipeline_read reads targets, edges and tar_map groups", {
  skip_if_no_pipeline_tools()
  p <- local_pipeline()
  pipe <- pipeline_read(p)
  expect_null(pipe$error)
  expect_setequal(
    pipe$targets$name,
    c("raw", "cleaned", "model_lm", "model_glm", "table")
  )
  expect_equal(
    pipe$targets$command[pipe$targets$name == "cleaned"],
    "clean_data(raw)"
  )
  fit <- pipe$edges[pipe$edges$from == "fit_model", ]
  expect_setequal(fit$to, c("model_lm", "model_glm"))
  expect_equal(unique(fit$from_type), "function")
  expect_true("round_table" %in% pipe$edges$from[pipe$edges$to == "table"])
  expect_equal(pipe$groups$group, c("model", "model"))
  expect_setequal(pipe$groups$name, c("model_lm", "model_glm"))
  expect_false(dir.exists(file.path(p, "_targets")))
})

test_that("pipeline_read reports a broken script", {
  skip_if_no_pipeline_tools()
  p <- local_project(list("_targets.R" = 'stop("boom")'))
  pipe <- pipeline_read(p)
  expect_match(pipe$error, "boom")
  expect_equal(nrow(pipe$targets), 0)
  expect_equal(nrow(pipe$edges), 0)
  expect_equal(nrow(pipe$groups), 0)
})

test_that("pipeline_read says when targets is missing", {
  local_mocked_bindings(has_package = function(pkg) FALSE)
  p <- local_project(list("_targets.R" = "list()"))
  pipe <- pipeline_read(p)
  expect_equal(pipe$error, "Install targets to see the pipeline.")
  expect_equal(nrow(pipe$targets), 0)
})

graph_fixture <- function(env = parent.frame()) {
  p <- local_project(
    list(
      "R/m.R" = c(
        "helper <- function(x) x",
        "clean_data <- function(d) helper(d)",
        "fit_model <- function(d, method) d"
      )
    ),
    env = env
  )
  fns <- fixture_state(p)
  fns$verified <- c(TRUE, TRUE, FALSE)
  fns
}

fake_pipeline <- function() {
  pipe <- empty_pipeline()
  pipe$targets <- data.frame(
    name = c("raw", "cleaned", "model_lm", "model_glm", "table", "clean"),
    type = "stem",
    command = c(
      "1",
      "clean_data(raw)",
      'fit_model(cleaned, "lm")',
      'fit_model(cleaned, "glm")',
      "fudge(model_lm)",
      "2"
    )
  )
  pipe$edges <- data.frame(
    from = c("clean_data", "raw", "cleaned", "cleaned", "fudge", "model_lm"),
    to = c("cleaned", "cleaned", "model_lm", "model_glm", "table", "table"),
    from_type = c("function", "stem", "stem", "stem", "function", "stem")
  )
  pipe$groups <- data.frame(
    group = "model",
    name = c("model_lm", "model_glm")
  )
  pipe
}

node <- function(g, id) g$nodes[g$nodes$id == id, , drop = FALSE]
has_edge <- function(g, from, to) any(g$edges$from == from & g$edges$to == to)

test_that("furmal_graph without a pipeline has only functions", {
  fns <- graph_fixture()
  g <- furmal_graph(fns, no_feedback())
  expect_equal(unique(g$nodes$kind), "function")
  expect_equal(g$nodes$label, c("helper()", "clean_data()", "fit_model()"))
  expect_equal(g$nodes$status, c("validated", "validated", "ready"))
  expect_equal(g$edges$from, "fn:R/m.R helper")
  expect_equal(g$edges$to, "fn:R/m.R clean_data")
  expect_null(g$notice)
})

test_that("furmal_graph adds targets with lineage status", {
  g <- furmal_graph(graph_fixture(), no_feedback(), fake_pipeline(), FALSE)
  expect_equal(node(g, "tar:raw")$status, "none")
  expect_equal(node(g, "tar:cleaned")$status, "validated")
  expect_equal(node(g, "tar:model_lm")$status, "pending")
  expect_equal(node(g, "unrec:fudge")$kind, "unrecorded")
  expect_equal(node(g, "unrec:fudge")$status, "unrecorded")
  expect_equal(node(g, "unrec:fudge")$label, "fudge()")
  expect_equal(node(g, "tar:table")$status, "unrecorded")
  expect_true(has_edge(g, "fn:R/m.R clean_data", "tar:cleaned"))
  expect_true(has_edge(g, "tar:model_lm", "tar:table"))
})

test_that("furmal_graph marks targets built on rejected code", {
  fns <- graph_fixture()
  feedback <- data.frame(hash = fns$hash[fns$name == "fit_model"])
  g <- furmal_graph(fns, feedback, fake_pipeline(), FALSE)
  expect_equal(node(g, "tar:model_lm")$status, "rejected")
  expect_equal(node(g, "tar:table")$status, "rejected")
})

test_that("furmal_graph finds functions in target commands", {
  g <- furmal_graph(graph_fixture(), no_feedback(), fake_pipeline(), FALSE)
  expect_true(has_edge(g, "fn:R/m.R fit_model", "tar:model_lm"))
  expect_equal(sum(g$edges$to == "tar:cleaned"), 2)
})

test_that("furmal_graph folds tar_map groups", {
  g <- furmal_graph(graph_fixture(), no_feedback(), fake_pipeline())
  expect_false("tar:model_lm" %in% g$nodes$id)
  grp <- node(g, "grp:model")
  expect_equal(grp$kind, "group")
  expect_equal(grp$label, "model \u00d7 2")
  expect_equal(grp$status, "pending")
  expect_true(has_edge(g, "tar:cleaned", "grp:model"))
  expect_true(has_edge(g, "grp:model", "tar:table"))
  expect_true(has_edge(g, "fn:R/m.R fit_model", "grp:model"))
  expect_false(any(duplicated(g$edges)))

  g <- furmal_graph(graph_fixture(), no_feedback(), fake_pipeline(), FALSE)
  expect_equal(node(g, "tar:model_lm")$group, "grp:model")
  expect_false("grp:model" %in% g$nodes$id)

  g <- furmal_graph(graph_fixture(), no_feedback(), fake_pipeline(), "other")
  expect_true("tar:model_lm" %in% g$nodes$id)
})

test_that("furmal_graph keeps targets and functions with the same name apart", {
  g <- furmal_graph(graph_fixture(), no_feedback(), fake_pipeline())
  expect_true(all(c("tar:clean", "fn:R/m.R clean_data") %in% g$nodes$id))
  expect_false(any(duplicated(g$nodes$id)))
})

test_that("furmal_graph passes on the pipeline's error", {
  g <- furmal_graph(graph_fixture(), no_feedback(), empty_pipeline("boom"))
  expect_equal(g$notice, "boom")
  expect_equal(unique(g$nodes$kind), "function")
})

test_that("furmal_graph works on a real pipeline", {
  skip_if_no_pipeline_tools()
  p <- local_pipeline()
  fns <- fixture_state(p)
  g <- furmal_graph(fns, no_feedback(), pipeline_read(p))
  expect_equal(node(g, "grp:model")$label, "model \u00d7 2")
  expect_equal(node(g, "tar:cleaned")$status, "pending")
  expect_equal(node(g, "tar:table")$status, "unrecorded")
  expect_equal(node(g, "tar:raw")$status, "none")
  expect_true(has_edge(g, "fn:R/data.R drop_missing", "fn:R/data.R clean_data"))
  expect_true(has_edge(g, "fn:R/models.R fit_model", "grp:model"))
  expect_true(has_edge(g, "unrec:round_table", "tar:table"))
})

bare_graph <- function(ids, from = character(), to = character()) {
  nodes <- data.frame(
    id = ids,
    kind = rep("function", length(ids)),
    label = ids
  )
  list(nodes = nodes, edges = data.frame(from = from, to = to))
}

test_that("graph_layout layers upstream first", {
  g <- graph_layout(bare_graph(
    c("f", "g", "h", "t"),
    from = c("h", "g", "f"),
    to = c("g", "f", "t")
  ))
  expect_equal(g$nodes$layer, c(2L, 1L, 0L, 3L))
  expect_equal(g$nodes$x, 24 + g$nodes$layer * 210)
  expect_equal(g$width, 24 * 2 + 3 * 210 + 180)
  expect_equal(g$height, 24 * 2 + 32)
})

test_that("graph_layout handles cycles", {
  g <- graph_layout(bare_graph(
    c("f", "g", "h"),
    from = c("f", "g", "g"),
    to = c("g", "f", "h")
  ))
  expect_equal(g$nodes$layer, c(0L, 0L, 1L))
  expect_equal(sort(g$nodes$row[1:2]), c(0L, 1L))
})

test_that("graph_layout reduces crossings", {
  g <- graph_layout(bare_graph(
    c("a", "b", "c", "d"),
    from = c("a", "b"),
    to = c("d", "c")
  ))
  expect_lt(g$nodes$row[g$nodes$id == "d"], g$nodes$row[g$nodes$id == "c"])
  expect_equal(g$nodes$y[g$nodes$id == "d"], 24)
})

test_that("graph_layout is fast enough for big pipelines", {
  ids <- paste0("n", 1:200)
  withr::local_seed(1)
  from <- character()
  to <- character()
  for (i in 2:200) {
    k <- sample(seq_len(i - 1), min(2, i - 1))
    from <- c(from, ids[k])
    to <- c(to, rep(ids[[i]], length(k)))
  }
  time <- system.time(g <- graph_layout(bare_graph(ids, from, to)))
  expect_lt(time[["elapsed"]], 2)
  expect_false(any(duplicated(paste(g$nodes$layer, g$nodes$row))))
})

test_that("graph_layout handles an empty graph", {
  g <- graph_layout(bare_graph(character()))
  expect_equal(nrow(g$nodes), 0)
  expect_equal(g$width, 24 * 2 + 180)
})
