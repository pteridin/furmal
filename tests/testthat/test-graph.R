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
