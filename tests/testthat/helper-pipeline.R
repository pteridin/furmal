# Copies the example targets pipeline into a temporary folder and returns
# its path.
local_pipeline <- function(env = parent.frame()) {
  src <- system.file("examples", "pipeline", package = "furmal")
  path <- withr::local_tempdir(.local_envir = env)
  path <- normalizePath(path, winslash = "/")
  file.copy(list.files(src, full.names = TRUE), path, recursive = TRUE)
  path
}

skip_if_no_pipeline_tools <- function() {
  skip_if_not_installed("targets")
  skip_if_not_installed("tarchetypes")
  skip_if_not_installed("callr")
}

# Fixtures for the graph tests: a chain h <- g <- f, a small package with a
# fake pipeline, and lookups into a graph.
chain_fixture <- function(
  verified = c(h = FALSE, g = FALSE, f = FALSE),
  env = parent.frame()
) {
  p <- local_project(
    list(
      "R/a.R" = c(
        "h <- function(x) x + 1",
        "g <- function(x) h(x)",
        "f <- function(x) g(x)"
      )
    ),
    env = env
  )
  fns <- fixture_state(p)
  fns$verified <- unname(verified[fns$name])
  fns
}

no_feedback <- function() data.frame(hash = character())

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
