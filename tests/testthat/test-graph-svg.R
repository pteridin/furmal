laid_out <- function(env = parent.frame()) {
  fns <- graph_fixture(env)
  graph_layout(furmal_graph(fns, no_feedback(), fake_pipeline()))
}

strip_tags <- function(x) gsub("<[^>]+>", "", x)

test_that("graph_svg draws nodes and edges", {
  fns <- chain_fixture(c(h = TRUE, g = FALSE, f = FALSE))
  g <- graph_layout(furmal_graph(fns, no_feedback()))
  expect_snapshot(cat(graph_svg(g)))
})

test_that("graph_svg draws targets, groups and unrecorded code", {
  svg <- graph_svg(laid_out())
  expect_match(svg, "fm-kind-group fm-st-pending", fixed = TRUE)
  expect_match(svg, "data-id='grp:model'", fixed = TRUE)
  expect_match(svg, "fm-kind-unrecorded fm-st-unrecorded", fixed = TRUE)
  expect_match(svg, "data-key='R/m.R fit_model'", fixed = TRUE)
  expect_match(svg, "model \u00d7 2", fixed = TRUE)
})

test_that("graph_svg escapes labels and tips", {
  g <- graph_layout(list(
    nodes = data.frame(
      id = "tar:a<b",
      kind = "target",
      label = "a<b",
      key = NA,
      status = "none"
    ),
    edges = empty_edges()
  ))
  svg <- graph_svg(g, tips = c("tar:a<b" = "<b>tip</b>"))
  expect_match(svg, ">a&lt;b<", fixed = TRUE)
  expect_match(svg, "data-tip='&lt;b&gt;tip&lt;/b&gt;'", fixed = TRUE)
})

test_that("graph_svg shortens long labels", {
  g <- graph_layout(list(
    nodes = data.frame(
      id = "tar:x",
      kind = "target",
      label = strrep("x", 40),
      key = NA,
      status = "none"
    ),
    edges = empty_edges()
  ))
  expect_match(graph_svg(g), "x\u2026<", fixed = TRUE)
})

test_that("graph_svg focuses on the selected node", {
  g <- laid_out()
  svg <- graph_svg(g, selected = "tar:cleaned")
  expect_match(svg, "data-id='tar:clean'[^>]*", perl = TRUE)
  nodes <- regmatches(svg, gregexpr("<g class='fm-node[^>]*>", svg))[[1]]
  dimmed <- grep("fm-dim", nodes, value = TRUE)
  expect_true(any(grepl("data-id='tar:clean'", dimmed)))
  expect_false(any(grepl("data-id='tar:cleaned'", dimmed)))
  expect_false(any(grepl("data-id='fn:R/m.R helper'", dimmed)))
  expect_false(any(grepl("data-id='tar:table'", dimmed)))
  expect_match(svg, "fm-sel", fixed = TRUE)
})

test_that("graph_svg marks edges from unvalidated nodes", {
  g <- laid_out()
  svg <- graph_svg(g)
  edges <- regmatches(svg, gregexpr("<path class='fm-edge[^>]*>", svg))[[1]]
  todo <- grep("fm-edge-todo", edges, value = TRUE)
  expect_true(any(grepl("data-from='fn:R/m.R fit_model'", todo)))
  expect_false(any(grepl("data-from='fn:R/m.R helper'", todo)))
})

test_that("graph_legend counts chain states and targets", {
  fns <- chain_fixture(c(h = TRUE, g = FALSE, f = FALSE))
  legend <- graph_legend(furmal_graph(fns, no_feedback()))
  expect_equal(
    strip_tags(legend),
    "1 validated \u00b7 1 ready \u00b7 1 blocked"
  )

  legend <- graph_legend(laid_out())
  expect_match(strip_tags(legend), "targets 1/6 validated", fixed = TRUE)
})

test_that("graph_legend shows the notice", {
  fns <- chain_fixture()
  g <- furmal_graph(fns, no_feedback(), empty_pipeline("boom <here>"))
  expect_match(graph_legend(g), "boom &lt;here&gt;", fixed = TRUE)
})

test_that("target_panel_html explains a target's lineage", {
  fns <- graph_fixture()
  g <- furmal_graph(fns, no_feedback(), fake_pipeline(), FALSE)
  links <- call_targets(fns, no_feedback())
  html <- target_panel_html(g, "tar:model_lm", fake_pipeline(), links)
  expect_match(html, "data-key='R/m.R fit_model'", fixed = TRUE)
  expect_match(html, "fit_model()", fixed = TRUE)
  expect_match(html, "not validated yet", fixed = TRUE)
  expect_match(html, "fm-t-str", fixed = TRUE)
  expect_match(html, "table", fixed = TRUE)
  expect_match(html, "Part of <b>model</b>", fixed = TRUE)
})

test_that("target_panel_html names unrecorded code", {
  g <- furmal_graph(graph_fixture(), no_feedback(), fake_pipeline(), FALSE)
  html <- target_panel_html(g, "tar:table", fake_pipeline())
  expect_match(html, "fudge()", fixed = TRUE)
  expect_match(html, "not recorded by furmal", fixed = TRUE)
})

test_that("target_panel_html handles a target without functions", {
  g <- furmal_graph(graph_fixture(), no_feedback(), fake_pipeline())
  html <- target_panel_html(g, "tar:raw", fake_pipeline())
  expect_match(html, "Uses no recorded functions.", fixed = TRUE)
  expect_match(html, "cleaned", fixed = TRUE)
})

test_that("graph_tips handles functions defined twice", {
  p <- local_project(list(
    "R/a.R" = c("h <- function(x) x", "f <- function(x) h(x)"),
    "R/b.R" = "h <- function(x) 2"
  ))
  fns <- suppressWarnings(fixture_state(p))
  g <- graph_layout(furmal_graph(fns, no_feedback()))
  tips <- graph_tips(g, call_targets(fns, no_feedback()))
  expect_length(tips, 3)
  expect_match(tips[["fn:R/b.R h"]], "h()", fixed = TRUE)
  expect_match(graph_svg(g, tips = tips), "data-id='fn:R/b.R h'", fixed = TRUE)
})

test_that("graph_tips falls back to the status for unknown states", {
  g <- list(
    nodes = data.frame(id = "tar:x", kind = "target", label = "x", key = NA),
    edges = empty_edges()
  )
  g$nodes$status <- "odd"
  expect_equal(graph_tips(g, NULL)[["tar:x"]], "<b>x</b><br>odd")
})

test_that("graph_svg draws data links dashed and keeps them in focus", {
  g <- graph_layout(furmal_graph(
    graph_fixture(),
    no_feedback(),
    fake_pipeline()
  ))
  svg <- graph_svg(g, "fn:R/m.R fit_model")
  expect_match(
    svg,
    "class='fm-edge fm-edge-data' data-from='fn:R/m.R clean_data'"
  )
  expect_no_match(svg, "class='fm-node [^']*fm-dim'[^>]*R/m.R clean_data'")
  expect_match(graph_legend(g), "data passed through a target")
})
