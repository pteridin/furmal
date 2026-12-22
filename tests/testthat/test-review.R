local_review_project <- function(env = parent.frame()) {
  p <- local_project(
    list("R/a.R" = c("f <- function() 1", "g <- function(x) x")),
    env = env
  )
  suppressMessages(furmal(p, implementer = "Claude"))
  p
}

test_that("diff_html shows both sides and escapes code", {
  html <- diff_html("function() 1", "function() '<b>'", first_line = 10)
  expect_match(html, "fm-change")
  expect_match(html, "&#39;&lt;b&gt;&#39;", fixed = TRUE)
  expect_match(html, "'open_line', 10", fixed = TRUE)
})

test_that("diff_html highlights code and links calls", {
  targets <- data.frame(
    name = "g",
    key = "R/a.R g",
    status = "todo",
    tip = "tip"
  )
  html <- diff_html("function() g(1)", "function() g(2)", targets = targets)
  expect_match(html, "<span class='fm-t-kw'>function</span>", fixed = TRUE)
  expect_match(html, "fm-call fm-call-todo", fixed = TRUE)
  expect_match(
    html,
    "<span class='fm-t-num fm-add-word'>2</span>",
    fixed = TRUE
  )
  expect_match(
    html,
    "<span class='fm-t-num fm-del-word'>1</span>",
    fixed = TRUE
  )
})

test_that("diff_html shows a single column for new functions", {
  html <- diff_html(NA_character_, "function() 1")
  expect_match(html, "fm-single", fixed = TRUE)
  expect_no_match(html, "fm-old", fixed = TRUE)
})

test_that("the wizard approves, skips and goes back", {
  skip_if_not_installed("shiny")
  p <- local_review_project()
  withr::local_options(furmal.open_file = function(file, line) NULL)
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = FALSE, show = "todo")
    expect_equal(current()$name, "f")
    session$setInputs(next_fn = 1)
    expect_equal(current()$name, "g")
    session$setInputs(prev = 1)
    expect_equal(current()$name, "f")
    session$setInputs(approve = 1)
    expect_equal(current()$name, "g")
    expect_equal(nrow(queue()), 1)
  })
  s <- snapshot_read(p, max(snapshot_numbers(p)))$functions
  expect_equal(s$verified, c(TRUE, FALSE))
  expect_equal(s$verified_by, c("Tobias", NA))
})

test_that("the wizard refuses to approve code that changed on disk", {
  skip_if_not_installed("shiny")
  p <- local_review_project()
  withr::local_options(furmal.open_file = function(file, line) NULL)
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = FALSE, show = "todo")
    expect_equal(current()$name, "f")
    writeLines(
      c("f <- function() 2", "g <- function(x) x"),
      file.path(p, "R/a.R")
    )
    session$setInputs(approve = 1)
    expect_equal(current()$code, "function() 2")
  })
  expect_equal(snapshot_numbers(p), 1L)
})

test_that("rejecting saves feedback and moves on", {
  skip_if_not_installed("shiny")
  p <- local_review_project()
  withr::local_options(furmal.open_file = function(file, line) NULL)
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = FALSE, show = "todo")
    session$setInputs(reject = 1)
    session$setInputs(reject_note = "Needs a test.", reject_save = 1)
    expect_equal(current()$name, "g")
  })
  fb <- feedback_read(p)
  expect_equal(fb$name, "f")
  expect_equal(fb$note, "Needs a test.")
  expect_equal(snapshot_numbers(p), 1L)
})

test_that("keyboard shortcuts and follow mode open the IDE", {
  skip_if_not_installed("shiny")
  p <- local_review_project()
  opened <- character()
  withr::local_options(furmal.open_file = function(file, line) {
    opened <<- c(opened, paste0(basename(file), ":", line))
  })
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = TRUE, show = "todo")
    session$setInputs(key = list(key = "n"))
    session$setInputs(key = list(key = "o"))
    session$setInputs(open_line = 2)
  })
  expect_equal(opened, c("a.R:1", "a.R:2", "a.R:2", "a.R:2"))
})

test_that("the wizard shows all functions by default and filters", {
  skip_if_not_installed("shiny")
  p <- local_review_project()
  suppressMessages(furmal_approve("f", by = "Tobias", path = p))
  withr::local_options(furmal.open_file = function(file, line) NULL)
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = FALSE)
    expect_equal(queue()$name, c("f", "g"))
    session$setInputs(show = "todo")
    expect_equal(queue()$name, "g")
    session$setInputs(show = "verified")
    expect_equal(queue()$name, "f")
    session$setInputs(show = "all", search = "G")
    expect_equal(queue()$name, "g")
    expect_equal(current()$name, "g")
  })
})

test_that("approving in the full list moves to the next unverified one", {
  skip_if_not_installed("shiny")
  p <- local_project(list(
    "R/a.R" = c("f <- function() 1", "g <- function() 2", "h <- function() 3")
  ))
  suppressMessages(furmal(p, implementer = "Claude"))
  suppressMessages(furmal_approve("g", by = "Tobias", path = p))
  withr::local_options(furmal.open_file = function(file, line) NULL)
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = FALSE)
    expect_equal(current()$name, "f")
    session$setInputs(approve = 1)
    expect_equal(current()$name, "h")
    expect_equal(nrow(queue()), 3)
  })
})

test_that("clicking a call jumps to the function and back", {
  skip_if_not_installed("shiny")
  p <- local_project(list(
    "R/a.R" = c("f <- function() g()", "g <- function() 1")
  ))
  suppressMessages(furmal(p, implementer = "Claude"))
  withr::local_options(furmal.open_file = function(file, line) NULL)
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = FALSE, show = "all", search = "f")
    expect_equal(current()$name, "f")
    expect_match(
      output$detail$html,
      "data-key=&#39;R/a.R g&#39;|data-key='R/a.R g'"
    )
    session$setInputs(goto = "R/a.R g")
    expect_equal(current()$name, "g")
    expect_equal(queue()$name, c("g", "f"))
    expect_match(output$detail$html, "Back to f()", fixed = TRUE)
    session$setInputs(key = list(key = "b"))
    expect_equal(current()$name, "f")
    session$setInputs(goto = "R/a.R nope")
    expect_equal(current()$name, "f")
  })
})

test_that("the UI builds", {
  skip_if_not_installed("shiny")
  ui <- review_ui("/tmp/project", "Tobias")
  expect_match(as.character(ui), "Approve", fixed = TRUE)
})

test_that("the detail panel explains what is compared", {
  skip_if_not_installed("shiny")
  fn <- data.frame(
    name = "f",
    file = "R/a.R",
    line = 3L,
    hash = "abc",
    code = "function() 2",
    implementer = "Tobias",
    verified = FALSE,
    verified_by = NA_character_,
    verified_at = NA_character_
  )
  fb <- data.frame(
    name = "f",
    file = "R/a.R",
    hash = "abc",
    by = "Ada",
    at = "2026-12-20T10:00:00Z",
    note = "Handle NA."
  )
  approved <- list(
    hash = "old",
    code = "function() 1",
    snapshot = 2L,
    verified = TRUE,
    verified_by = "Ada",
    verified_at = "2026-12-19T10:00:00Z"
  )
  html <- as.character(review_detail(fn, approved, fb, by = "Tobias"))
  expect_match(html, "approved by Ada on 2026-12-19 (snapshot 2)", fixed = TRUE)
  expect_match(html, "You implemented this function", fixed = TRUE)
  expect_match(html, "Handle NA.", fixed = TRUE)
  expect_match(html, "this exact code", fixed = TRUE)

  unapproved <- approved
  unapproved$verified <- FALSE
  html <- as.character(review_detail(fn, unapproved, fb[0, ], by = "Ada"))
  expect_match(html, "never approved", fixed = TRUE)
  expect_no_match(html, "You implemented", fixed = TRUE)

  fn$verified <- TRUE
  fn$verified_by <- "Ada"
  fn$verified_at <- "2026-12-20T10:00:00Z"
  html <- as.character(review_detail(fn, NULL, fb[0, ], by = "Ada"))
  expect_match(html, "verified by Ada", fixed = TRUE)
  expect_match(html, "New function", fixed = TRUE)
})

test_that("furmal_review validates its arguments", {
  skip_if_not_installed("shiny")
  p <- local_project()
  expect_snapshot(furmal_review(p, by = ""), error = TRUE)
  expect_snapshot(
    furmal_review(p, by = "T", launch_browser = "yes"),
    error = TRUE
  )
})

test_that("the detail panel shows the roxygen docs", {
  skip_if_not_installed("shiny")
  p <- local_project(list(
    "R/a.R" = c("#' Say one", "#' @noRd", "f <- function() 1")
  ))
  suppressMessages(furmal(p, implementer = "Claude"))
  withr::local_options(furmal.open_file = function(file, line) NULL)
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = FALSE)
    expect_match(output$detail$html, "fm-doc-title'>Say one", fixed = TRUE)
  })
})

test_that("the wizard says when no function matches the search", {
  skip_if_not_installed("shiny")
  p <- local_review_project()
  withr::local_options(furmal.open_file = function(file, line) NULL)
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = FALSE, show = "all", search = "zzz")
    expect_null(current())
    expect_match(output$detail$html, "No function matches", fixed = TRUE)
    expect_match(output$queue$html, "No matches", fixed = TRUE)
  })
})

test_that("the wizard shows a done screen when nothing is left", {
  skip_if_not_installed("shiny")
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  suppressMessages(furmal(p, implementer = "Claude"))
  withr::local_options(furmal.open_file = function(file, line) NULL)
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = FALSE, show = "todo")
    session$setInputs(approve = 1)
    expect_null(current())
    expect_match(output$detail$html, "Nothing left to review", fixed = TRUE)
    expect_match(output$queue$html, "Nothing to review", fixed = TRUE)
    expect_match(output$progress$html, "1 / 1 verified", fixed = TRUE)
  })
})

test_that("furmal_review runs the app and opens the browser", {
  skip_if_not_installed("shiny")
  p <- local_review_project()
  opened <- NULL
  local_mocked_bindings(
    run_app = function(app, launch, port) launch("http://127.0.0.1:1"),
    open_external = function(url) opened <<- url
  )
  expect_snapshot(furmal_review(p, by = "Tobias"))
  expect_equal(opened, "http://127.0.0.1:1")
  opened <- NULL
  expect_snapshot(furmal_review(p, by = "Tobias", launch_browser = FALSE))
  expect_null(opened)
})

test_that("furmal_review needs shiny", {
  local_mocked_bindings(has_package = function(pkg) FALSE)
  expect_snapshot(furmal_review(withr::local_tempdir()), error = TRUE)
})

test_that("an unknown furmal.review_show starts with all functions", {
  withr::local_options(furmal.review_show = "nope")
  expect_equal(review_show_default(), "all")
})

test_that("keys approve, reject, go back and rescan", {
  skip_if_not_installed("shiny")
  p <- local_project(list(
    "R/a.R" = c("f <- function() 1", "g <- function() 2", "h <- function() 3")
  ))
  suppressMessages(furmal(p, implementer = "Claude"))
  withr::local_options(furmal.open_file = function(file, line) NULL)
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = FALSE)
    session$setInputs(key = list(key = "a"))
    expect_equal(current()$name, "g")
    session$setInputs(key = list(key = "ArrowLeft"))
    expect_equal(current()$name, "f")
    expect_equal(current()$verified, TRUE)
    session$setInputs(key = list(key = "ArrowRight"))
    session$setInputs(key = list(key = "r"))
    session$setInputs(reject_note = "", reject_save = 1)
    expect_equal(feedback_read(p)$note, "(no note)")
    writeLines(
      c(
        "f <- function() 1",
        "g <- function() 2",
        "h <- function() 3",
        "k <- function() 4"
      ),
      file.path(p, "R/a.R")
    )
    session$setInputs(key = list(key = "u"))
    expect_equal(nrow(queue()), 4)
  })
})

test_that("actions do nothing when no function is selected", {
  skip_if_not_installed("shiny")
  p <- local_review_project()
  withr::local_options(furmal.open_file = function(file, line) NULL)
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = FALSE, search = "zzz")
    session$setInputs(approve = 1, reject = 2, jump = 1, open = 1)
    expect_null(current())
  })
  expect_equal(snapshot_numbers(p), 1L)
})

test_that("an empty verified list says so", {
  skip_if_not_installed("shiny")
  p <- local_review_project()
  withr::local_options(furmal.open_file = function(file, line) NULL)
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = FALSE, show = "verified")
    expect_match(output$queue$html, "Nothing verified yet.", fixed = TRUE)
  })
})

test_that("feedback on an earlier version is labelled so", {
  skip_if_not_installed("shiny")
  fn <- data.frame(
    name = "f",
    file = "R/a.R",
    line = 1L,
    hash = "new",
    code = "function() 2",
    implementer = "Claude",
    verified = FALSE,
    verified_by = NA_character_,
    verified_at = NA_character_
  )
  fb <- data.frame(
    name = "f",
    file = "R/a.R",
    hash = "old",
    by = "Ada",
    at = "2026-12-20T10:00:00Z",
    note = "No."
  )
  html <- as.character(review_detail(fn, NULL, fb, by = "Tobias"))
  expect_match(html, "an earlier version", fixed = TRUE)
})

test_that("diff_html leaves deleted lines without a new line number", {
  html <- diff_html("function() {\n  1\n}", "function() {\n}")
  expect_match(
    html,
    "<tr class='fm-delete'><td class='fm-no'>2</td>",
    fixed = TRUE
  )
  expect_match(
    html,
    "<td class='fm-no'></td><td class='fm-code fm-new'></td>",
    fixed = TRUE
  )
})

test_that("review_app builds a Shiny app", {
  skip_if_not_installed("shiny")
  expect_s3_class(review_app(local_review_project(), "Tobias"), "shiny.appobj")
})

test_that("the wizard reviews called functions first", {
  skip_if_not_installed("shiny")
  p <- local_project(list(
    "R/a.R" = c(
      "f <- function(x) g(x)",
      "g <- function(x) h(x)",
      "h <- function(x) x",
      "k <- function() 1"
    )
  ))
  suppressMessages(furmal(p, implementer = "Claude"))
  withr::local_options(furmal.open_file = function(file, line) NULL)
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = FALSE)
    expect_equal(queue()$name, c("h", "g", "f", "k"))
    expect_equal(current()$name, "h")
    expect_match(output$queue$html, "fm-chain-ready", fixed = TRUE)
    session$setInputs(approve = 1)
    expect_equal(current()$name, "g")
  })
})

test_that("approving moves to the next ready function", {
  skip_if_not_installed("shiny")
  p <- local_project(list(
    "R/a.R" = c(
      "f <- function(x) g(x)",
      "g <- function(x) h(x)",
      "h <- function(x) x",
      "k <- function() 1"
    )
  ))
  suppressMessages(furmal(p, implementer = "Claude"))
  withr::local_options(furmal.open_file = function(file, line) NULL)
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = FALSE, goto = "R/a.R g")
    session$setInputs(approve = 1)
    # f is next in the queue, but still waits on h; k is ready.
    expect_equal(current()$name, "k")
  })
})

test_that("the detail panel says what a blocked function waits on", {
  skip_if_not_installed("shiny")
  p <- local_project(list(
    "R/a.R" = c("f <- function(x) g(x)", "g <- function(x) x")
  ))
  suppressMessages(furmal(p, implementer = "Claude"))
  withr::local_options(furmal.open_file = function(file, line) NULL)
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = FALSE, goto = "R/a.R f")
    expect_match(output$detail$html, "not validated yet", fixed = TRUE)
    expect_match(output$detail$html, "fm-chain-note", fixed = TRUE)
    session$setInputs(goto = "R/a.R g")
    expect_no_match(output$detail$html, "not validated yet", fixed = TRUE)
  })
})

test_that("approving a callee validates its waiting caller", {
  skip_if_not_installed("shiny")
  p <- local_project(list(
    "R/a.R" = c("f <- function(x) g(x)", "g <- function(x) x")
  ))
  suppressMessages(furmal(p, implementer = "Claude"))
  suppressMessages(furmal_approve("f", by = "Tobias", path = p))
  withr::local_options(furmal.open_file = function(file, line) NULL)
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = FALSE)
    expect_equal(chain()$chain[chain()$key == "R/a.R f"], "waiting")
    expect_equal(current()$name, "g")
    session$setInputs(approve = 1)
    expect_equal(chain()$chain[chain()$key == "R/a.R f"], "validated")
  })
})

pipeline_project <- function(env = parent.frame()) {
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
  suppressMessages(furmal(p, implementer = "Claude"))
  p
}

local_reader <- function(pipe, env = parent.frame()) {
  calls <- new.env()
  calls$n <- 0
  withr::local_options(
    furmal.pipeline_reader = function(path) {
      calls$n <- calls$n + 1
      pipe
    },
    furmal.open_file = function(file, line) NULL,
    .local_envir = env
  )
  calls
}

test_that("pipeline mode renders the graph and legend", {
  skip_if_not_installed("shiny")
  p <- pipeline_project()
  calls <- local_reader(fake_pipeline())
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = FALSE, mode = "list")
    expect_equal(calls$n, 0)
    session$setInputs(mode = "pipeline")
    html <- output$graph$html
    expect_match(html, "fm-graph", fixed = TRUE)
    expect_match(html, "targets 0/6 validated", fixed = TRUE)
    expect_match(html, "data-id='grp:model'", fixed = TRUE)
    expect_match(html, "fm-sel", fixed = TRUE)
    expect_equal(calls$n, 1)
    session$setInputs(mode = "list")
    session$setInputs(mode = "pipeline")
    expect_equal(calls$n, 1)
  })
})

test_that("the graph gives targets a tooltip", {
  skip_if_not_installed("shiny")
  p <- pipeline_project()
  local_reader(fake_pipeline())
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = FALSE, mode = "pipeline")
    expect_match(
      output$graph$html,
      "data-id='tar:raw' data-tip='&lt;b&gt;raw&lt;/b&gt;",
      fixed = TRUE
    )
  })
})

test_that("clicking a target shows its lineage and pauses approving", {
  skip_if_not_installed("shiny")
  p <- pipeline_project()
  local_reader(fake_pipeline())
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = FALSE, mode = "pipeline")
    session$setInputs(target = "tar:cleaned")
    expect_match(output$detail$html, "clean_data()", fixed = TRUE)
    expect_match(output$detail$html, "Built from", fixed = TRUE)
    session$setInputs(approve = 1)
    expect_false(any(build_state(p)$verified))
    session$setInputs(goto = "R/m.R helper")
    expect_match(output$detail$html, "helper()", fixed = TRUE)
    expect_no_match(output$detail$html, "Built from", fixed = TRUE)
  })
})

test_that("clicking a group unfolds and folds it", {
  skip_if_not_installed("shiny")
  p <- pipeline_project()
  local_reader(fake_pipeline())
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = FALSE, mode = "pipeline")
    session$setInputs(fold = "grp:model")
    expect_match(output$graph$html, "data-id='tar:model_lm'", fixed = TRUE)
    session$setInputs(target = "tar:model_lm")
    expect_match(output$detail$html, "Fold model", fixed = TRUE)
    session$setInputs(fold = "grp:model")
    expect_no_match(output$graph$html, "data-id='tar:model_lm'", fixed = TRUE)
  })
})

test_that("pipeline mode shows why the pipeline could not be read", {
  skip_if_not_installed("shiny")
  p <- pipeline_project()
  local_reader(empty_pipeline("boom"))
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = FALSE, mode = "pipeline")
    expect_match(output$graph$html, "boom", fixed = TRUE)
    expect_match(output$graph$html, "fn:R/m.R helper", fixed = TRUE)
  })
})

test_that("rescanning reads the pipeline again", {
  skip_if_not_installed("shiny")
  p <- pipeline_project()
  calls <- local_reader(fake_pipeline())
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = FALSE, mode = "list", rescan = 1)
    expect_equal(calls$n, 0)
    session$setInputs(mode = "pipeline")
    session$setInputs(key = list(key = "u"))
    expect_equal(calls$n, 2)
    session$setInputs(approve = 1)
    expect_equal(calls$n, 2)
  })
})

test_that("the UI has the pipeline toggle", {
  skip_if_not_installed("shiny")
  ui <- as.character(review_ui("/tmp/project", "Tobias"))
  expect_match(ui, "Pipeline", fixed = TRUE)
  expect_match(ui, "fm-graph-pane", fixed = TRUE)
})

test_that("the back link returns to the calling function", {
  skip_if_not_installed("shiny")
  p <- local_project(list(
    "R/a.R" = c("f <- function() g()", "g <- function() 1")
  ))
  suppressMessages(furmal(p, implementer = "Claude"))
  withr::local_options(furmal.open_file = function(file, line) NULL)
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = FALSE, goto = "R/a.R f")
    session$setInputs(goto = "R/a.R g")
    session$setInputs(back = 1)
    expect_equal(current()$name, "f")
  })
})

test_that("chain_note links functions it has no tooltip for", {
  chain <- data.frame(key = "R/a.R f", chain = "blocked")
  chain$waits_on <- list("R/a.R g")
  html <- as.character(chain_note(chain, NULL))
  expect_match(html, "data-key='R/a.R g'>g()</span>", fixed = TRUE)
  expect_match(html, "once it is.", fixed = TRUE)
  expect_null(chain_note(NULL, NULL))
})

test_that("chain_note names at most three functions that aren't validated", {
  chain <- data.frame(key = "R/a.R f", chain = "waiting")
  chain$waits_on <- list(paste("R/a.R", c("a", "b", "c", "d", "e")))
  html <- as.character(chain_note(chain, NULL))
  expect_match(html, "Calls ", fixed = TRUE)
  expect_match(html, "not validated yet", fixed = TRUE)
  expect_match(html, "+2 more", fixed = TRUE)
  expect_no_match(html, "d()", fixed = TRUE)
  expect_no_match(html, "unverified", fixed = TRUE)
})

test_that("data_note names the functions a function receives data from", {
  g <- furmal_graph(graph_fixture(), no_feedback(), fake_pipeline())
  note <- as.character(data_note("R/m.R fit_model", g$data, NULL))
  expect_match(note, "Receives data from")
  expect_match(note, "clean_data()", fixed = TRUE)
  expect_match(note, "cleaned", fixed = TRUE)
  expect_null(data_note("R/m.R helper", g$data, NULL))
})
