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
    session$setInputs(follow = FALSE, show_all = FALSE)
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
    session$setInputs(follow = FALSE, show_all = FALSE)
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
    session$setInputs(follow = FALSE, show_all = FALSE)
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
    session$setInputs(follow = TRUE, show_all = FALSE)
    session$setInputs(key = list(key = "n"))
    session$setInputs(key = list(key = "o"))
    session$setInputs(open_line = 2)
  })
  expect_equal(opened, c("a.R:1", "a.R:2", "a.R:2", "a.R:2"))
})

test_that("show_all lists verified functions too", {
  skip_if_not_installed("shiny")
  p <- local_review_project()
  suppressMessages(furmal_approve("f", by = "Tobias", path = p))
  withr::local_options(furmal.open_file = function(file, line) NULL)
  shiny::testServer(review_server(p, "Tobias"), {
    session$setInputs(follow = FALSE, show_all = FALSE)
    expect_equal(queue()$name, "g")
    session$setInputs(show_all = TRUE)
    expect_equal(queue()$name, c("f", "g"))
    expect_equal(current()$name, "g")
  })
})

test_that("the UI builds", {
  skip_if_not_installed("shiny")
  ui <- review_ui("/tmp/project", "Tobias")
  expect_match(as.character(ui), "Approve", fixed = TRUE)
})
