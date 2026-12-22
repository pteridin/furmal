test_that("review_queue filters by status", {
  fns <- data.frame(name = c("f", "g"), verified = c(TRUE, FALSE))
  expect_equal(review_queue(fns)$name, c("f", "g"))
  expect_equal(review_queue(fns, show = "todo")$name, "g")
  expect_equal(review_queue(fns, show = "verified")$name, "f")
})

test_that("review_queue searches names, ignoring case", {
  fns <- data.frame(
    name = c("read_data", "Write_data", "plot"),
    verified = c(TRUE, FALSE, FALSE)
  )
  expect_equal(
    review_queue(fns, search = "DATA")$name,
    c("read_data", "Write_data")
  )
  expect_equal(
    review_queue(fns, show = "todo", search = "_d")$name,
    "Write_data"
  )
  expect_equal(review_queue(fns, search = "  ")$name, fns$name)
  expect_equal(review_queue(fns, search = "(")$name, character())
})

test_that("previous_version prefers the last approved version", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  suppressMessages(furmal(p, implementer = "Claude"))
  suppressMessages(furmal_approve("f", by = "Tobias", path = p))
  writeLines("f <- function() 2", file.path(p, "R/a.R"))
  suppressMessages(furmal(p))
  writeLines("f <- function() 3", file.path(p, "R/a.R"))
  fn <- build_state(p)[1, ]
  prev <- previous_version(p, fn, snapshot_history(p))
  expect_equal(prev$code, "function() 1")
  expect_equal(prev$verified_by, "Tobias")
  expect_equal(prev$snapshot, 2L)
})

test_that("previous_version is NULL for new functions", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  suppressMessages(furmal(p, implementer = "Claude"))
  fn <- build_state(p)[1, ]
  expect_null(previous_version(p, fn, snapshot_history(p)))
})

test_that("feedback is appended and read back", {
  p <- local_project()
  expect_equal(nrow(feedback_read(p)), 0)
  feedback_write(p, "f", "R/a.R", "abc", "Tobias", "Handle NA input.")
  feedback_write(p, "g", "R/a.R", "def", "Tobias", "Typo: 'it''s'")
  fb <- feedback_read(p)
  expect_equal(fb$name, c("f", "g"))
  expect_equal(fb$note, c("Handle NA input.", "Typo: 'it''s'"))
  expect_match(fb$at[[1]], "Z$")
})

test_that("open_in_editor uses the furmal.open_file option", {
  seen <- NULL
  withr::local_options(furmal.open_file = function(file, line) {
    seen <<- list(file = file, line = line)
  })
  open_in_editor("/proj", "R/a.R", 7)
  expect_equal(seen, list(file = "/proj/R/a.R", line = 7))
})

test_that("open_in_editor uses rstudioapi inside RStudio", {
  skip_if_not_installed("rstudioapi")
  withr::local_options(furmal.open_file = NULL)
  seen <- NULL
  local_mocked_bindings(
    isAvailable = function(...) TRUE,
    navigateToFile = function(file, line, column) {
      seen <<- list(file = file, line = line)
    },
    .package = "rstudioapi"
  )
  open_in_editor("/proj", "R/a.R", 7)
  expect_equal(seen, list(file = "/proj/R/a.R", line = 7))
})

test_that("review_queue orders by the review order", {
  p <- local_project(list(
    "R/a.R" = c("f <- function() g()", "g <- function() 1")
  ))
  fns <- fixture_state(p)
  q <- review_queue(fns, "all", "", order = review_order(fns, call_edges(fns)))
  expect_equal(q$name, c("g", "f"))
  q <- review_queue(fns, "all", "f", order = c(2L, 1L))
  expect_equal(q$name, "f")
})
