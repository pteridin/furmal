test_that("furmal() writes 1.yaml, archive and badge; rerun writes nothing", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  expect_snapshot(furmal(p, implementer = "Claude"))
  expect_true(all(file.exists(file.path(
    p,
    ".furmal",
    c("1.yaml", "badge.svg")
  ))))
  expect_length(list.files(file.path(p, ".furmal", "code")), 1)
  expect_snapshot(furmal(p))
  expect_equal(snapshot_numbers(p), 1L)
})

test_that("furmal() returns the state invisibly", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  expect_invisible(out <- suppressMessages(furmal(p, implementer = "Claude")))
  expect_equal(out$name, "f")
  expect_equal(out$implementer, "Claude")
})

test_that("a code change writes a new snapshot", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  suppressMessages(furmal(p, implementer = "Claude"))
  writeLines("f <- function() 2", file.path(p, "R/a.R"))
  suppressMessages(furmal(p, implementer = "Claude"))
  expect_equal(snapshot_numbers(p), 1:2)
  expect_length(list.files(file.path(p, ".furmal", "code")), 2)
})

test_that("an empty R/ folder gives a snapshot with zero functions", {
  p <- local_project(list())
  suppressMessages(furmal(p))
  expect_equal(snapshot_read(p, 1)$summary$functions, 0L)
})

test_that("furmal() validates its arguments", {
  expect_snapshot(furmal(path = 1), error = TRUE)
  expect_snapshot(furmal(withr::local_tempdir(), implementer = 2), error = TRUE)
})
