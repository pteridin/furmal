test_that("report level summarises and never fails", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  expect_snapshot(furmal_check(p, level = "report"))
  expect_false(dir.exists(file.path(p, ".furmal")))
})

test_that("strict fails on unverified functions", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  expect_snapshot(furmal_check(p, level = "strict"), error = TRUE)
})

test_that("four-eyes fails on self-approval, strict passes", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  suppressMessages(furmal(p, implementer = "Claude"))
  suppressMessages(suppressWarnings(furmal_approve(
    "f",
    by = "Claude",
    path = p
  )))
  expect_invisible(suppressMessages(furmal_check(p, level = "strict")))
  expect_snapshot(furmal_check(p, level = "four-eyes"), error = TRUE)
})

test_that("four-eyes passes when someone else approved", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  suppressMessages(furmal(p, implementer = "Claude"))
  suppressMessages(furmal_approve("f", by = "Tobias", path = p))
  expect_snapshot(furmal_check(p, level = "four-eyes"))
})

test_that("level defaults to config.yaml and is validated", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  expect_equal(read_config(p)$ci_level, "report")
  dir.create(file.path(p, ".furmal"))
  writeLines("ci_level: strict", file.path(p, ".furmal", "config.yaml"))
  expect_equal(read_config(p)$ci_level, "strict")
  expect_snapshot(furmal_check(p), error = TRUE)
  expect_snapshot(furmal_check(p, level = "lenient"), error = TRUE)
})
