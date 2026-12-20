test_that("prune keeps the newest snapshots and their code", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  suppressMessages(furmal(p, implementer = "C"))
  for (i in 2:4) {
    writeLines(paste0("f <- function() ", i), file.path(p, "R/a.R"))
    suppressMessages(furmal(p, implementer = "C"))
  }
  expect_snapshot(deleted <- furmal_prune(keep = 2, path = p))
  expect_equal(deleted, 1:2)
  expect_equal(snapshot_numbers(p), 3:4)
  expect_length(list.files(file.path(p, ".furmal", "code")), 2)
  writeLines("f <- function() 5", file.path(p, "R/a.R"))
  suppressMessages(furmal(p, implementer = "C"))
  expect_equal(max(snapshot_numbers(p)), 5L)
})

test_that("prune with nothing to delete says so", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  suppressMessages(furmal(p, implementer = "C"))
  expect_snapshot(deleted <- furmal_prune(keep = 2, path = p))
  expect_equal(deleted, integer(0))
})

test_that("prune validates keep", {
  expect_snapshot(
    furmal_prune(keep = 0, path = withr::local_tempdir()),
    error = TRUE
  )
  expect_snapshot(
    furmal_prune(keep = 1.5, path = withr::local_tempdir()),
    error = TRUE
  )
})
