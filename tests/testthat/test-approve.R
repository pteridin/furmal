test_that("furmal_approve() marks the current code verified", {
  withr::local_options(furmal.user = "Tobias Heidler")
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  suppressMessages(furmal(p, implementer = "Claude"))
  expect_snapshot(n <- furmal_approve("f", path = p))
  expect_equal(n, 2L)
  s <- snapshot_read(p, 2)$functions
  expect_equal(s$verified, TRUE)
  expect_equal(s$verified_by, "Tobias Heidler")
  expect_match(s$verified_at, "^\\d{4}-\\d\\d-\\d\\dT\\d\\d:\\d\\d:\\d\\dZ$")
})

test_that("approve uses current code even if furmal() was not re-run", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  suppressMessages(furmal(p, implementer = "Claude"))
  writeLines("f <- function() 2", file.path(p, "R/a.R"))
  suppressMessages(furmal_approve("f", by = "T", path = p))
  expect_equal(snapshot_read(p, 2)$functions$hash, find_functions(p)$hash)
  expect_equal(snapshot_read(p, 2)$functions$verified, TRUE)
})

test_that("approve can select all functions of one file", {
  p <- local_project(list(
    "R/a.R" = c("f <- function() 1", "g <- function() 2"),
    "R/b.R" = "h <- function() 3"
  ))
  suppressMessages(furmal(p, implementer = "Claude"))
  suppressMessages(furmal_approve(file = "R/a.R", by = "T", path = p))
  s <- snapshot_read(p, 2)$functions
  expect_equal(s$verified, c(TRUE, TRUE, FALSE))
})

test_that("approving already approved code writes nothing", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  suppressMessages(furmal(p, implementer = "Claude"))
  suppressMessages(furmal_approve("f", by = "T", path = p))
  expect_snapshot(n <- furmal_approve("f", by = "T", path = p))
  expect_equal(n, 2L)
})

test_that("approve errors on unknown and ambiguous names", {
  p <- local_project(list(
    "R/a.R" = "f <- function() 1",
    "R/b.R" = "f <- function() 2"
  ))
  suppressMessages(suppressWarnings(furmal(p, implementer = "Claude")))
  expect_snapshot(
    suppressWarnings(furmal_approve("nope", by = "T", path = p)),
    error = TRUE
  )
  expect_snapshot(
    suppressWarnings(furmal_approve("f", by = "T", path = p)),
    error = TRUE
  )
  expect_snapshot(furmal_approve(path = p), error = TRUE)
})

test_that("approve warns about self-approval", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  suppressMessages(furmal(p, implementer = "Claude"))
  expect_snapshot(furmal_approve("f", by = "Claude", path = p))
})

test_that("furmal_approve rejects bad fn and unknown files", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  suppressMessages(furmal(p, implementer = "Claude"))
  expect_snapshot(furmal_approve(1, by = "Tobias", path = p), error = TRUE)
  expect_snapshot(
    furmal_approve(file = "R/zz.R", by = "Tobias", path = p),
    error = TRUE
  )
})
