approve_all <- function(fns, by = "Tobias Heidler") {
  fns$verified <- rep(TRUE, nrow(fns))
  fns$verified_by <- rep(by, nrow(fns))
  fns$verified_at <- rep("2026-12-17T21:10:00Z", nrow(fns))
  fns
}

test_that("new hashes get the implementer argument and are unverified", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  s <- build_state(p, implementer = "Claude")
  expect_equal(s$implementer, "Claude")
  expect_equal(s$verified, FALSE)
  expect_equal(s$verified_by, NA_character_)
})

test_that("without git or argument the implementer is the current user", {
  withr::local_options(furmal.user = "Me")
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  expect_equal(build_state(p)$implementer, "Me")
})

test_that("approval is carried over by hash across rename and move", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  snapshot_write(p, approve_all(build_state(p, "Claude")), "x")
  unlink(file.path(p, "R/a.R"))
  writeLines("g <- function() 1", file.path(p, "R/b.R"))
  s <- build_state(p)
  expect_equal(s$name, "g")
  expect_equal(s$file, "R/b.R")
  expect_equal(s$verified, TRUE)
  expect_equal(s$verified_by, "Tobias Heidler")
  expect_equal(s$implementer, "Claude")
})

test_that("reverting code restores an approval from an older snapshot", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  snapshot_write(p, approve_all(build_state(p, "Claude")), "x")
  writeLines("f <- function() 2", file.path(p, "R/a.R"))
  snapshot_write(p, build_state(p, "Claude"), "x")
  expect_equal(snapshot_read(p, 2)$functions$verified, FALSE)
  writeLines("f <- function() 1", file.path(p, "R/a.R"))
  expect_equal(build_state(p)$verified, TRUE)
})

test_that("identical code under two names shares the approval", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  snapshot_write(p, approve_all(build_state(p, "Claude")), "x")
  writeLines(c("f <- function() 1", "g <- function() 1"), file.path(p, "R/a.R"))
  expect_equal(build_state(p)$verified, c(TRUE, TRUE))
})

test_that("hand edits to the latest snapshot are respected", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  snapshot_write(p, build_state(p, "Claude"), "x")
  file <- snapshot_path(p, 1)
  writeLines(
    sub("implementer: Claude", "implementer: Someone", readLines(file)),
    file
  )
  expect_equal(build_state(p, implementer = "Claude")$implementer, "Someone")
})
