test_that("snapshots are numbered from 1 and round-trip", {
  p <- local_project(list(
    "R/a.R" = "`%+%` <- function(a, b) paste(a, \"it's\")"
  ))
  fns <- fixture_state(p)
  expect_equal(snapshot_numbers(p), integer(0))
  expect_equal(snapshot_write(p, fns, created_by = "Tobias Heidler"), 1L)
  s <- snapshot_read(p, 1)
  expect_equal(s$hash_version, 1L)
  expect_equal(s$functions$name, "%+%")
  expect_equal(s$functions$hash, fns$hash)
  expect_equal(s$functions$verified, FALSE)
  expect_equal(s$functions$verified_by, NA_character_)
  expect_equal(s$summary$functions, 1L)
})

test_that("numbering continues after older snapshots are deleted", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  fns <- fixture_state(p)
  for (i in 1:3) {
    snapshot_write(p, fns, created_by = "x")
  }
  unlink(file.path(furmal_dir(p), c("1.yaml", "2.yaml")))
  expect_equal(snapshot_write(p, fns, created_by = "x"), 4L)
})

test_that("YAML layout matches the spec", {
  p <- local_project(list(
    "R/a.R" = c("f <- function() 1", "g <- function() 2")
  ))
  fns <- fixture_state(p)
  fns$verified[1] <- TRUE
  fns$verified_by[1] <- "Tobias Heidler"
  fns$verified_at[1] <- "2026-12-17T21:10:00Z"
  snapshot_write(
    p,
    fns,
    created_by = "Tobias Heidler",
    now = as.POSIXct("2026-12-17 21:04:00", tz = "UTC")
  )
  expect_snapshot(
    cat(readLines(file.path(furmal_dir(p), "1.yaml")), sep = "\n"),
    transform = \(x) sub("furmal_version: .*", "furmal_version: <v>", x)
  )
})

test_that("an empty functions table round-trips", {
  p <- local_project(list())
  snapshot_write(p, fixture_state(p), created_by = "x")
  s <- snapshot_read(p, 1)
  expect_equal(nrow(s$functions), 0)
  expect_equal(s$summary$functions, 0L)
})

test_that("a config file alone does not count as a snapshot", {
  p <- local_project(list())
  dir.create(furmal_dir(p))
  writeLines("ci_level: report", file.path(furmal_dir(p), "config.yaml"))
  expect_equal(snapshot_numbers(p), integer(0))
})

test_that("code archive files are written once", {
  p <- local_project(list())
  archive_write(p, "abc", "function() 1")
  archive_write(p, "abc", "function() 2")
  expect_equal(archive_read(p, "abc"), "function() 1")
  expect_equal(archive_read(p, "missing"), NA_character_)
})

test_that("same_functions compares the recorded fields", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  fns <- fixture_state(p)
  snapshot_write(p, fns, created_by = "x")
  s <- snapshot_read(p, 1)
  expect_identical(same_functions(fns, s), TRUE)
  fns$verified <- TRUE
  expect_identical(same_functions(fns, s), FALSE)
  expect_identical(same_functions(fns[0, ], s), FALSE)
})

test_that("snapshot_read fails for a missing snapshot", {
  p <- local_project()
  expect_snapshot(snapshot_read(p, 3), error = TRUE, transform = scrub_path(p))
})
