test_that("use_furmal sets up config, build-ignore and first snapshot", {
  p <- local_project(list(
    "R/a.R" = "f <- function() 1",
    "DESCRIPTION" = "Package: x"
  ))
  writeLines("^LICENSE\\.md$", file.path(p, ".Rbuildignore"))
  expect_snapshot(use_furmal(p, ci_level = "strict"), transform = scrub_path(p))
  expect_equal(read_config(p)$ci_level, "strict")
  expect_contains(readLines(file.path(p, ".Rbuildignore")), "^\\.furmal$")
  expect_equal(snapshot_numbers(p), 1L)
  suppressMessages(use_furmal(p))
  expect_equal(
    sum(readLines(file.path(p, ".Rbuildignore")) == "^\\.furmal$"),
    1
  )
  expect_equal(read_config(p)$ci_level, "strict")
})

test_that("use_furmal leaves projects without DESCRIPTION alone", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  suppressMessages(use_furmal(p))
  expect_false(file.exists(file.path(p, ".Rbuildignore")))
})

test_that("use_furmal validates ci_level", {
  expect_snapshot(
    use_furmal(withr::local_tempdir(), ci_level = "x"),
    error = TRUE
  )
})

test_that("use_furmal keeps .furmal files LF in git", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  writeLines("*.png binary", file.path(p, ".gitattributes"))
  suppressMessages(use_furmal(p))
  suppressMessages(use_furmal(p))
  expect_equal(
    readLines(file.path(p, ".gitattributes")),
    c("*.png binary", ".furmal/** text eol=lf")
  )
})
