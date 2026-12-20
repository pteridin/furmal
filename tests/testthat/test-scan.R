test_that("finds <-, =, -> and backticked definitions", {
  p <- local_project(list(
    "R/a.R" = c(
      "f <- function(x) x + 1",
      "g = function(y) y",
      "(function(z) z) -> h",
      "`%+%` <- function(a, b) paste(a, b)",
      "k <- \\(x) x",
      "not_fun <- 1",
      "print('top-level call')"
    )
  ))
  fns <- find_functions(p)
  expect_equal(fns$name, c("f", "g", "h", "%+%", "k"))
  expect_equal(fns$file, rep("R/a.R", 5))
  expect_equal(fns$line, 1:5)
})

test_that("code is the function expression with comments", {
  p <- local_project(list(
    "R/a.R" = c("#' Docs", "f <- function(x) {", "  x # keep", "}")
  ))
  fns <- find_functions(p)
  expect_equal(fns$code, "function(x) {\n  x # keep\n}")
  expect_equal(fns$line, 2L)
  expect_equal(fns$end_line, 4L)
})

test_that("hash ignores whitespace and comments", {
  a <- local_project(list("R/a.R" = "f <- function(x) {x + 1}"))
  b <- local_project(list(
    "R/a.R" = c(
      "#' Docs",
      "f <- function(x) {",
      "  # comment",
      "  x  +  1 # more",
      "}"
    )
  ))
  expect_identical(find_functions(a)$hash, find_functions(b)$hash)
})

test_that("hash changes when a variable is renamed", {
  a <- local_project(list("R/a.R" = "f <- function(x) x"))
  b <- local_project(list("R/a.R" = "f <- function(x_hello) x_hello"))
  expect_false(identical(find_functions(a)$hash, find_functions(b)$hash))
})

test_that("function name and file are not part of the hash", {
  a <- local_project(list("R/a.R" = "f <- function(x) x"))
  b <- local_project(list("R/b.R" = "renamed <- function(x) x"))
  expect_identical(find_functions(a)$hash, find_functions(b)$hash)
})

test_that("hash is a 64-character hex string and stable across CRLF", {
  a <- local_project(list("R/a.R" = "f <- function(x) x"))
  b <- local_project(list())
  writeBin(charToRaw("f <- function(x) x\r\n"), file.path(b, "R", "a.R"))
  expect_match(find_functions(a)$hash, "^[0-9a-f]{64}$")
  expect_identical(find_functions(a)$hash, find_functions(b)$hash)
})

test_that("long strings are hashed in full", {
  long <- strrep("a", 2000)
  a <- local_project(list("R/a.R" = paste0("f <- function() '", long, "'")))
  b <- local_project(list(
    "R/a.R" = paste0("f <- function() '", long, "b'")
  ))
  expect_false(identical(find_functions(a)$hash, find_functions(b)$hash))
})

test_that("nested functions are part of their parent, not separate", {
  p <- local_project(list(
    "R/a.R" = "f <- function() { g <- function() 1; g() }"
  ))
  expect_equal(find_functions(p)$name, "f")
})

test_that("unparseable files and a missing R/ folder are errors", {
  withr::local_language("en")
  p <- local_project(list("R/bad.R" = "f <- function( {"))
  expect_snapshot(find_functions(p), error = TRUE, transform = scrub_path(p))
  q <- withr::local_tempdir()
  expect_snapshot(find_functions(q), error = TRUE, transform = scrub_path(q))
})

test_that("duplicate names are kept and warned about", {
  p <- local_project(list(
    "R/a.R" = "f <- function() 1",
    "R/b.R" = "f <- function() 2"
  ))
  expect_snapshot(fns <- find_functions(p))
  expect_equal(nrow(fns), 2)
})

test_that("an empty R/ folder gives zero rows", {
  p <- local_project(list())
  fns <- find_functions(p)
  expect_equal(nrow(fns), 0)
  expect_named(fns, c("name", "file", "line", "end_line", "hash", "code"))
})

test_that("code is cut correctly on lines with multibyte characters", {
  p <- local_project(list(
    "R/a.R" = c(
      "gr\u00f6\u00dfe <- function() \"\u00fc\" # \u00e4",
      "h <- function() {",
      "  \"\u00df\" } # \u00e4"
    )
  ))
  fns <- find_functions(p)
  expect_equal(
    fns$code,
    c("function() \"\u00fc\"", "function() {\n  \"\u00df\" }")
  )
})

test_that("files without definitions give no functions", {
  p <- local_project(list(
    "R/a.R" = "# only a comment",
    "R/b.R" = c("library(x)", "a + b", "x <- 1", "f(x) <- function() 1")
  ))
  expect_equal(nrow(find_functions(p)), 0)
})
