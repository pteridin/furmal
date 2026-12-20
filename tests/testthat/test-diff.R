test_that("identical code gives only equal rows", {
  d <- diff_lines("a\nb", "a\nb")
  expect_equal(d$type, c("equal", "equal"))
  expect_equal(d$old_line, 1:2)
  expect_equal(d$new_line, 1:2)
})

test_that("changed lines are paired, extra lines are inserts or deletes", {
  d <- diff_lines(c("a", "b", "c"), c("a", "B", "c", "d"))
  expect_equal(d$type, c("equal", "change", "equal", "insert"))
  expect_equal(d$old_text, c("a", "b", "c", NA))
  expect_equal(d$new_text, c("a", "B", "c", "d"))
  d <- diff_lines(c("a", "x", "y", "b"), c("a", "b"))
  expect_equal(d$type, c("equal", "delete", "delete", "equal"))
  expect_equal(d$new_line, c(1L, NA, NA, 2L))
})

test_that("an empty old version shows everything as inserted", {
  d <- diff_lines(NA_character_, "a\nb")
  expect_equal(d$type, c("insert", "insert"))
  expect_equal(nrow(diff_lines(character(), character())), 0)
})

test_that("inline_change isolates the differing middle", {
  x <- inline_change("x <- foo(a)", "x <- bar(a)")
  expect_equal(unname(x$old), c("x <- ", "foo", "(a)"))
  expect_equal(unname(x$new), c("x <- ", "bar", "(a)"))
  y <- inline_change("abc", "abXc")
  expect_equal(unname(y$old), c("ab", "", "c"))
  expect_equal(unname(y$new), c("ab", "X", "c"))
})
