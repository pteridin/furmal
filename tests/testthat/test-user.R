test_that("current_user prefers the furmal.user option", {
  withr::local_options(furmal.user = "Option User")
  expect_equal(current_user(withr::local_tempdir()), "Option User")
})

test_that("current_user falls back to git or the system user", {
  withr::local_options(furmal.user = NULL)
  user <- current_user(withr::local_tempdir())
  expect_type(user, "character")
  expect_length(user, 1)
})

test_that("blame_author returns the committing author", {
  skip_if_not(git_available())
  p <- local_project(list("R/a.R" = "f <- function() 1"), git = TRUE)
  expect_equal(blame_author(p, "R/a.R", 1, 1), "Test Author")
})

test_that("uncommitted lines count as the current user", {
  skip_if_not(git_available())
  withr::local_options(furmal.user = "Me")
  p <- local_project(list("R/a.R" = "f <- function() 1"), git = TRUE)
  cat("g <- function() 2\n", file = file.path(p, "R/a.R"), append = TRUE)
  expect_equal(blame_author(p, "R/a.R", 2, 2), "Me")
})

test_that("blame_author is NA outside git", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  expect_equal(blame_author(p, "R/a.R", 1, 1), NA_character_)
})

test_that("git_lines is NULL without git", {
  local_mocked_bindings(git_available = function() FALSE)
  expect_null(git_lines(".", "status"))
})

test_that("current_user falls back to the system user", {
  withr::local_options(furmal.user = NULL)
  local_mocked_bindings(git_lines = function(path, args) NULL)
  expect_equal(current_user("."), Sys.info()[["user"]])
})
