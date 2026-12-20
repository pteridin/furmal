test_that("check_project needs an existing folder", {
  expect_snapshot(
    check_project(file.path(tempdir(), "no-such-folder")),
    error = TRUE
  )
})
