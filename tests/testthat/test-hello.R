test_that("hello() greets by name", {
  expect_equal(hello("R"), "Hello, R!")
  expect_equal(hello(), "Hello, world!")
})

test_that("hello() validates its input", {
  expect_snapshot(hello(1), error = TRUE)
  expect_snapshot(hello(c("a", "b")), error = TRUE)
})
