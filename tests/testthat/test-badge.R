read_badge <- function(path) {
  paste(readLines(file.path(furmal_dir(path), "badge.svg")), collapse = "")
}

test_that("partially verified badge is amber", {
  p <- local_project()
  write_badge(p, 12, 15)
  expect_match(read_badge(p), ">furmally verified</text>", fixed = TRUE)
  expect_match(read_badge(p), ">12/15</text>", fixed = TRUE)
  expect_match(
    read_badge(p),
    "aria-label=\"furmally verified: 12/15\"",
    fixed = TRUE
  )
  expect_match(read_badge(p), "#dfb317", fixed = TRUE)
})

test_that("fully verified badge is green", {
  p <- local_project()
  write_badge(p, 15, 15)
  expect_match(read_badge(p), "#4c1", fixed = TRUE)
})

test_that("badge without verified functions is red", {
  p <- local_project()
  write_badge(p, 0, 0)
  expect_match(read_badge(p), "#e05d44", fixed = TRUE)
  write_badge(p, 0, 3)
  expect_match(read_badge(p), "#e05d44", fixed = TRUE)
})
