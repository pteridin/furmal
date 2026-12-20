local_approved_project <- function(env = parent.frame()) {
  p <- local_project(list("R/a.R" = "f <- function() 1"), env = env)
  suppressMessages(furmal(p, implementer = "Claude"))
  suppressMessages(furmal_approve("f", by = "Tobias Heidler", path = p))
  p
}

test_that("report_data levels contain the right detail", {
  p <- local_approved_project()
  plain <- report_data(p, verbose_level = "plain")
  expect_null(plain$functions)
  expect_equal(plain$summary$four_eyes, 1L)
  expect_equal(plain$people$name, c("Claude", "Tobias Heidler"))
  full <- report_data(p, verbose_level = "full")
  expect_equal(full$code[[full$functions$hash]], "function() 1")
  expect_equal(nrow(full$history), 2)
  expect_false(full$outdated)
})

test_that("report_data flags outdated snapshots", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  suppressMessages(furmal(p, implementer = "Claude"))
  writeLines("f <- function() 2", file.path(p, "R/a.R"))
  expect_true(report_data(p, verbose_level = "plain")$outdated)
})

test_that("report_data needs a snapshot", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  expect_snapshot(report_data(p), error = TRUE, transform = scrub_path(p))
  suppressMessages(furmal(p, implementer = "Claude"))
  expect_snapshot(report_data(p, snapshot = 7), error = TRUE)
})

test_that("the full report document lists functions, code and history", {
  p <- local_approved_project()
  qmd <- report_qmd(report_data(p, verbose_level = "full"))
  scrub <- function(x) {
    x <- gsub(basename(p), "<project>", x, fixed = TRUE)
    gsub("[0-9]{4}-[0-9]{2}-[0-9]{2}([T ][0-9:]{8}Z?( UTC)?)?", "<time>", x)
  }
  expect_snapshot(cat(qmd), transform = scrub)
})

test_that("furmal_report validates verbose_level", {
  p <- local_approved_project()
  expect_snapshot(furmal_report(p, verbose_level = "huge"), error = TRUE)
})

test_that("furmal_report renders a PDF at every level", {
  skip_on_cran()
  skip_on_ci()
  skip_if_not_installed("quarto")
  skip_if(is.null(quarto::quarto_path()))
  p <- local_approved_project()
  for (lvl in c("plain", "intermediate", "full")) {
    out <- suppressMessages(furmal_report(p, verbose_level = lvl))
    expect_equal(basename(out), paste0("furmal-report-2-", lvl, ".pdf"))
    expect_gt(file.size(out), 1000)
  }
})
