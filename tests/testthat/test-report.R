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

test_that("the plain report document has no function table", {
  p <- local_approved_project()
  qmd <- report_qmd(report_data(p, verbose_level = "plain"))
  expect_match(qmd, "1 of 1 functions verified", fixed = TRUE)
  expect_no_match(qmd, "# Functions", fixed = TRUE)
})

test_that("an outdated snapshot is noted in the report document", {
  p <- local_approved_project()
  writeLines("f <- function() 2", file.path(p, "R/a.R"))
  qmd <- report_qmd(report_data(p, verbose_level = "intermediate"))
  expect_match(qmd, "the code has changed since this snapshot", fixed = TRUE)
  expect_match(qmd, "# Functions", fixed = TRUE)
})

test_that("typst strings and code spans are escaped", {
  expect_equal(typst_string("a\"b\\c"), "\"a\\\"b\\\\c\"")
  expect_equal(md_code("a`b"), "`` a`b ``")
  expect_equal(max_backtick_run("x ``` y"), 3L)
})

test_that("furmal_report renders through Quarto and warns when outdated", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  suppressMessages(furmal(p, implementer = "Claude"))
  writeLines("f <- function() 2", file.path(p, "R/a.R"))
  rendered <- NULL
  local_mocked_bindings(
    check_quarto = function(...) NULL,
    render_typst = function(input) {
      rendered <<- readLines(input)
      writeLines("%PDF", file.path(dirname(input), "report.pdf"))
    }
  )
  expect_snapshot(
    out <- furmal_report(p, verbose_level = "full"),
    transform = scrub_path(p)
  )
  expect_equal(basename(out), "furmal-report-1-full.pdf")
  expect_equal(readLines(out), "%PDF")
  expect_match(
    paste(rendered, collapse = "\n"),
    "# Code and history",
    fixed = TRUE
  )
})

test_that("furmal_report checks snapshot and output_file", {
  p <- local_project()
  expect_snapshot(furmal_report(p, snapshot = "x"), error = TRUE)
})

test_that("check_quarto needs the quarto package and CLI", {
  local_mocked_bindings(has_package = function(pkg) FALSE)
  expect_snapshot(check_quarto(), error = TRUE)
})

test_that("check_quarto needs Quarto CLI >= 1.4", {
  skip_if_not_installed("quarto")
  local_mocked_bindings(has_package = function(pkg) TRUE)
  local_mocked_bindings(quarto_version = function() "1.3", .package = "quarto")
  expect_snapshot(check_quarto(), error = TRUE)
  local_mocked_bindings(quarto_version = function() "1.6", .package = "quarto")
  expect_null(check_quarto())
})

test_that("the report document handles empty and unarchived snapshots", {
  p <- local_project(list("R/a.R" = "f <- function() 1"))
  suppressMessages(furmal(p, implementer = "Claude"))
  unlink(file.path(archive_dir(p), "*.R"))
  qmd <- report_qmd(report_data(p, verbose_level = "full"))
  expect_match(qmd, "# (code not archived)", fixed = TRUE)

  e <- local_project()
  suppressMessages(furmal(e))
  qmd <- report_qmd(report_data(e, verbose_level = "full"))
  expect_match(qmd, "No functions recorded.", fixed = TRUE)
})
