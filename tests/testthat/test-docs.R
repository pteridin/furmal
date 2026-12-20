test_that("docs_read finds the roxygen block above each function", {
  p <- local_project(list(
    "R/a.R" = c(
      "# a plain comment",
      "#' Add one",
      "#'",
      "#' @param x A number.",
      "#' @noRd",
      "f <- function(x) x + 1",
      "",
      "g <- function() 1"
    )
  ))
  fns <- find_functions(p)
  docs <- docs_read(p, fns)
  expect_named(docs, c("R/a.R f", "R/a.R g"))
  expect_equal(
    docs[["R/a.R f"]],
    c("Add one", "", "@param x A number.", "@noRd")
  )
  expect_equal(docs[["R/a.R g"]], character())
})

test_that("roxygen_parse splits title, description and tags", {
  doc <- roxygen_parse(c(
    "Add one",
    "",
    "Adds one to a number.",
    "Works on vectors.",
    "",
    "@param x A number,",
    "  or a vector.",
    "@param y Unused.",
    "@returns `x + 1`.",
    "@examples",
    "f(1)",
    "@export"
  ))
  expect_equal(doc$title, "Add one")
  expect_equal(doc$description, "Adds one to a number.\nWorks on vectors.")
  expect_equal(doc$params$name, c("x", "y"))
  expect_equal(doc$params$text, c("A number,\n  or a vector.", "Unused."))
  expect_equal(doc$returns, "`x + 1`.")
  expect_equal(doc$examples, "f(1)")
  expect_equal(doc$flags, "export")
})

test_that("roxygen_parse reads an explicit @title and @description", {
  doc <- roxygen_parse(c("@title Add", "@description Adds.", "@noRd"))
  expect_equal(doc$title, "Add")
  expect_equal(doc$description, "Adds.")
  expect_equal(doc$flags, "noRd")
})

test_that("md_inline escapes and formats inline markdown", {
  targets <- data.frame(name = "g", key = "R/a.R g", status = "ok", tip = "t")
  html <- md_inline(
    "Use `x < 1`, **not** [g()] or [h()] or [docs](https://x.org).",
    targets
  )
  expect_match(html, "<code>x &lt; 1</code>", fixed = TRUE)
  expect_match(html, "<strong>not</strong>", fixed = TRUE)
  expect_match(html, "fm-call fm-call-ok' data-key='R/a.R g'", fixed = TRUE)
  expect_match(html, "<code>h()</code>", fixed = TRUE)
  expect_match(
    html,
    "<a href='https://x.org' target='_blank'>docs</a>",
    fixed = TRUE
  )
})

test_that("md_block renders paragraphs and bullet lists", {
  html <- md_block("Intro.\n\n* one\n* two\n  continued\n\nEnd.")
  expect_equal(
    html,
    "<p>Intro.</p><ul><li>one</li><li>two continued</li></ul><p>End.</p>"
  )
})

test_that("docs_html shows the documentation or says there is none", {
  doc <- c("Add one", "", "@param x A number.", "@returns A number.", "@noRd")
  html <- docs_html(doc)
  expect_match(html, "<div class='fm-doc-title'>Add one</div>", fixed = TRUE)
  expect_match(
    html,
    "<td class='fm-doc-arg'>x</td><td>A number.</td>",
    fixed = TRUE
  )
  expect_match(html, "internal", fixed = TRUE)
  expect_match(docs_html(character()), "No roxygen documentation", fixed = TRUE)
})
