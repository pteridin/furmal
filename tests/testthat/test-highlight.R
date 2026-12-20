targets_fixture <- function() {
  data.frame(
    name = c("helper", "other"),
    key = c("R/a.R helper", "R/b.R other"),
    status = c("ok", "todo"),
    tip = c("<b>helper</b>", "other")
  )
}

test_that("highlight_tokens classifies tokens per line", {
  toks <- highlight_tokens("function(x) {\n  # note\n  paste(\"a\", 1)\n}")
  expect_length(toks, 4)
  expect_equal(toks[[1]]$class, c("fm-t-kw", "fm-t-arg"))
  expect_equal(toks[[2]]$class, "fm-t-com")
  expect_equal(toks[[3]]$class, c("fm-t-fn", "fm-t-str", "fm-t-num"))
  expect_equal(toks[[3]]$start, c(3, 9, 14))
  expect_equal(toks[[3]]$end, c(7, 11, 14))
})

test_that("highlight_tokens links calls to known functions only", {
  code <- "function() {\n  helper(pkg::other(1), unknown())\n}"
  toks <- highlight_tokens(code, targets_fixture())[[2]]
  calls <- toks[toks$class == "fm-t-fn", ]
  expect_equal(calls$target, c(1L, NA, NA))
})

test_that("highlight_tokens maps tab-expanded columns to characters", {
  toks <- highlight_tokens("function() {\n\thelper()\n}", targets_fixture())
  expect_equal(toks[[2]]$start, 2)
  expect_equal(toks[[2]]$end, 7)
})

test_that("highlight_tokens splits multi-line strings across lines", {
  toks <- highlight_tokens("function() {\n  \"a\nb\"\n}")
  expect_equal(toks[[2]]$end, 4)
  expect_equal(toks[[3]]$start, 1)
  expect_equal(toks[[3]]$end, 2)
})

test_that("highlight_tokens leaves unparsable code plain", {
  toks <- highlight_tokens("function( {")
  expect_length(toks, 1)
  expect_equal(nrow(toks[[1]]), 0)
})

test_that("highlight_line wraps tokens, links and marks in spans", {
  targets <- targets_fixture()
  toks <- highlight_tokens("helper(x < 1)", targets)[[1]]
  html <- highlight_line("helper(x < 1)", toks, targets)
  expect_match(html, "<span class='fm-t-fn fm-call fm-call-ok'", fixed = TRUE)
  expect_match(html, "data-key='R/a.R helper'", fixed = TRUE)
  expect_match(html, "data-tip='&lt;b&gt;helper&lt;/b&gt;'", fixed = TRUE)
  expect_match(html, "(x &lt; <span class='fm-t-num'>1</span>)", fixed = TRUE)

  marked <- highlight_line(
    "helper(x)",
    toks[0, ],
    targets,
    mark = c(8, 8),
    mark_class = "fm-add-word"
  )
  expect_equal(marked, "helper(<span class='fm-add-word'>x</span>)")
})

test_that("call_targets gives each function a status and a tip", {
  fns <- data.frame(
    name = c("f", "g", "h"),
    file = "R/a.R",
    line = 1:3,
    hash = c("h1", "h2", "h3"),
    code = c("function(x, y = 2) x", "function() 1", "\\(z) z"),
    implementer = "Claude",
    verified = c(TRUE, FALSE, FALSE),
    verified_by = c("Tobias", NA, NA),
    verified_at = c("2026-12-20T10:00:00Z", NA, NA)
  )
  fb <- data.frame(
    name = "h",
    file = "R/a.R",
    hash = "h3",
    by = "Tobias",
    at = "2026-12-20T11:00:00Z",
    note = "Use <- here."
  )
  docs <- list("R/a.R f" = c("Add **y**", "", "@noRd"))
  t <- call_targets(fns, fb, docs)
  expect_equal(t$key, c("R/a.R f", "R/a.R g", "R/a.R h"))
  expect_equal(t$status, c("ok", "todo", "bad"))
  expect_match(t$tip[[1]], "f(x, y = 2)", fixed = TRUE)
  expect_match(t$tip[[1]], "verified by Tobias", fixed = TRUE)
  expect_match(t$tip[[1]], "fm-tip-title'>Add <strong>y</strong>", fixed = TRUE)
  expect_no_match(t$tip[[2]], "fm-tip-title", fixed = TRUE)
  expect_match(t$tip[[2]], "implemented by Claude", fixed = TRUE)
  expect_match(t$tip[[3]], "h(z)", fixed = TRUE)
  expect_match(t$tip[[3]], "Use &lt;- here.", fixed = TRUE)
})

test_that("fn_signature reads the formals", {
  expect_equal(
    fn_signature("f", "function(a,\n  b = 1) {\n  a\n}"),
    "f(a, b = 1)"
  )
  expect_equal(fn_signature("f", "not code ("), "f(...)")
})

test_that("highlight_line of an empty line is empty", {
  expect_equal(highlight_line("", empty_tokens()), "")
})

test_that("highlight_tokens skips empty lines inside tokens", {
  toks <- highlight_tokens("function() \"a\n\nb\"")
  expect_equal(nrow(toks[[2]]), 0)
  expect_equal(toks[[3]]$class, "fm-t-str")
})

test_that("fn_signature drops comments in the formals", {
  expect_equal(fn_signature("f", "function(a, # first\n  b) a"), "f(a, b)")
})

test_that("truncate_text shortens long text", {
  expect_equal(truncate_text("abcdef", 4), "abc\u2026")
  expect_equal(truncate_text("abc", 4), "abc")
})
