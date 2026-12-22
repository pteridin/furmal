# Getting started with furmal

furmal (“function” + “formal verification”) keeps a record that every
function in an R package or project has been checked by a human,
preferably by someone other than the person who wrote it (the *four-eyes
principle*).

This vignette walks through the whole cycle on a small example project:
recording functions, reviewing and approving them, what happens when
code changes, checking the state in CI, and keeping the record tidy.

``` r

library(furmal)
```

## The idea in one paragraph

Every top-level function in `R/` gets a **hash of its code**. Whitespace
and comments don’t count; every other change does. An **approval belongs
to that hash**: as long as the code is unchanged, the approval stands,
even if the function is renamed or moved to another file. As soon as the
code changes, the function is unverified again until someone reviews the
new version. The record is plain YAML in a `.furmal/` folder that lives
in git next to the code, so every approval is part of the project’s
history.

## Setting up a project

[`use_furmal()`](https://pteridin.github.io/furmal/reference/use_furmal.md)
sets up a project once: it writes `.furmal/config.yaml`, adds `.furmal`
to `.Rbuildignore` in packages, keeps `.furmal/` files at LF line
endings in git, and records the first snapshot.

Here we use a throw-away project in a temporary folder with two
functions, written by Ada. Normally you would just call
[`use_furmal()`](https://pteridin.github.io/furmal/reference/use_furmal.md)
in your project.

Who implemented a function is taken from `git blame` (the author of most
of its lines), or else from the current user: option `furmal.user`, else
git’s `user.name`. The demo project has no git repository, so we set the
option.

``` r

old <- options(furmal.user = "Ada")
project <- file.path(tempfile("furmal-demo-"))
dir.create(file.path(project, "R"), recursive = TRUE)
writeLines(
  c(
    "#' Add VAT to a net price",
    "#' @param net Net price.",
    "#' @param rate VAT rate.",
    "#' @returns The gross price.",
    "add_vat <- function(net, rate = 0.19) {",
    "  net * (1 + rate)",
    "}",
    "",
    "round_price <- function(x) round(x, 2)"
  ),
  file.path(project, "R", "price.R")
)

use_furmal(project)
#> ✔ Wrote .furmal/config.yaml.
#> ✔ Added `.furmal/** text eol=lf` to .gitattributes.
#> ✔ Snapshot 1 written: 0/2 functions verified.
#> Unverified:
#> • `add_vat()` (R/price.R)
#> • `round_price()` (R/price.R)
#> ℹ Add the badge to your README:
#>   `[![furmal](.furmal/badge.svg)](.furmal)`
```

## Recording the state

Run [`furmal()`](https://pteridin.github.io/furmal/reference/furmal.md)
whenever functions have changed, and commit `.furmal/` together with the
code. It writes a new numbered snapshot only when something differs from
the latest one.

``` r

furmal(project)
#> ℹ No changes since snapshot 1: 0/2 functions verified.
#> Unverified:
#> • `add_vat()` (R/price.R)
#> • `round_price()` (R/price.R)
```

Each snapshot lists every function with its file, line, hash,
implementer and approval. The code of every recorded version is kept in
`.furmal/code/<hash>.R`, so reviewers can see what changed later on.

``` r

list.files(file.path(project, ".furmal"), recursive = TRUE)
#> [1] "1.yaml"                                                                 
#> [2] "badge.svg"                                                              
#> [3] "code/5978fcd652001fec5692455dd0bf9a42b0cc65ae9f6122639e384493349701fa.R"
#> [4] "code/f13f99ed1b49b24ffff47c484cd2fd858a191629b3d7f7cbb8ebe0838ad42623.R"
#> [5] "config.yaml"
```

## Reviewing

### The review wizard

[`furmal_review()`](https://pteridin.github.io/furmal/reference/furmal_review.md)
opens a review wizard in the web browser (it needs the shiny package).
Put it on one monitor and your IDE on the other:

- The list on the left shows all functions, those still to review, or
  the verified ones, and can be searched by name (`/`).
- For each function you see its **roxygen documentation** (read straight
  from the source, so internal `@noRd` helpers are covered too) and its
  code **side by side with the last approved version**, changed lines
  and words highlighted.
- Calls to other recorded functions are coloured by status: green
  verified, orange unverified, red rejected. Hover for their signature
  and status; click to review that function, and `b` takes you back.
- **Approve** (`a`) records your approval. **Not OK** (`r`) saves a note
  for the implementer in `.furmal/feedback.yaml` and leaves the function
  unverified. **Skip** (`n`) and **Back** (`p`) move through the list.
- With **Follow in IDE** on, RStudio or Positron jumps to each function
  as you go; **Open in IDE** (`o`) or a click on a line number opens the
  file at that line.

``` r

furmal_review()
```

### Pipelines and dependencies

The list is ordered upstream first: a function comes before the
functions that call it. That is the order validation works in. A
function is *validated* once it and everything it calls are verified, so
checking `clean_data()` before the `drop_missing()` it relies on would
leave the question open.

Press `g` (or pick **Pipeline** at the top) to see this as a graph,
coloured by status: green validated, orange ready to review, dashed when
the function still waits on functions it calls. In a
[targets](https://docs.ropensci.org/targets/) project, a `_targets.R`
next to `R/`, the graph also shows the targets, each validated once
every function it depends on is. Groups made by
[`tarchetypes::tar_map()`](https://docs.ropensci.org/tarchetypes/reference/tar_map.html)
are folded into one node, and functions the pipeline uses that furmal
does not record (defined in `_targets.R`, say) are shown in grey: a
table built on them never counts as validated. furmal only reads the
pipeline; it never runs it.

``` r

example <- system.file("examples", "pipeline", package = "furmal")
pipeline <- file.path(tempdir(), "pipeline")
dir.create(pipeline)
file.copy(list.files(example, full.names = TRUE), pipeline, recursive = TRUE)
furmal(pipeline)
furmal_review(pipeline) # then press g
```

### Approving from the console

[`furmal_approve()`](https://pteridin.github.io/furmal/reference/furmal_approve.md)
does the same without the wizard, for one or more functions or for a
whole file:

``` r

furmal_approve("add_vat", by = "Ben", path = project)
#> ✔ Approved by Ben: `add_vat()` (snapshot 2).
```

Approving your own code works, but furmal warns that it does not count
under the four-eyes principle:

``` r

furmal_approve("round_price", by = "Ada", path = project)
#> Warning: `round_price()` was approved by its implementer (Ada).
#> ℹ This does not count under the four-eyes principle.
#> ✔ Approved by Ada: `round_price()` (snapshot 3).
```

## When code changes

Changing a comment or the layout keeps the approval. Changing the code
does not:

``` r

writeLines(
  c(
    "#' Add VAT to a net price (now with a check)",
    "#' @param net Net price.",
    "#' @param rate VAT rate.",
    "#' @returns The gross price.",
    "add_vat <- function(net, rate = 0.19) {",
    "  stopifnot(rate >= 0)",
    "  net * (1 + rate)",
    "}",
    "",
    "round_price <- function(x) round(x, 2)"
  ),
  file.path(project, "R", "price.R")
)
furmal(project)
#> ✔ Snapshot 4 written: 1/2 functions verified.
#> Unverified:
#> • `add_vat()` (R/price.R)
```

`add_vat()` now needs a new review. In the wizard, the reviewer sees the
version Ben approved on the left and the new code on the right, so only
the change needs checking.

## Checking in CI

[`furmal_check()`](https://pteridin.github.io/furmal/reference/furmal_check.md)
computes the current state without writing anything and compares it with
a level:

- `"report"` prints a summary and never fails;
- `"strict"` fails if any function is unverified;
- `"four-eyes"` also fails if a function was approved only by its own
  implementer.

``` r

furmal_check(project, level = "report")
#> ℹ furmal (report): 1/2 functions verified, 0 under the four-eyes
#> principle.
furmal_check(project, level = "strict")
#> ℹ furmal (strict): 1/2 functions verified, 0 under the four-eyes
#> principle.
#> Error in `furmal_check()`:
#> ! furmal check failed at level "strict".
#> ✖ Unverified: `add_vat()`.
```

The level defaults to `ci_level` in `.furmal/config.yaml`. In GitHub
Actions a step like this is enough:

``` yaml
- name: furmal check
  run: Rscript -e 'furmal::furmal_check()'
```

Combined with a protected `main` branch that requires this check, no
unreviewed function can be merged. furmal itself does not enforce who
may approve: trust comes from your git hosting (protected branches,
required reviews), and the record in git shows who approved what and
when.

## Keeping the record tidy

Every approval and every change writes a new snapshot, so `.furmal/`
grows quickly during active development. Before merging into `main`,
prune the history to the newest snapshots:

``` r

furmal_prune(keep = 2, path = project)
#> ✔ Deleted snapshots 1 and 2, and 0 unused code files.
#> Warning: Approvals recorded only in deleted snapshots are no longer restored.
#> ℹ If code is changed back to such a version, it needs a new approval.
```

Archived code that the kept snapshots no longer reference is deleted
too. Older snapshots stay in git history; an approval that exists only
in a deleted snapshot is not restored if code is changed back to that
version.

## Reporting

[`furmal_report()`](https://pteridin.github.io/furmal/reference/furmal_report.md)
renders a PDF report for clients or auditors with Quarto and Typst (it
needs the quarto package and the Quarto CLI \>= 1.4). The
`verbose_level` decides how much it shows: `"plain"` is a summary,
`"intermediate"` adds the table of functions, and `"full"` also includes
the code and history of every function.

``` r

furmal_report(verbose_level = "intermediate")
```

## Badge

[`furmal()`](https://pteridin.github.io/furmal/reference/furmal.md) also
writes `.furmal/badge.svg`, which reads “furmally verified \| x/y”. Add
it to your README with

``` markdown
[![furmal](.furmal/badge.svg)](.furmal)
```

It is a plain file in the repository, so it works for private
repositories too.

## Encodings and line endings

Source files are read as UTF-8, or in the encoding named by the
`Encoding` field of `DESCRIPTION`, or by `encoding:` in
`.furmal/config.yaml` (which wins). Byte order marks and Windows line
endings are fine and don’t change any hash. A file with bytes that are
invalid in its encoding stops furmal with the file, the line and how to
declare the encoding. Everything furmal writes to `.furmal/` is UTF-8
with LF line endings on every platform.

## Settings

| Where | Setting | Meaning |
|----|----|----|
| `.furmal/config.yaml` | `ci_level` | Default level of [`furmal_check()`](https://pteridin.github.io/furmal/reference/furmal_check.md) |
| `.furmal/config.yaml` | `encoding` | Encoding of the source files |
| option | `furmal.user` | Your name, for approvals and new snapshots |
| option | `furmal.review_follow` | Start the wizard with “Follow in IDE” on or off |
| option | `furmal.review_show` | Start the wizard with `"all"`, `"todo"` or `"verified"` |
| option | `furmal.open_file` | A `function(file, line)` to open files outside RStudio and Positron |
