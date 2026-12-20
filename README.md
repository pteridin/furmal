# furmal <img src="man/figures/logo.svg" alt="furmal logo: an orange fur ball with a green verified seal" align="right" height="139"/>

<!-- badges: start -->

[![R-CMD-check](https://github.com/pteridin/furmal/actions/workflows/R-CMD-check.yaml/badge.svg?branch=main)](https://github.com/pteridin/furmal/actions/workflows/R-CMD-check.yaml) [![release](https://github.com/pteridin/furmal/actions/workflows/release.yaml/badge.svg)](https://github.com/pteridin/furmal/actions/workflows/release.yaml) [![Codecov test coverage](https://codecov.io/gh/pteridin/furmal/graph/badge.svg?branch=main)](https://app.codecov.io/gh/pteridin/furmal?branch=main) [![furmal](.furmal/badge.svg)](.furmal)

<!-- badges: end -->

furmal ("function" + "formal verification") keeps a formal record that every function in an R package or project has been checked by a human, preferably by someone other than its author (four-eyes principle).

Every top-level function in `R/` gets a hash of its code. Whitespace and comments don't count; any other change does. An approval belongs to that hash: as long as the code is unchanged, the approval stands, even when the function is renamed or moved to another file. The record is plain YAML in `.furmal/`, kept in git next to the code.

## Installation

You can install the development version of furmal from a local checkout:

``` r
# install.packages("devtools")
devtools::install()
```

Or, once the repository is on GitHub:

``` r
# install.packages("pak")
pak::pak("pteridin/furmal")
```

## Workflow

``` r
library(furmal)

use_furmal()                  # once: config, .Rbuildignore, first snapshot
furmal()                      # after changing code: record a new snapshot
furmal_review()               # QA: walk through unverified functions
furmal_approve("my_fun")      # ... or approve from the console
furmal_check(level = "strict") # in CI: fail on unverified functions
furmal_report(verbose_level = "intermediate")  # PDF for clients
furmal_prune(keep = 5)        # trim old snapshots
```

See `vignette("furmal")` for a walk through the whole cycle.

### The review wizard

`furmal_review()` opens a QA wizard in your web browser. Put it on one monitor and RStudio on the other:

- the list on the left shows all functions, only those to review, or only the verified ones, and can be searched by name (`/`). It lists functions upstream first, before the functions that call them, so the next suggestion is one whose callees are already verified;
- the main view shows the current code side by side with the last approved version, with changed lines and words highlighted (new functions are shown on their own);
- above the code, the function's roxygen block (`#'`) is shown, read from the source file, so internal `@noRd` helpers are covered too;
- the code is syntax highlighted. Calls to functions furmal records are coloured green (verified), orange (unverified) or red (rejected): hover for their signature and status, click to review that function, and press `b` to go back;
- **Approve** (`a`) records your approval, **Not OK** (`r`) saves a note for the implementer in `.furmal/feedback.yaml`, **Skip** (`n`) and **Back** (`p`) move through the queue;
- with **Follow in IDE** on, RStudio (or Positron) jumps to each function as you go; **Open in IDE** (`o`) or a click on a line number opens the file at that line;
- **Rescan** (`u`) picks up edits made in the meantime. Code that changed after it was shown cannot be approved until it is reviewed again.

### Pipelines (targets)

Code is rarely a flat list: functions call functions, and in a [targets](https://docs.ropensci.org/targets/) pipeline every result is built from them. Press `g` in the wizard (or pick **Pipeline** at the top) to see that structure as a graph, laid out in the direction the data flows:

- a function is **validated** (green) once it and everything it calls are verified; **ready** (orange) means everything it calls is validated, so review it next; dashed nodes still wait on functions they call, and the wizard names them;
- in a project with a `_targets.R`, the targets appear next to the functions. A target is validated once every function it depends on is; `tar_map()` groups are folded into one node (`model × 2`), click to unfold;
- functions the pipeline uses that furmal does not record, such as helpers defined in `_targets.R`, are shown in grey, and the targets built on them can never count as validated. Move them to `R/` to review them;
- click a function to review it, a target to see its command and what it is built from; drag to pan, scroll to zoom.

furmal only reads the pipeline (`tar_network()`, `tar_manifest()`); it never runs or changes it. Try it on the example in `system.file("examples", "pipeline", package = "furmal")`.

Run it from the RStudio console. Outside RStudio and Positron, set `options(furmal.open_file = function(file, line) ...)` to open files in your editor.

### What is recorded

```         
.furmal/
  config.yaml        ci_level: report | strict | four-eyes
                     encoding: source encoding (optional, see below)
  1.yaml, 2.yaml     snapshots: per function name, file, line, hash,
                     implementer, verified, verified_by, verified_at
  code/<hash>.R      source of every recorded version
  feedback.yaml      notes from rejected reviews
  badge.svg          the badge above
```

Everything in `.furmal/` is UTF-8 with LF line endings on every platform; `use_furmal()` adds `.furmal/** text eol=lf` to `.gitattributes` so git on Windows keeps it that way. Source files are read as UTF-8, or in the encoding named by the `Encoding` field of `DESCRIPTION`, or by `encoding:` in `.furmal/config.yaml` (which wins). Byte order marks and CRLF line endings are fine and don't change hashes. A file with bytes that are invalid in its encoding stops furmal with the file, the line and how to declare the encoding.

The implementer of new code is the `implementer` argument of `furmal()`, or the author of most of its lines in `git blame`. The reviewer is option `furmal.user`, or git `user.name`.

## Development

``` r
devtools::load_all()   # load the package for interactive work
devtools::document()   # regenerate NAMESPACE and man/ from roxygen comments
devtools::test()       # run the testthat suite
devtools::check()      # full R CMD check
```

Check test coverage locally with `covr::report()`.

### Continuous integration

- **Every pull request** (and every push to `main`) runs R CMD check, including the testthat suite, on macOS, Windows and Ubuntu. Merging into `main` is blocked until the `R-CMD-check` status check passes.
- **Every version tag** (`v*`, on a commit on `main`, matching the DESCRIPTION version) runs R CMD check and covr coverage (reported to Codecov), builds the source package and publishes it as a GitHub release.

To release:

``` r
usethis::use_version("minor")   # bump Version and NEWS.md heading
```

``` sh
git commit -am "Release v0.1.0"
git tag v0.1.0
git push origin main --tags
```

Code is formatted with [Air](https://posit-dev.github.io/air/): run `air format .`.

## License

MIT © Tobias Heidler
