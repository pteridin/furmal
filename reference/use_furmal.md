# Set up furmal in a project

Creates `.furmal/config.yaml` (if it does not exist yet), adds `.furmal`
to `.Rbuildignore` in packages, keeps `.furmal/` files at LF line
endings in git (`.gitattributes`), records the first snapshot with
[`furmal()`](https://pteridin.github.io/furmal/reference/furmal.md) and
prints the Markdown for the README badge.

## Usage

``` r
use_furmal(path = here::here(), ci_level = "report")
```

## Arguments

- path:

  Path to the project root (the folder that contains `R/`).

- ci_level:

  CI strictness written to the config: `"report"`, `"strict"` or
  `"four-eyes"`. See
  [`furmal_check()`](https://pteridin.github.io/furmal/reference/furmal_check.md).
  Ignored when a config already exists.

## Value

`path`, invisibly.

## Examples

``` r
project <- file.path(tempdir(), "furmal-use-example")
dir.create(file.path(project, "R"), recursive = TRUE)
writeLines("add_one <- function(x) x + 1", file.path(project, "R", "a.R"))
use_furmal(project)
#> ✔ Wrote .furmal/config.yaml.
#> ✔ Added `.furmal/** text eol=lf` to .gitattributes.
#> ✔ Snapshot 1 written: 0/1 function verified.
#> Unverified:
#> • `add_one()` (R/a.R)
#> ℹ Add the badge to your README:
#>   `[![furmal](.furmal/badge.svg)](.furmal)`
```
