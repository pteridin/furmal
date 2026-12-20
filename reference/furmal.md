# Record the current state of all functions

Scans every top-level function in the `R/` folder of a project, computes
a hash of its code and carries over implementer and approval from
earlier snapshots with the same hash. If anything differs from the
latest snapshot, a new numbered snapshot `.furmal/N.yaml` is written,
together with the code archive (`.furmal/code/<hash>.R`) and the badge
(`.furmal/badge.svg`).

## Usage

``` r
furmal(path = here::here(), implementer = NULL)
```

## Arguments

- path:

  Path to the project root (the folder that contains `R/`).

- implementer:

  Name recorded as implementer for code seen for the first time. `NULL`
  (default) takes the author of most lines from `git blame`, or else the
  current user.

## Value

The current functions table (a data frame), invisibly.

## Examples

``` r
project <- file.path(tempdir(), "furmal-example")
dir.create(file.path(project, "R"), recursive = TRUE)
writeLines("add_one <- function(x) x + 1", file.path(project, "R", "a.R"))
furmal(project, implementer = "Ada")
#> ✔ Snapshot 1 written: 0/1 function verified.
#> Unverified:
#> • `add_one()` (R/a.R)
```
