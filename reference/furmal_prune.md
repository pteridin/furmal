# Remove old snapshots

Deletes all but the newest `keep` snapshots and every archived code file
that the kept snapshots do not reference. Snapshot numbers are never
reused. Approvals found only in deleted snapshots are no longer restored
when code is changed back to an older version (git history keeps them).

## Usage

``` r
furmal_prune(keep = 2, path = here::here())
```

## Arguments

- keep:

  Number of newest snapshots to keep (a whole number \>= 1).

- path:

  Path to the project root (the folder that contains `R/`).

## Value

The numbers of the deleted snapshots, invisibly.

## Examples

``` r
project <- file.path(tempdir(), "furmal-prune-example")
dir.create(file.path(project, "R"), recursive = TRUE)
writeLines("f <- function() 1", file.path(project, "R", "a.R"))
furmal(project, implementer = "Ada")
#> ✔ Snapshot 1 written: 0/1 function verified.
#> Unverified:
#> • `f()` (R/a.R)
writeLines("f <- function() 2", file.path(project, "R", "a.R"))
furmal(project, implementer = "Ada")
#> ✔ Snapshot 2 written: 0/1 function verified.
#> Unverified:
#> • `f()` (R/a.R)
furmal_prune(keep = 1, path = project)
#> ✔ Deleted snapshot 1, and 1 unused code file.
#> Warning: Approvals recorded only in deleted snapshots are no longer restored.
#> ℹ If code is changed back to such a version, it needs a new approval.
```
