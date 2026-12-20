# Approve functions

Marks the current code of the selected functions as verified by `by`,
now, and records this in a new snapshot. The approval belongs to the
hash of the code as it is on disk right now, even if
[`furmal()`](https://pteridin.github.io/furmal/reference/furmal.md) was
not re-run after the last edit. Functions whose code is identical share
the approval.

## Usage

``` r
furmal_approve(
  fn = NULL,
  by = current_user(path),
  path = here::here(),
  file = NULL
)
```

## Arguments

- fn:

  Names of the functions to approve. `NULL` approves all functions in
  `file`.

- by:

  Name of the person approving. Defaults to option `furmal.user`, then
  git `user.name`.

- path:

  Path to the project root (the folder that contains `R/`).

- file:

  Optional file (relative to `path`, e.g. `"R/utils.R"`) to select
  functions from, needed when a name is defined in several files.

## Value

The number of the snapshot that holds the approval, invisibly.

## Examples

``` r
project <- file.path(tempdir(), "furmal-approve-example")
dir.create(file.path(project, "R"), recursive = TRUE)
writeLines("add_one <- function(x) x + 1", file.path(project, "R", "a.R"))
furmal(project, implementer = "Ada")
#> ✔ Snapshot 1 written: 0/1 function verified.
#> Unverified:
#> • `add_one()` (R/a.R)
furmal_approve("add_one", by = "Grace", path = project)
#> ✔ Approved by Grace: `add_one()` (snapshot 2).
```
