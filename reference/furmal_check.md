# Check that all functions are verified (for CI)

Computes the current state of all functions without writing anything and
compares it with the required level:

## Usage

``` r
furmal_check(path = here::here(), level = NULL)
```

## Arguments

- path:

  Path to the project root (the folder that contains `R/`).

- level:

  One of `"report"`, `"strict"` or `"four-eyes"`. Defaults to `ci_level`
  in `.furmal/config.yaml`, or `"report"`.

## Value

`TRUE`, invisibly, when the check passes. Otherwise an error.

## Details

- `"report"`: print a summary, never fail.

- `"strict"`: fail if any function is unverified.

- `"four-eyes"`: also fail if any function is verified only by its own
  implementer.

## Examples

``` r
project <- file.path(tempdir(), "furmal-check-example")
dir.create(file.path(project, "R"), recursive = TRUE)
writeLines("add_one <- function(x) x + 1", file.path(project, "R", "a.R"))
furmal_check(project, level = "report")
#> ℹ furmal (report): 0/1 function verified, 0 under the four-eyes principle.
```
