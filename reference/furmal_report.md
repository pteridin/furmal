# Render a client report

Renders a PDF report (Quarto with Typst) of a snapshot: which functions
exist, who implemented them and who verified them.

## Usage

``` r
furmal_report(
  path = here::here(),
  verbose_level = c("plain", "intermediate", "full"),
  output_file = NULL,
  snapshot = NULL
)
```

## Arguments

- path:

  Path to the project root (the folder that contains `R/`).

- verbose_level:

  Level of detail: `"plain"`, `"intermediate"` or `"full"`.

- output_file:

  Path of the PDF to write. Defaults to
  `furmal-report-<snapshot>-<verbose_level>.pdf` in `path`.

- snapshot:

  Number of the snapshot to report on. Defaults to the latest.

## Value

The path of the PDF, invisibly.

## Details

- `"plain"`: project, date, snapshot, overall statement, implementers
  and reviewers.

- `"intermediate"`: adds a table with one row per function.

- `"full"`: adds, per function, its full hash, its source code and its
  approval history.

Requires the quarto R package and the Quarto CLI (\>= 1.4).

## Examples

``` r
if (FALSE) { # \dontrun{
furmal_report(verbose_level = "intermediate")
} # }
```
