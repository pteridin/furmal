# furmal (development version)

# furmal 0.1.0

* New vignette `vignette("furmal")` walks through the whole cycle, and a
  pkgdown website documents the package.
* `furmal()` scans the top-level functions in `R/`, hashes their code
  (ignoring whitespace and comments) and records implementer and approval in
  numbered snapshots `.furmal/N.yaml`, with a code archive and a badge.
* `furmal_approve()` approves the current code of functions, by name or by
  file.
* `furmal_review()` opens a QA wizard that shows each unverified function side
  by side with its last approved version, approves or rejects it with a note,
  and opens it in RStudio or Positron. Its list shows all functions, those to
  review or the verified ones, and can be searched by name; the code is syntax
  highlighted, and calls to recorded functions are coloured by status, show
  their signature and status on hover and open that function on click. Above
  the code it shows the function's roxygen documentation, read from the
  source, so internal `@noRd` helpers are covered too.
* Source files are read as UTF-8, or in the encoding set by `Encoding` in
  `DESCRIPTION` or `encoding` in `.furmal/config.yaml`; invalid bytes give a
  clear error. Files in `.furmal/` are always UTF-8 with LF line endings, and
  `use_furmal()` adds a `.gitattributes` rule to keep them so.
* The badge now reads "furmally verified | x/y".
* Recorded code is no longer cut wrongly on lines with multibyte characters.
* `furmal_check()` checks the state for CI at level `"report"`, `"strict"` or
  `"four-eyes"`.
* `furmal_report()` renders a PDF report (Quarto + Typst) at level
  `"plain"`, `"intermediate"` or `"full"`.
* `furmal_prune()` removes old snapshots and unused archived code.
* `use_furmal()` sets up furmal in a project.
