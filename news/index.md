# Changelog

## furmal (development version)

- [`furmal_review()`](https://pteridin.github.io/furmal/reference/furmal_review.md)
  now links, with a dashed line and a note, functions that receive
  another function’s result through a target.
- [`furmal_review()`](https://pteridin.github.io/furmal/reference/furmal_review.md)
  lists functions upstream first (called functions before their
  callers), suggests the next function whose callees are all verified,
  and says which unverified functions a function still waits on. Its new
  pipeline view (`g`) shows how functions call each other as a graph
  coloured by validation status; in a targets project it adds the
  pipeline’s targets with the status of everything they are built from,
  folds `tar_map()` groups, and flags code the pipeline uses that furmal
  does not record. furmal only reads the pipeline, never runs it.

## furmal 0.1.0

- New vignette
  [`vignette("furmal")`](https://pteridin.github.io/furmal/articles/furmal.md)
  walks through the whole cycle, and a pkgdown website documents the
  package.
- [`furmal()`](https://pteridin.github.io/furmal/reference/furmal.md)
  scans the top-level functions in `R/`, hashes their code (ignoring
  whitespace and comments) and records implementer and approval in
  numbered snapshots `.furmal/N.yaml`, with a code archive and a badge.
- [`furmal_approve()`](https://pteridin.github.io/furmal/reference/furmal_approve.md)
  approves the current code of functions, by name or by file.
- [`furmal_review()`](https://pteridin.github.io/furmal/reference/furmal_review.md)
  opens a QA wizard that shows each unverified function side by side
  with its last approved version, approves or rejects it with a note,
  and opens it in RStudio or Positron. Its list shows all functions,
  those to review or the verified ones, and can be searched by name; the
  code is syntax highlighted, and calls to recorded functions are
  coloured by status, show their signature and status on hover and open
  that function on click. Above the code it shows the function’s roxygen
  documentation, read from the source, so internal `@noRd` helpers are
  covered too.
- Source files are read as UTF-8, or in the encoding set by `Encoding`
  in `DESCRIPTION` or `encoding` in `.furmal/config.yaml`; invalid bytes
  give a clear error. Files in `.furmal/` are always UTF-8 with LF line
  endings, and
  [`use_furmal()`](https://pteridin.github.io/furmal/reference/use_furmal.md)
  adds a `.gitattributes` rule to keep them so.
- The badge now reads “furmally verified \| x/y”.
- Recorded code is no longer cut wrongly on lines with multibyte
  characters.
- [`furmal_check()`](https://pteridin.github.io/furmal/reference/furmal_check.md)
  checks the state for CI at level `"report"`, `"strict"` or
  `"four-eyes"`.
- [`furmal_report()`](https://pteridin.github.io/furmal/reference/furmal_report.md)
  renders a PDF report (Quarto + Typst) at level `"plain"`,
  `"intermediate"` or `"full"`.
- [`furmal_prune()`](https://pteridin.github.io/furmal/reference/furmal_prune.md)
  removes old snapshots and unused archived code.
- [`use_furmal()`](https://pteridin.github.io/furmal/reference/use_furmal.md)
  sets up furmal in a project.
