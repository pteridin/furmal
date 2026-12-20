# furmal 0.0.0.9000

* `furmal()` scans the top-level functions in `R/`, hashes their code
  (ignoring whitespace and comments) and records implementer and approval in
  numbered snapshots `.furmal/N.yaml`, with a code archive and a badge.
* `furmal_approve()` approves the current code of functions, by name or by
  file.
* `furmal_review()` opens a QA wizard that shows each unverified function side
  by side with its last approved version, approves or rejects it with a note,
  and opens it in RStudio or Positron.
* `furmal_check()` checks the state for CI at level `"report"`, `"strict"` or
  `"four-eyes"`.
* `furmal_report()` renders a PDF report (Quarto + Typst) at level
  `"plain"`, `"intermediate"` or `"full"`.
* `furmal_prune()` removes old snapshots and unused archived code.
* `use_furmal()` sets up furmal in a project.
