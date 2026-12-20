# TODO

## Phase 0: Design

- [x] Clarify purpose and context: trust users; records live in git; trust
      enforcement comes from infra (protected main), not from furmal
- [x] Hash: token-based, ignores whitespace/comments, any identifier rename
      changes the hash
- [x] Scope v1: plain functions only (no S4/R6/classes); no dependency chains
- [x] History: `.furmal/1.yaml`, `.furmal/2.yaml`, ... one snapshot per run
- [x] CI plugin wanted
- [x] Approval belongs to the hash: renaming a function or moving it to
      another file keeps its approval (callers' hashes change naturally)
- [x] Keep approved code on record (`.furmal/code/<hash>.R`) for later diffs
- [x] CI strictness configurable: report / strict / four-eyes
- [x] Badge wanted; `furmal_report()` -> Quarto (typst) PDF for clients
- [x] Report variants: `verbose_level` = plain / intermediate / full
- [x] Implementer from git blame (overridable), sign-off via `furmal_approve()`
- [x] Approach A: complete, self-contained snapshots; `furmal_prune()`
- [x] Write design doc: `docs/superpowers/specs/2026-12-17-furmal-design.md`
- [x] Design doc approved by Tobias (incl. `hash_version` field)
- [x] CLAUDE.md: jj workflow, dogfooding rules
- [x] Implementation plan: `docs/superpowers/plans/2026-12-17-furmal-v1.md`

## Phase 3: Pipelines (targets)

- [x] Design: `docs/superpowers/specs/2026-12-20-furmal-pipeline-design.md`
- [x] Plan: `docs/superpowers/plans/2026-12-20-furmal-pipeline.md`
- [x] Call graph, chain status, upstream-first review order
- [x] Reading targets pipelines (network, manifest, `tar_map()` groups)
- [x] Pipeline view in `furmal_review()` (own SVG, pan/zoom, target panel)
- [ ] Tobias: try the pipeline view on a real pipeline (pan/zoom/click in
      the browser)
- [ ] Later: pipeline graph and lineage in the PDF report
- [ ] Later: `furmal_check()` reports targets whose lineage is not validated
- [ ] Later: compare targets' stored function hashes (`tar_meta()`) with the
      approved versions

## Later / out of scope for v1

- Classes (S4, R6, R5)
- Invalidating callers when a called function changes (out of scope)

## Phase 1: Implementation

- [x] Task 1: Scanning and hashing (`find_functions()`)
- [x] Task 2: Snapshot files and code archive
- [x] Task 3: Users and git blame
- [x] Task 4: State building (carry-over) and badge
- [x] Task 5: `furmal()` and `furmal_approve()`
- [x] Task 6: `furmal_check()` and config
- [x] Task 7: `furmal_prune()` and `use_furmal()`
- [x] Task 8: `furmal_report()` (Quarto/Typst)
- [x] Task 9: Dogfooding (`.furmal/` for furmal itself), CI steps, docs

- [x] QA wizard `furmal_review()` (Shiny, Suggests): side-by-side diff
      against the last approved version, approve / reject with note
      (`.furmal/feedback.yaml`) / skip, jump to code in RStudio/Positron
- [x] `furmal_review()`: list filter (all / to review / verified, default
      all), name search, syntax highlighting with linked calls (hover info,
      click to jump, `b` back)
- [x] Roxygen blocks (`@noRd`) on every internal function; `furmal_review()`
      shows each function's roxygen docs above the code
- [x] Encoding: UTF-8 default, `Encoding` (DESCRIPTION) / `encoding`
      (config) override, clear error on invalid bytes; `.furmal/` always
      UTF-8 + LF (`.gitattributes`); fix code cut on multibyte lines
- [ ] Tobias: first QA pass over furmal's own functions with
      `furmal_review()` (also checks the RStudio jump/focus behaviour)

- [x] Version 0.1.0; CI on Linux (+ R 4.1), macOS/Windows on demand; Air
      check; prune check on PRs into main; release reports only
- [x] Coverage 100% locally; vignette; pkgdown site (`site/`, gh-pages)

## Phase 2: GitHub + CI/CD

- [x] Initial commit on `main` (jj); `dev` bookmark for all further work
- [ ] Create private repo `pteridin/furmal`, push
- [ ] First green R-CMD-check run
- [ ] Branch protection on `main` requiring `R-CMD-check`
- [ ] `CODECOV_TOKEN` secret (by Tobias), first tagged test release
- [ ] GitHub Pages: after the first pkgdown run, Settings > Pages > deploy
      from branch `gh-pages` (or `usethis::use_pkgdown_github_pages()`);
      private repos need a paid plan for Pages
- [ ] Prune `.furmal/` before the first PR into main

## Done

- [x] Package skeleton (usethis, testthat 3e, roxygen2, Air)
- [x] README.md, CLAUDE.md
- [x] GitHub Actions workflows (R-CMD-check on PRs, release + covr on tags)
