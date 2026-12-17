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
- [ ] Implementation plan

## Later / out of scope for v1

- GUI with git-diff-like view of changes since approval
- Classes (S4, R6, R5)
- Invalidating callers when a called function changes (out of scope)

## Phase 1: Implementation

- [ ] (filled in after the plan is approved)

## Phase 2: GitHub + CI/CD

- [x] Initial commit on `main` (jj); `dev` bookmark for all further work
- [ ] Create private repo `pteridin/furmal`, push
- [ ] First green R-CMD-check run
- [ ] Branch protection on `main` requiring `R-CMD-check`
- [ ] `CODECOV_TOKEN` secret (by Tobias), first tagged test release

## Done

- [x] Package skeleton (usethis, testthat 3e, roxygen2, Air)
- [x] README.md, CLAUDE.md
- [x] GitHub Actions workflows (R-CMD-check on PRs, release + covr on tags)
