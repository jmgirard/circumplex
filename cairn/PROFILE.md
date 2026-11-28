# Profile

## Verify

Run by `/milestone-implement` (per task) and `/hotfix` (gate-lite):
- After roxygen changes: `Rscript -e 'devtools::document()'`.
- After code changes, before a task is checked off: `Rscript -e 'devtools::test()'` clean.
- `/hotfix` gate-lite: `devtools::test()` clean; `devtools::document()` if
  roxygen changed; `devtools::check()` if anything structural was touched.

Toolchain checks `/milestone-review` runs *in addition to* the universal
cairn-file checks (`cairn_validate`, coverage completeness, `cairn_impact`):
- `devtools::document()` produces no diff, and emits no unresolved-link warning:
  run `Rscript -e 'options(cli.width = 500); devtools::document()'` and require
  zero output lines matching `resolve link` (the width is pinned because cli
  wraps its output, and a break falling inside the phrase hides a live warning
  from a line-based grep). roxygen reads `[...]` in a markdown block as link
  syntax, so bare interval notation (`[0, 360]`) and references to unexported
  functions both warn; protect them with backticks or an escaped closing
  bracket (`[0, 360\]`).
- Generated files are never hand-edited: `NAMESPACE`, `man/`, and `data/*.rda`
  regenerate from roxygen and `data-raw/` scripts (the no-diff `document()`
  check catches drift).
- README.md is knitted from README.Rmd; present and out of sync with README.md → `devtools::build_readme()`, commit.
- pkgdown site present → `pkgdown::check_pkgdown()` passes (catches exports missing from `_pkgdown.yml`).
- NEWS.md has an entry for this milestone's user-visible changes (no milestone numbers in user-facing text).
- New top-level files have `.Rbuildignore` entries (check `check()` NOTEs).
- Full check at review: `Rscript -e 'devtools::check()'` clean (0 errors, 0 warnings; justify NOTEs).
- Master watches (`gh run list --workflow=<file> --branch=<default> --event=push`): read the
  newest push run on the default branch reaching a *verdict*, not the newest completed. A run
  with no conclusion yet has reached no verdict — skip it, as the alert's
  `types: [completed]` does. A conclusion in `.github/workflows/master-red-alert.yaml`'s job
  `if:` benign list minus `success` is no verdict either — one copy, so gate and alert cannot
  split a conclusion (M100). Every other conclusion IS a verdict, and only `success` is
  green: the rest red BY EXCLUSION, later additions included (M99). `R-CMD-check.yaml`: red,
  or NO RUN AT ALL, is a gate failure (M93). `test-coverage.yaml`: red fails, an ABSENT run
  is no verdict there alone (`paths-ignore` — say so; M95). A red is cleared via `/hotfix`,
  not here (gate-lite skips this slot) — no deadlock with never-implement-on-default. The
  coverage watch reads one milestone LATE, catching a covr-only regression at the NEXT gate;
  `covr` perturbs optimizer results (M59). Cross-check any red, whatever its conclusion: on
  2026-08-18 `--event` surfaced a ten-day-stale red the unfiltered query called green (M96).
- Master-red alert audits (M96): `Rscript tools/check-master-red-alert.R` and
  `Rscript tools/master-red-alert-dryrun.R` both exit clean — nothing else runs them,
  and the alert fires only when master is already broken. Both need `yaml` and `jq`
  (neither a package dependency), and say so if absent.
- Branch protection (M105): `Rscript tools/check-branch-protection.R` exits clean —
  live rulesets vs committed `tools/branch-protection.json`; needs authenticated `gh` + `jsonlite`, and says so.

## Changelog

Read by `/hotfix`, the release-walk, and the consistency-gate: **`NEWS.md`** (the R-package convention).

## Release

Followed by `/cairn-release` — a CRAN release walk (never self-submits):
- Version decision (patch/minor/major) from NEWS.md; pre-1.0 conventions per DESIGN.md.
- NEWS consolidation: retitle the dev heading to the version; group entries; prune noise.
- Full local verification: `devtools::document()` (no diff), `devtools::test()`
  and `devtools::check()` clean, `devtools::build_readme()`, `pkgdown::check_pkgdown()`,
  `urlchecker::url_check()`.
- Wide checks: `devtools::check_win_devel()` on the final tree, every release, its result
  in `cran-comments.md`. R-hub as applicable. `revdepcheck` if dependents exist.
- Update `cran-comments.md` in its conventional short form (the shape
  `usethis::use_cran_comments()` produces): R CMD check results with the
  error/warning/NOTE counts, one line of justification per NOTE, the test
  environments, and the revdep summary. The file is a few lines in all. Do not
  restate NEWS or describe the release's changes, because reviewers read NEWS
  for that.
- Bump `Version:` in DESCRIPTION.
- **linux-arm64 check, before the handoff**: `tools/arm64/check.sh <tarball>` on
  the tarball about to be submitted must report `Status: OK`, and its dated green
  log goes in `cran-comments.md`'s test-environments list. Without it the
  submission step is not reached. Coverage limits: `tools/arm64/README.md`.
- Handoff checklist (user runs): `devtools::submit_cran()`, confirm the CRAN
  email, then `usethis::use_github_release()` + `usethis::use_dev_version()`.
