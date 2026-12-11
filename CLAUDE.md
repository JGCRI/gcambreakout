# CLAUDE.md

Guidance for Claude Code sessions working in this repository.

## Project

`gcambreakout` is an R package that edits a local `gcamdata` folder to break out new
regions/subregions in GCAM (versions 5.4, 6.0, 7.0). Exported functions:
`breakout_regions()`, `breakout_subregions()`, `restore()`. Large template datasets
(`data/`, documented in `R/data.R`) are the gcamdata chunk replacements.

- Minimum supported R: **4.4.0** (`Depends: R (>= 4.4.0)` in `DESCRIPTION`).
- Docs: roxygen2 (markdown enabled) -> `man/`; vignettes in `vignettes/`; site built with pkgdown (`_pkgdown.yml`).
- Tests: testthat in `tests/testthat/`; fixtures in `tests/testthat/original/`.

## Git workflow (important)

- `main` = released code. `dev` = staging branch for the next release (currently **v0.2.0**).
- Never commit directly to `dev` or `main`.
- Branch off `dev` using these prefixes, then open a PR **into `dev`**:
  - `feature/<short-name>`, `fix/<short-name>`, `docs/<short-name>`, `chore/<short-name>`
- Commit small and often, with imperative, descriptive messages.
- Every PR adds an entry to `CHANGELOG.md` under **Unreleased** (Added / Changed / Fixed / Removed).
- Release: PR `dev` -> `main`, rename Unreleased to the version/date, bump `DESCRIPTION`, tag `vX.Y.Z`.
- Use the `gh` CLI for PRs. Do not push tags or merge to `main` unless the user asks.
- `.claude/` is local-only (it may hold credentials): never `git add` it.

## Conventions

- Every exported function and documented dataset needs full roxygen2: title, description,
  `@param` for every argument, `@return`, `@examples` (use `\dontrun{}` when it needs a
  gcamdata folder), and `@export` where applicable. Markdown roxygen is enabled
  (`Roxygen: list(markdown = TRUE)`).
- After editing roxygen comments run `roxygen2::roxygenise()` and commit `man/` and `NAMESPACE` changes.
- Prefer `pkg::fun()` calls for non-base imports; declare each package in `Imports`/`Suggests`.
- Keep docs (README, vignettes, `_pkgdown.yml`) in sync with behavior changes in the same PR.

## Commands

```r
roxygen2::roxygenise()                      # regenerate man/ and NAMESPACE
testthat::test_local()                      # run tests
rcmdcheck::rcmdcheck(args = "--no-manual")  # full check, as CI does
pkgdown::build_site()                       # build docs
```
