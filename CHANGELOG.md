# Changelog

All notable changes to `gcambreakout` are documented in this file.

The format follows [Keep a Changelog](https://keepachangelog.com/en/1.1.0/) and
this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

Add an entry under **Unreleased** in every pull request. When a release is cut,
rename **Unreleased** to the version and date and start a new empty **Unreleased** section.

## [Unreleased] - 0.2.0 (in development)

### Added

- `CHANGELOG.md` (replaces `NEWS.md`) and `CLAUDE.md` with contributor/branching guidance.

### Changed

- Minimum supported R version is now 4.4.0 (`Depends: R (>= 4.4.0)`); CI now checks R 4.4.0 and the current release.
- `DESCRIPTION`: descriptive title/description, `URL`, markdown roxygen, testthat 3e,
  `kableExtra` and `pander` moved to `Suggests` (vignette-only), `VignetteBuilder: knitr`.
- Regenerated documentation with roxygen2 7.3.3.

### Fixed

- CI workflows pinned R 3.6 and ignored the build matrix.

### Removed

- Unused `data.table` dependency.

## [0.1.0]

- Initial release: `breakout_regions()`, `breakout_subregions()` and `restore()`
  for breaking out new regions and subregions in `gcamdata` (GCAM 5.4, 6.0, 7.0).

[Unreleased]: https://github.com/JGCRI/gcambreakout/compare/v0.1.0...dev
[0.1.0]: https://github.com/JGCRI/gcambreakout/releases/tag/v0.1.0
