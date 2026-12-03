# CRAN comments

## Resubmission / Initial submission

This is the first submission of `UK2GTFS` (`0.4.2`) to CRAN.

## R CMD check results

* Local Ubuntu 26.04.1 LTS (R version 4.6.2, `x86_64-pc-linux-gnu`):
  * `R CMD check --as-cran --no-manual UK2GTFS_0.4.2.tar.gz`: `0 errors | 0 warnings | 1 note`
  * `R CMD check --as-cran --no-manual --run-donttest UK2GTFS_0.4.2.tar.gz`: `0 errors | 0 warnings | 1 note`
  * The single NOTE is the standard incoming check note:
    `checking CRAN incoming feasibility ... NOTE: Maintainer: 'Malcolm Morgan <m.morgan1@leeds.ac.uk>' / New submission`
* `urlchecker::url_check()`: `All URLs are correct!` (no broken links or permanent redirects).
* macOS CRAN builder (`devtools::check_mac_release()`):
  * Build and upload succeeded: `https://mac.R-project.org/macbuilder/results/1796310956-13d593061bb45fbc/`
  * Note: that remote macOS runner (`r-release-macosx-arm64`, R 4.6.1 Patched) reported `Packages required but not available` for all 24 CRAN dependencies in its worker image during this run.
* Cross-platform CI is configured via `.github/workflows/check-standard.yaml` (Linux `release`/`devel`/`oldrel-1`, Windows `release`/`devel`, macOS `release`) and `.github/workflows/rhub.yaml` (R-hub v2).

## Test environments & checks

* Local test suite in CRAN mode (`NOT_CRAN=false`): `1346 PASS | 0 FAIL | 0 WARN | 20 SKIP`, creating zero files in `$HOME`.
* Local full integration test suite (`NOT_CRAN=true`): `1375 PASS | 0 FAIL | 1 SKIP`, creating zero files in `$HOME` (uses temporary cache directory).
* Local `--no-manual` was passed only because `pdflatex` is not installed on the build host.

## Notes on package design and automated-check findings

* Reference datasets are downloaded on demand via `httr2` and cached in the user's cache directory returned by `tools::R_user_dir("UK2GTFS", "cache")` (overridable with `UK2GTFS_DATA_DIR`), rather than shipped inside `inst/extdata`, keeping the source tarball small (~619 KB) and leaving user directories untouched during checks and tests.
* The Title and Description use the acronyms `GTFS`, `CIF`, and `NPTDR`; all three are expanded on first use in the `Description` field (`General Transit Feed Specification ('GTFS')`, `Common Interface File ('CIF')`, `National Public Transport Data Repository ('NPTDR')`).
* `UK2GTFS_option_*()` functions set package-prefixed global options; setting the option is the documented purpose of these user-facing functions (the previous value is returned invisibly so callers can restore it).
* Functions requiring multi-gigabyte or licensed external data feeds that cannot be shipped or downloaded in automated checks have examples wrapped in `\dontrun{}` (e.g., `gtfs_add_railfares()` requires licensed National Rail fares archives); live network lookup examples (`get_noc()`) use `\donttest{}`.
* The repository's `LICENSE` file is the verbatim GPL-3 text for GitHub and is excluded from the built package via `.Rbuildignore`.
