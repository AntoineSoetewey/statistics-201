# statistics-201 NEWS

## Development version

- Added `CITATION.cff` and the DOI of the published JOSE paper
  (<https://doi.org/10.21105/jose.00372>) in the README
- Fixed the test directory path in `tests/testthat.R` so that the tests can be
  run from the repository root
- Added a GitHub Actions workflow that runs the tests on every push and pull
  request to `master`

## v2.0.0 (2026-12-02)

Release accompanying the JOSE paper, incorporating the remaining changes from
the peer review.

- Migrated hosting from shinyapps.io to Posit Connect Cloud; updated links to
  the live apps (README, sidebar footer) and removed the shinyapps.io
  deployment configuration
- Moved the link to the companion guide to the top of the sidebar panel
  (AntoineSoetewey/statistics-101#18)
- README: added instructions to run the app directly from GitHub with
  `shiny::runGitHub()` (AntoineSoetewey/statistics-101#18)

## v1.0.2 (2026-05-26)

- Rewrite unit tests to focus on app-specific logic rather than base R functions

## v1.0.1 (2026-05-26)

- Fix "could not find function" error by explicitly sourcing global.R in app.R

## v1.0.0 (2026-05-26)

First release, incorporating changes from the JOSE peer review.

- Improved output formatting by adding horizontal rule separators between sections
- Extracted helper functions to global.R and added unit tests
