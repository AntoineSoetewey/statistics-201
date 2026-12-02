# statistics-201 NEWS

## Development version

- Migrated hosting from shinyapps.io to Posit Connect Cloud; updated links to
  the live apps (README, sidebar footer)

## v1.0.2 (2026-05-26)

- Rewrite unit tests to focus on app-specific logic rather than base R functions

## v1.0.1 (2026-05-26)

- Fix "could not find function" error by explicitly sourcing global.R in app.R

## v1.0.0 (2026-05-26)

First release, incorporating changes from the JOSE peer review.

- Improved output formatting by adding horizontal rule separators between sections
- Extracted helper functions to global.R and added unit tests
