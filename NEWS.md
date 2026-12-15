# statistics-101 NEWS

## Development version

- Added `CITATION.cff` and the DOI of the published JOSE paper
  (<https://doi.org/10.21105/jose.00372>) in the README
- Moved the JOSE paper (`paper.md`, `paper.bib`) and its draft PDF workflow to
  the parent repository
  [statistics-101-201-202](https://github.com/AntoineSoetewey/statistics-101-201-202),
  which gathers the three apps as git submodules
- Paper: clarified the description of the null hypothesis input (Statistics
  201) and of the assumption diagnostics (Statistics 202, now also citing
  `see`), and harmonized spelling

## v2.0.0 (2026-12-02)

Release accompanying the JOSE paper, incorporating the remaining changes from
the peer review.

- Migrated hosting from shinyapps.io to Posit Connect Cloud; updated links to
  the live apps (README, sidebar footer, paper) and removed the shinyapps.io
  deployment configuration
- Moved the link to the companion guide to the top of the sidebar panel (#18)
- Added server-level smoke tests using `shiny::testServer()` and removed tests
  that only exercised base R functions (#12, #15)
- Fixed the test directory path in `tests/testthat.R` so that the tests can be
  run from the repository root
- Added a GitHub Actions workflow that runs the tests on every push and pull
  request to `master` (#16, #17)
- README: added instructions to run the app directly from GitHub with
  `shiny::runGitHub()` (#18)
- Paper: added references to existing interactive tools for teaching
  statistics (#14), described the CDF view (#18), updated the author
  affiliation (ISBA/LIDAM, UCLouvain), corrected the formatting of the
  references (capitalization, author names, publishers, page numbers, and
  editions), updated the AI writing assistance statement, and fixed minor
  typos

## v1.0.1 (2026-05-26)

- Rewrote unit tests to be application-specific: tests now target the app's
  custom helper functions (`cdf_continuous`, `cdf_discrete`) and the
  non-trivial probability reparameterizations in `server.R` (Geometric II,
  Negative Binomial II, and discrete interval adjustments)

## v1.0.0 (2026-05-26)

First release, incorporating changes from the JOSE peer review.

- Increased PDF/PMF curve smoothness (#7)
- Improved MathJax formatting in the Details panel (#8)
- Added link to the live app in the sidebar (#9)
- Added CDF toggle (PDF/PMF ↔ CDF) for all 18 distributions (#10)
- Added skewness and excess kurtosis to the Details panel for all distributions (#11)
- Added unit tests covering CDF helper functions and probability formula correctness (#12)
