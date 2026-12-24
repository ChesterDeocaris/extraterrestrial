# extraterrestrial 0.2.2

## Documentation and reproducibility

- Added a package vignette demonstrating an integrated workflow
  using the Drake equation and the Glade-Ballet-Bastien model.
- Added the GitHub development repository and issue tracker
  to DESCRIPTION.
- Added knitr and rmarkdown as vignette-building dependencies.

## Computational models

- Retained all 16 mathematical models and computational adaptations.
- No changes were made to mathematical formulations, computational
  algorithms, or public function interfaces.


# extraterrestrial 0.2.1

## Bug fixes

- Corrected namespace exports for `dole()`, `forgan()`, and `gowanlock()` to provide public access to all 16 implemented models.

## Documentation

- Updated Roxygen2 documentation for the Dole, Forgan, and Gowanlock models.
- Improved executable examples and computational descriptions.

## Testing

- Updated unit tests for the three corrected models.
- Dole: 36 successful test expectations.
- Forgan: 69 successful test expectations.
- Gowanlock: 30 successful test expectations.
- All 135 test expectations passed without failures, warnings, or skips.

# extraterrestrial 0.2.0 (2026-12-07)

## Major enhancements

- Expanded the package from 3 to 16 mathematical and computational models.
- Extended the scope to planetary habitability, the emergence of life and intelligence, technological civilizations, and extraterrestrial detectability.
- Introduced comprehensive model documentation, including mathematical formulations, historical background, assumptions, limitations, computational details, references, and reproducible examples.
- Introduced automated unit testing using the `testthat` framework.
- Updated the package title to *Mathematical Models for Estimating Extraterrestrial Life*.

# extraterrestrial 0.1.0 (2020-03-28)

## Initial release

- First official release on CRAN.
- Implemented three mathematical models for estimating extraterrestrial life:
  - Drake equation (1961).
  - Seager equation (2013).
  - Foucher et al. model (2017).
- Established the initial computational framework for astrobiological calculations in R.
- Released under the GPL-3 license.
- Original package title: *Astrobiology Equations Estimating Extraterrestrial Life*.
