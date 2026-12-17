# APS 1.0.2

## New features

- `calculate_phi()` and `calculate_psi()` now return `object_stability`, a
  named numeric vector with one stability value per row of the prediction
  matrix. Row names are kept, or `object_1`, `object_2`, ... are used when row
  names are absent. Excluded objects remain in the vector as `NA`.

## Bug fixes

- Metric predictions supplied as a data frame now give the same result as an
  equivalent matrix.
- Missing predictions in `prediction_matrix` are handled consistently across
  the metric, categorical and ordinal scales. Objects with fewer than two
  non-missing predictions are excluded with one aggregated warning, and an
  error is raised when no object is usable.
- Numeric `Inf`, `-Inf` and `NaN` in `prediction_matrix` are rejected with
  APS-specific errors.
- Expected instability that is zero or numerically indistinguishable from zero
  follows documented conventions instead of producing extreme stability values.
- The NA percentage in the prediction matrix warning is computed from the number
  of cells.
- `print.prediction_stability()` honours `digits`.
- `calculate_psi()` accepts a bare factor vector as `prediction_space`.

## Input validation

- `scale` must be exactly one of `"metric"`, `"ordinal"` or `"categorical"`.
- `ordinal_levels` must contain at least two unique, non-missing levels. A
  factor is accepted and its declared levels are used; unused levels are kept.
- `ordinal_levels` supplied for a non-ordinal scale is ignored with a warning.
- For `phi`, `training_observations` must be a vector; matrices and data frames
  are rejected.

## Documentation

- Expanded the help pages for both stability functions, including the reference
  distributions, scale-specific disagreement, possible range, missing-value
  handling, degenerate cases and all returned fields.
- Added categorical and ordinal examples, an introductory vignette and
  package-level documentation.
- Updated the README and vignette for the per-object results and input
  requirements.
- Clarified the categorical instability terminology, the scope of non-finite
  value rejection, and the semantics of `object_stability`.
- Corrected the package citation to the APS preprint.

## Development

- Added regression, validation, ordinal-equivalence and dataset-integrity
  tests.
- Added a GitHub Actions R-CMD-check workflow. Routine runs disable CRAN
  incoming-feasibility checks so a published version number does not fail them.
- Documented a verified environment that exactly reproduces the shipped
  datasets.
- Data-generation scripts now resolve paths from the package root and document
  their reproducibility limits.
- Added repository build and check ignores.
