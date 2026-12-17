# APS: Analysing Prediction Stability of Non-Deterministic Prediction Models

APS provides measures of prediction stability for non-deterministic prediction
models: models that can produce different predictions when trained repeatedly on
the same data. Stability is quantified as **data-based prediction stability
(`phi`)** or **model-based prediction stability (`psi`)** for metric,
categorical and ordinal predictions.

## Installation

The released version is available from CRAN:

```r
install.packages("APS")
```

The source code and issue tracker are at
<https://github.com/tmlange/APS>.

## Quick start

```r
library(APS)

data(example_prediction_matrix)
data(example_prediction_space)
data(phenotype)

# Data-based stability (phi): compare repeated test predictions with the
# training response distribution.
y_training <- phenotype[1:200, 2]
calculate_phi(example_prediction_matrix, y_training, scale = "metric")

# Model-based stability (psi): compare repeated test predictions with the
# model's out-of-sample prediction space.
calculate_psi(
  example_prediction_matrix,
  example_prediction_space,
  scale = "metric"
)
```

The result is a list with class `prediction_stability` containing
`prediction_stability`, `description`, `observed_instability`,
`expected_instability` and `object_stability`. The first four fields describe the
aggregate result; `object_stability` is a named vector with one stability value
per row of the prediction matrix (`NA` for excluded objects, and for non-excluded
objects whose stability is undefined). In degenerate zero-expected-instability
cases, the aggregate is not necessarily the mean of `object_stability`. Printing
the object shows the aggregate values; use `$` to extract a field.

## `phi` versus `psi`

Both measures are defined as `1 - observed instability / expected instability`.
They differ in the reference distribution used for the expected instability:

- **`calculate_phi()`** uses the training responses. It asks how unstable the
  predictions are relative to the variability the model could have learned from.
- **`calculate_psi()`** uses the model's out-of-sample predictions for the
  training objects (for example OOB or cross-validated predictions). It asks how
  unstable the predictions are relative to the model's own predictive
  distribution.

A value of 1 means perfectly stable predictions, 0 means as unstable as the
reference, and negative values mean more unstable than the reference. `NA`
indicates that stability is undefined (for example when the expected instability
is zero but the observed instability is not).

## Supported scales

- `"metric"`: numeric predictions; instability is a variance.
- `"categorical"`: unordered labels; instability is the probability that two distinct repeated predictions differ, an unbiased estimator of the Gini impurity.
- `"ordinal"`: ordered labels; `ordinal_levels` must give at least two unique,
  non-missing levels in their correct order. The distance between levels
  accounts for their ordinal separation and the reference frequencies.

`scale` must be exactly one of these three values. Missing predictions (`NA`)
are ignored within each object. An object with fewer than two non-missing
predictions is excluded, with a warning, and the expected `NA` remains in
`object_stability`. Numeric `Inf`, `-Inf` and `NaN` in `prediction_matrix` are
rejected. For `phi`, `training_observations` must be a vector; matrices and data
frames are not accepted.

## Datasets

- `phenotype`, `genotype`: simulated maize breeding trial data with phenotypic
  and SNP marker information.
- `example_prediction_matrix`, `example_prediction_space`: precomputed
  prediction matrices from repeated random forest fits on the maize data.

## Documentation

```r
?calculate_phi
?calculate_psi
browseVignettes("APS")
```

## Citation

```r
citation("APS")
```

The methods are described in:

> Lange, T. M., Schmitt, A. O., & Heinrich, F. A General Framework for Stability
> Assessment of Non-Deterministic Prediction Models. Preprint.
> <https://doi.org/10.21203/rs.3.rs-10317283/v1>

## License

GPL (>= 2)
