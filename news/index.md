# Changelog

## TangledFeatures 0.2.0

- [`TangledFeatures()`](https://allen-1242.github.io/TangledFeatures/reference/TangledFeatures.md)
  no longer uses the dependent variable as a predictor, so it can no
  longer appear in `Final_Variables`.
- The default `corr_cutoff` is now 0.85 instead of 0.7.
- Categorical features are kept whole in
  [`TangledFeatures()`](https://allen-1242.github.io/TangledFeatures/reference/TangledFeatures.md)
  instead of being turned into dummy columns.
  [`DataCleaning()`](https://allen-1242.github.io/TangledFeatures/reference/DataCleaning.md)
  gains a `dummies` argument.
- [`GeneralCor()`](https://allen-1242.github.io/TangledFeatures/reference/GeneralCor.md)
  now defaults to the correlation ratio (`eta`) between categorical and
  continuous features and to Cramer’s V (`cramersV`) between categorical
  features. The new `cor_ordered` argument sets the metric for ordered
  features.

## TangledFeatures 0.1.1

CRAN release: 2023-02-14

- Minor spelling changes

## TangledFeatures 0.1.0

- Initial commit.
