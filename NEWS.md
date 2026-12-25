# TangledFeatures 0.2.0

* `TangledFeatures()` no longer uses the dependent variable as a predictor, so
  it can no longer appear in `Final_Variables`.
* The default `corr_cutoff` is now 0.85 instead of 0.7.
* Categorical features are kept whole in `TangledFeatures()` instead of being
  turned into dummy columns. `DataCleaning()` gains a `dummies` argument.
* `GeneralCor()` now defaults to the correlation ratio (`eta`) between
  categorical and continuous features and to Cramer's V (`cramersV`) between
  categorical features. The new `cor_ordered` argument sets the metric for
  ordered features.

# TangledFeatures 0.1.1
* Minor spelling changes

# TangledFeatures 0.1.0

* Initial commit.
