# Generalized Correlation function

Picks a correlation metric for each pair of features based on their
types. Characters are treated as unordered factors. Cramer's V and eta
measure strength only, so they are never negative. Both are bias
corrected, so that features with many categories do not look related by
chance.

## Usage

``` r
GeneralCor(
  df,
  cor1 = "pearson",
  cor2 = "eta",
  cor3 = "cramersV",
  cor_ordered = "spearman"
)
```

## Arguments

- df:

  The imported Data Frame

- cor1:

  The correlation metric between two continuous features. Defaults to
  pearson

- cor2:

  The correlation metric between one unordered categorical feature and
  one continuous feature. Defaults to eta, the correlation ratio

- cor3:

  The correlation metric between two categorical features, at least one
  of them unordered. Defaults to cramersV

- cor_ordered:

  The correlation metric between an ordered feature and another ordered
  or continuous feature. Defaults to spearman

## Value

Returns a correlation matrix containing the correlation values between
the features

## Examples

``` r
GeneralCor(df = TangledFeatures::Advertisement)
#>                   TV      Radio  Newspaper     Sales
#> TV        1.00000000 0.05480866 0.05664787 0.7822244
#> Radio     0.05480866 1.00000000 0.35410375 0.5762226
#> Newspaper 0.05664787 0.35410375 1.00000000 0.2282990
#> Sales     0.78222442 0.57622257 0.22829903 1.0000000
```
