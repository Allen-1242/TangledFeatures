# The main TangledFeatures function

Groups highly correlated features, keeps the most important feature of
each group, and returns the features that cover most of the Random
Forest importance. Categorical features are kept whole, they are not
turned into dummy columns.

## Usage

``` r
TangledFeatures(
  Data,
  Y_var,
  Focus_variables = list(),
  corr_cutoff = 0.85,
  RF_coverage = 0.95,
  plot = FALSE,
  fast_calculation = FALSE,
  cor1 = "pearson",
  cor2 = "eta",
  cor3 = "cramersV",
  cor_ordered = "spearman"
)
```

## Arguments

- Data:

  The imported Data Frame

- Y_var:

  The dependent variable

- Focus_variables:

  The list of variables that you wish to give a certain bias to in the
  correlation matrix

- corr_cutoff:

  The correlation cutoff variable. Defaults to 0.85

- RF_coverage:

  The Random Forest coverage of explainable. Defaults to 95 percent

- plot:

  Return if plotting is to be done. Binary True or False

- fast_calculation:

  Returns variable list without many Random Forest iterations by simply
  picking a variable from a correlated group

- cor1:

  The correlation metric between two continuous features. Defaults to
  pearson correlation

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

Returns a list of variables that are ready for future modelling, along
with other metrics

## Examples

``` r
TangledFeatures(Data = TangledFeatures::Advertisement, Y_var = 'Sales')
#> $Final_Variables
#> [1] "tv"    "radio"
#> 
#> $Variable_groups
#> NULL
#> 
#> $Correlation_heatmap
#> NULL
#> 
#> $Graph_plot
#> NULL
#> 
```
