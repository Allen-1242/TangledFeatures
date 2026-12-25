# Correlation

``` r

library(TangledFeatures)
```

## Introduction

We attempt to link similar features on the basis of correlation.
TangledFeatures automatically detects the type of correlation needed
between two features. We currently generate the correlations between
numeric, unordered categorical variables and ordered categorical
variables You can set the correlation type based upon the data set you
have within the package.

You can also generate the correlation heat map for the entire data set
as well as the interconnected network graph

## Correlation types

- Numeric-to-Numeric: Set by the `cor1` metric. It defaults to Pearson
  correlation
- Numeric-to-Factor(Unordered): Set by the `cor2` metric. It defaults to
  eta, the correlation ratio
- Factor(Unordered)-to-Factor(Unordered): Set by the `cor3` metric. It
  defaults to Cramer’s V
- Factor(Unordered)-to-Factor(Ordered): Set by the `cor3` metric. It
  defaults to Cramer’s V
- Numeric-to-Factor(Ordered): Set by the `cor_ordered` metric. It
  defaults to Spearman correlation
- Factor(Ordered)-to-Factor(Ordered): Set by the `cor_ordered` metric.
  It defaults to Spearman correlation

## Correlation Visualization

Set plot = TRUE in the initial function

We can generate the heat map from the final TangledFeatures object

``` r

plot_obj <- TangledFeatures(Data, Y_var, plot = TRUE)$Correlation_heatmap
plot(plot_obj)
```

We can generate the interconnected graph as well

``` r

plot_obj <- TangledFeatures(Data, Y_var, plot = TRUE)$Graph_plot
plot(plot_obj)
```
