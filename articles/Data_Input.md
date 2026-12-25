# Data_Input

## Introduction

Data is meant to be input as a data frame with the dependent variable
indicated. TangledFeatures will automatically clean columns in
preparation for correlation analysis.

## A list of the changes made:

- Calls the clean_names function from janitor
- Replaces missing values with 0
- Coerce all character columns to factors
- Converts ordered factors to numbers, following their level order
- Creates dummy columns for unordered factor variables, except the
  dependent variable
- Coerce all numeric columns to numeric data types

These are the defaults of
[`DataCleaning()`](https://allen-1242.github.io/TangledFeatures/reference/DataCleaning.md).
The main
[`TangledFeatures()`](https://allen-1242.github.io/TangledFeatures/reference/TangledFeatures.md)
function calls it with `dummies = FALSE`, which keeps categorical
features whole: factors are not split into dummy columns, and ordered
factors keep their order. An ordered dependent variable is always
converted to numbers.
