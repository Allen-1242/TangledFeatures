# Datasets ---------------------------------------------------------------------

#' Housing prices dataset
#' @name Housing_Prices_dataset
#' @keywords datasets
NULL

#' Advertisement dataset
#' @name Advertisement
#' @keywords datasets
NULL


# Data cleaning ----------------------------------------------------------------

#' Automatic Data Cleaning
#'
#' Cleans the column names and replaces missing values with 0. With
#' `dummies = TRUE`, ordered factors are encoded as numbers and unordered factors
#' are expanded into dummy columns. The dependent variable is never expanded, so
#' it can be used for classification.
#'
#' @param Data The imported Data Frame
#' @param Y_var The dependent variable
#' @param dummies Whether to turn factors into numeric columns. If FALSE, factors
#'   and ordered factors are kept as they are. Defaults to TRUE
#'
#' @return A list with the cleaned data (`Cleaned_Data`) and the cleaned name of
#'   the dependent variable (`New_Dependent`).
#' @examples
#' DataCleaning(Data = TangledFeatures::Housing_Prices_dataset, Y_var = 'SalePrice')
#'
#' @importFrom data.table := .SD
#' @export
DataCleaning <- function(Data, Y_var, dummies = TRUE) {
  if (!is.data.frame(Data)) {
    stop("Value needs to be a data frame or data table")
  }
  if (length(Y_var) != 1 || !(Y_var %in% colnames(Data))) {
    stop("Y_var needs to be the name of a single column in Data")
  }

  Data <- data.table::as.data.table(Data)

  # Cleaning changes the names but not the positions, so track Y_var by position
  y_pos <- which(colnames(Data) == Y_var)
  names(Data) <- make.names(names(Data), unique = TRUE)
  Data <- janitor::clean_names(Data)
  new_y_var <- colnames(Data)[y_pos]

  for (j in seq_along(Data)) {
    # An ordered dependent variable is always modelled as a number
    encode_ordered <- dummies || j == y_pos
    data.table::set(Data, j = j, value = clean_column(Data[[j]], encode_ordered))
  }

  # Replace unordered factors with dummy columns, except the dependent variable
  factor_cols <- setdiff(names(which(vapply(Data, is.factor, logical(1)))), new_y_var)
  if (dummies && length(factor_cols) > 0) {
    Data <- fastDummies::dummy_cols(Data, select_columns = factor_cols)
    Data[, (factor_cols) := NULL]
  }

  # Dummy column names contain raw factor levels, so clean the names again
  Data <- janitor::clean_names(Data)

  is_whole <- vapply(Data, inherits, logical(1), what = c("integer", "logical"))
  whole_cols <- names(which(is_whole))
  if (length(whole_cols) > 0) {
    Data[, (whole_cols) := lapply(.SD, as.numeric), .SDcols = whole_cols]
  }

  list('Cleaned_Data' = Data, 'New_Dependent' = new_y_var)
}

#' Fill missing values with 0 and encode a single column
#'
#' Ordered factors become numeric, following their declared level order, or keep
#' their type with '0' as an extra lowest level for missing values. Characters become factors. Other types only have their missing values filled.
#' @noRd
clean_column <- function(x, encode_ordered) {
  if (is.ordered(x) && encode_ordered) {
    x <- as.numeric(x)
  }

  missing <- which(is.na(x))

  if (is.factor(x)) {
    if (length(missing) == 0) return(x)
    # '0' has to exist as a level before it can be used
    ordered <- is.ordered(x)
    all_levels <- if (ordered) union('0', levels(x)) else union(levels(x), '0')
    x <- as.character(x)
    x[missing] <- '0'
    return(factor(x, levels = all_levels, ordered = ordered))
  }

  if (is.character(x)) {
    x[missing] <- '0'
    return(as.factor(x))
  }

  if (length(missing) > 0) x[missing] <- 0
  x
}


# Correlation ------------------------------------------------------------------

#' Generalized Correlation function
#'
#' Picks a correlation metric for each pair of features based on their types.
#' Characters are treated as unordered factors. Cramer's V and eta measure
#' strength only, so they are never negative. Both are bias corrected, so that
#' features with many categories do not look related by chance.
#'
#' @param df The imported Data Frame
#' @param cor1 The correlation metric between two continuous features. Defaults to pearson
#' @param cor2 The correlation metric between one unordered categorical feature and one continuous feature. Defaults to eta, the correlation ratio
#' @param cor3 The correlation metric between two categorical features, at least one of them unordered. Defaults to cramersV
#' @param cor_ordered The correlation metric between an ordered feature and another ordered or continuous feature. Defaults to spearman
#'
#' @return Returns a correlation matrix containing the correlation values between the features
#' @examples
#' GeneralCor(df = TangledFeatures::Advertisement)
#'
#' @export
GeneralCor <- function(df, cor1 = 'pearson', cor2 = 'eta', cor3 = 'cramersV',
                       cor_ordered = 'spearman') {
  df <- as.data.frame(df)
  df[] <- lapply(df, function(x) {
    if (is.character(x)) as.factor(x) else if (is.logical(x)) as.numeric(x) else x
  })
  types <- vapply(df, feature_type, character(1))

  many_levels <- types == 'factor' & vapply(df, nlevels, integer(1)) > 2
  if (any(many_levels) && !(cor2 == 'eta' && cor3 == 'cramersV')) {
    warning('Metrics other than eta and cramersV depend on the arbitrary level order of ',
            'unordered factors: ', paste(names(df)[many_levels], collapse = ', '),
            call. = FALSE)
  }

  # The matrix is symmetric, so each pair is only calculated once
  corrmat <- diag(1, nrow = ncol(df))
  dimnames(corrmat) <- list(colnames(df), colnames(df))
  for (i in seq_len(ncol(df))) {
    for (j in seq_len(i - 1)) {
      method <- cor_method(types[c(j, i)], cor1, cor2, cor3, cor_ordered)
      corrmat[i, j] <- corrmat[j, i] <- pair_cor(df[[j]], df[[i]], method)
    }
  }

  corrmat
}

#' Broad type of a feature, which decides the correlation metric used
#' @noRd
feature_type <- function(x) {
  if (is.ordered(x)) return('ordered')
  if (is.factor(x)) return('factor')
  if (is.numeric(x)) return('numeric')
  'other'
}

#' Correlation metric for a pair of feature types, NA if none is defined
#' @noRd
cor_method <- function(pair, cor1, cor2, cor3, cor_ordered) {
  # No correlation is defined for other types, such as dates
  if (any(pair == 'other')) return(NA_character_)

  if (all(pair == 'numeric')) return(cor1)
  if (setequal(pair, c('numeric', 'factor'))) return(cor2)
  if (any(pair == 'factor')) return(cor3)
  cor_ordered
}

#' Correlation between two features, NA if it is not defined
#' @noRd
pair_cor <- function(x, y, method) {
  if (identical(x, y)) return(1)
  if (is.na(method)) return(NA_real_)

  complete <- !is.na(x) & !is.na(y)
  x <- x[complete]
  y <- y[complete]
  # A constant feature has no correlation with anything
  if (length(unique(x)) < 2 || length(unique(y)) < 2) return(NA_real_)

  if (method == 'cramersV') return(cramers_v(x, y))
  if (method == 'eta') return(if (is.factor(x)) eta(y, x) else eta(x, y))
  if (method %in% c('pearson', 'spearman', 'kendall')) {
    return(stats::cor(as.numeric(x), as.numeric(y), method = method))
  }

  if (method == 'PointBiserial') method <- 'pointbiserial'
  res <- correlation::cor_test(data.frame(x, y), x = 'x', y = 'y', method = method)
  # The coefficient column is named after the method: r, rho or tau
  coef_col <- intersect(c('r', 'rho', 'tau'), names(res))[1]
  as.numeric(res[[coef_col]])
}

#' Bias corrected Cramer's V between two categorical features (Bergsma, 2013)
#' @noRd
cramers_v <- function(x, y) {
  observed <- table(droplevels(as.factor(x)), droplevels(as.factor(y)))
  n <- sum(observed)
  size <- dim(observed)

  expected <- outer(rowSums(observed), colSums(observed)) / n
  phi2 <- sum((observed - expected)^2 / expected) / n

  phi2 <- max(0, phi2 - prod(size - 1) / (n - 1))
  size <- size - (size - 1)^2 / (n - 1)
  # Not defined when nearly every row has its own category, such as an ID
  if (min(size) - 1 < 1e-8) return(NA_real_)

  min(1, sqrt(phi2 / (min(size) - 1)))
}

#' Bias corrected correlation ratio between a number and a categorical feature
#'
#' This is the square root of the adjusted R squared of `value ~ group`.
#' @noRd
eta <- function(value, group) {
  group <- droplevels(as.factor(group))
  n <- length(value)
  if (n <= nlevels(group)) return(NA_real_)

  within <- sum((value - stats::ave(value, group))^2)
  total <- sum((value - mean(value))^2)
  sqrt(max(0, 1 - (within / total) * (n - 1) / (n - nlevels(group))))
}


# Feature selection ------------------------------------------------------------

#' The main TangledFeatures function
#'
#' Groups highly correlated features, keeps the most important feature of each
#' group, and returns the features that cover most of the Random Forest
#' importance. Categorical features are kept whole, they are not turned into
#' dummy columns.
#'
#' @param Data The imported Data Frame
#' @param Y_var The dependent variable
#' @param Focus_variables The list of variables that you wish to give a certain bias to in the correlation matrix
#' @param corr_cutoff The correlation cutoff variable. Defaults to 0.85
#' @param RF_coverage The Random Forest coverage of explainable. Defaults to 95 percent
#' @param plot Return if plotting is to be done. Binary True or False
#' @param fast_calculation Returns variable list without many Random Forest iterations by simply picking a variable from a correlated group
#' @param cor1 The correlation metric between two continuous features. Defaults to pearson correlation
#' @param cor2 The correlation metric between one unordered categorical feature and one continuous feature. Defaults to eta, the correlation ratio
#' @param cor3 The correlation metric between two categorical features, at least one of them unordered. Defaults to cramersV
#' @param cor_ordered The correlation metric between an ordered feature and another ordered or continuous feature. Defaults to spearman
#'
#' @return Returns a list of variables that are ready for future modelling, along with other metrics
#' @examples
#' TangledFeatures(Data = TangledFeatures::Advertisement, Y_var = 'Sales')
#'
#' @importFrom methods as
#' @importFrom stats as.formula
#' @export
TangledFeatures <- function(Data, Y_var, Focus_variables = list(), corr_cutoff = 0.85,
                            RF_coverage = 0.95, plot = FALSE, fast_calculation = FALSE,
                            cor1 = 'pearson', cor2 = 'eta', cor3 = 'cramersV',
                            cor_ordered = 'spearman') {
  raw_names <- colnames(Data)

  cleaned <- DataCleaning(Data, Y_var = Y_var, dummies = FALSE)
  Data <- cleaned$Cleaned_Data
  Y_var <- cleaned$New_Dependent

  Focus_variables <- clean_focus_names(Focus_variables, raw_names, colnames(Data))

  cor_matrix <- GeneralCor(Data[, -Y_var, with = FALSE], cor1 = cor1, cor2 = cor2,
                           cor3 = cor3, cor_ordered = cor_ordered)
  cor_pairs <- correlated_pairs(cor_matrix, corr_cutoff)

  var_groups <- NULL
  heatmap <- NULL
  graph_plot <- NULL

  if (nrow(cor_pairs) > 0) {
    connects <- pair_connections(cor_pairs)
    var_groups <- group_pairs(cor_pairs, connects)

    # Taken before the focus variables shrink the groups
    uncorrelated <- setdiff(colnames(Data), unlist(var_groups)) # Includes Y_var
    var_groups <- lapply(var_groups, keep_focus, Focus_variables)

    combos <- sample_combinations(var_groups, fast_calculation)
    importance <- average_importance(Data, Y_var, uncorrelated, combos)
    kept <- drop_weaker_variables(importance, var_groups)
    Data <- Data[, c(kept, Y_var), with = FALSE]

    if (plot) {
      heatmap <- plot_heatmap(cor_pairs)
      graph_plot <- igraph::graph_from_adjacency_matrix(as.matrix(connects))
    }
  }

  final_variables <- select_by_coverage(rf_importance(Data, Y_var), RF_coverage)

  list('Final_Variables' = final_variables, 'Variable_groups' = var_groups,
       'Correlation_heatmap' = heatmap, 'Graph_plot' = graph_plot)
}

#' Map focus variables given with their original names to the cleaned names
#' @noRd
clean_focus_names <- function(focus, raw_names, clean_names) {
  focus <- as.character(unlist(focus))
  raw_pos <- match(focus, raw_names)
  mapped <- janitor::make_clean_names(make.names(raw_names, unique = TRUE))[raw_pos]
  focus <- ifelse(is.na(raw_pos), focus, mapped)

  not_found <- setdiff(focus, clean_names)
  if (length(not_found) > 0) {
    warning('Focus variables not found after cleaning: ', paste(not_found, collapse = ', '),
            call. = FALSE)
  }

  focus
}

#' Pairs of variables with an absolute correlation of at least `cutoff`
#' @noRd
correlated_pairs <- function(cor_matrix, cutoff) {
  # Comparisons with NA are dropped by which()
  keep <- which(upper.tri(cor_matrix) & abs(cor_matrix) >= cutoff, arr.ind = TRUE)

  data.frame(
    var1 = rownames(cor_matrix)[keep[, 'row']],
    var2 = colnames(cor_matrix)[keep[, 'col']],
    value = cor_matrix[keep]
  )
}

#' Pair by pair matrix, TRUE where two pairs share a variable
#' @noRd
pair_connections <- function(cor_pairs) {
  variables <- factor(c(cor_pairs$var1, cor_pairs$var2))
  pair_id <- rep(seq_len(nrow(cor_pairs)), times = 2)

  incidence <- Matrix::sparseMatrix(i = pair_id, j = as.integer(variables), x = TRUE)
  Matrix::tcrossprod(incidence, boolArith = TRUE)
}

#' Groups of variables that are linked through a chain of correlated pairs
#' @noRd
group_pairs <- function(cor_pairs, connects) {
  graph <- igraph::graph_from_adjacency_matrix(as(connects, "lMatrix"))
  membership <- igraph::components(graph)$membership

  lapply(split(cor_pairs, membership), function(pairs) {
    sort(unique(c(pairs$var1, pairs$var2)))
  })
}

#' Reduce a group to its first focus variable, if it has any
#' @noRd
keep_focus <- function(group, focus) {
  focus_in_group <- intersect(focus, group)
  if (length(focus_in_group) > 0) focus_in_group[1] else group
}

#' Combinations with one variable from each group
#'
#' The fast version is a single combination of the first variable of each group.
#' Otherwise each variable is forced into `min_draws` random combinations.
#' @noRd
sample_combinations <- function(var_groups, fast_calculation, min_draws = 5) {
  if (fast_calculation) {
    return(list(vapply(var_groups, `[`, character(1), 1)))
  }

  combos <- list()
  for (g in seq_along(var_groups)) {
    for (forced_var in var_groups[[g]]) {
      draws <- replicate(min_draws, {
        combo <- vapply(var_groups, sample, character(1), size = 1)
        combo[g] <- forced_var
        combo
      }, simplify = FALSE)
      combos <- c(combos, draws)
    }
  }

  combos
}

#' Permutation importance of each variable from a single Random Forest
#' @noRd
rf_importance <- function(Data, Y_var) {
  n_features <- ncol(Data) - 1
  rf <- ranger::ranger(as.formula(paste(Y_var, '~ .')), data = Data,
                       mtry = max(1, floor(n_features / 3)), importance = 'permutation',
                       # Sorts categories by outcome instead of by level order
                       respect.unordered.factors = 'order')
  rf$variable.importance
}

#' Average importance of each variable over the forests it was part of
#' @noRd
average_importance <- function(Data, Y_var, uncorrelated, combos) {
  runs <- lapply(seq_along(combos), function(i) {
    message("Running RF ", i, " of ", length(combos))
    rf_importance(Data[, c(uncorrelated, combos[[i]]), with = FALSE], Y_var)
  })

  runs <- unlist(runs)
  # Explicit levels keep the variables in order of appearance
  variables <- factor(names(runs), levels = unique(names(runs)))
  vapply(split(unname(runs), variables), mean, numeric(1), na.rm = TRUE)
}

#' Names of all variables except those beaten by another one in their group
#' @noRd
drop_weaker_variables <- function(importance, var_groups) {
  weaker <- lapply(var_groups, function(group) {
    group_importance <- importance[names(importance) %in% group]
    setdiff(group, names(which.max(group_importance)))
  })

  setdiff(names(importance), unlist(weaker))
}

#' Most important variables that together reach the requested coverage
#' @noRd
select_by_coverage <- function(importance, coverage) {
  importance <- importance[which(importance >= 0)]
  importance <- importance[order(-importance)]

  if (sum(importance) <= 0) {
    warning('No variable has a positive importance, returning no final variables',
            call. = FALSE)
    return(character(0))
  }

  cumulative <- cumsum(importance) / sum(importance)
  n_keep <- which(cumulative >= coverage)[1]
  if (is.na(n_keep)) n_keep <- length(importance) # Rounding can miss a coverage of 1

  names(importance)[seq_len(n_keep)]
}

#' Heatmap of the correlated pairs
#' @noRd
plot_heatmap <- function(cor_pairs) {
  var1 <- var2 <- value <- NULL # Avoids R CMD check notes about aes()

  ggplot2::ggplot(cor_pairs, ggplot2::aes(var1, var2, fill = value)) +
    ggplot2::geom_tile(color = NA) +
    ggplot2::scale_fill_gradient2(low = "purple", high = "red", mid = "white",
                                  midpoint = 0, limits = c(-1, 1),
                                  space = "Lab", name = "Correlation") +
    ggplot2::theme_minimal() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, vjust = 1,
                                                       size = 12, hjust = 1)) +
    ggplot2::coord_fixed()
}
