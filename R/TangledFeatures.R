#Loading the example dataset

#' Housing prices dataset
#' @name Housing_Prices_dataset
#' @keywords datasets
NULL

#' Advertisement dataset
#' @name Advertisement
#' @keywords datasets
NULL

#' Automatic Data Cleaning
#'
#' @param Data The imported Data Frame
#' @param Y_var The dependent variable
#'
#' @return The cleaned data.
#' @examples
#' DataCleaning(Data = TangledFeatures::Housing_Prices_dataset,  Y_var = 'SalePrice')

#' @importFrom data.table :=
#' @importFrom data.table .SD
#' @export
#'

DataCleaning <- function(Data, Y_var)
{
  #Ordinal Encoding function
  encode_ordinal <- function(x) {
    #Use the declared level order, not the order of appearance. NA is encoded as 0
    x <- as.numeric(x)
    x[is.na(x)] <- 0
    x
  }

  if(!is.data.frame(Data)) stop("Value needs to be a data frame or data table")

  if(length(Y_var) != 1 || !(Y_var %in% colnames(Data))) stop("Y_var needs to be the name of a single column in Data")

  #Coerce to data table
  Data <- data.table::as.data.table(Data)

  #Storing column position for the dependent variable to see if it has changed
  Y_var_pos <- which(colnames(Data) == Y_var)

  #Remove unclean names
  names(Data) <- make.names(names(Data), unique=TRUE)
  Data <- janitor::clean_names(Data)

  #Storing the new column dependent value
  New_Yvar <- colnames(Data)[Y_var_pos]

  #Fill NA with 0. Factors need the level to exist first, ordered factors are handled while encoding
  for(i in seq(ncol(Data)))
  {
    na_rows <- which(is.na(Data[[i]]))
    if(length(na_rows) == 0 || is.ordered(Data[[i]])) next

    if(is.factor(Data[[i]]))
    {
      filled <- as.character(Data[[i]])
      filled[na_rows] <- '0'
      data.table::set(Data, j = i, value = factor(filled, levels = union(levels(Data[[i]]), '0')))
    }else
    {
      data.table::set(Data, i = na_rows, j = i, value = if(is.character(Data[[i]])) '0' else 0)
    }
  }

  #Make all characters factors
  changeCols_char <- colnames(Data)[vapply(Data, is.character, logical(1))]
  if(length(changeCols_char) != 0)
  {
    Data[,(changeCols_char):= lapply(.SD, as.factor), .SDcols = changeCols_char]
  }

  #If there is a order to it, use ordinal encoding
  for(i in seq(ncol(Data)))
  {
    if(is.ordered(Data[[i]]))
    {
      data.table::set(Data, j = i, value = encode_ordinal(Data[[i]]))
    }
  }

  #Dummy creation of columns that are unordered factors, dropping the originals
  #The dependent variable is left as a factor so that it can be used for classification
  dummy_cols <- setdiff(colnames(Data)[vapply(Data, is.factor, logical(1))], New_Yvar)
  if(length(dummy_cols) != 0)
  {
    Data <- fastDummies::dummy_cols(Data, select_columns = dummy_cols)
    Data[, (dummy_cols) := NULL]
  }

  Data <- janitor::clean_names(Data)

  #Coerce to numeric data type
  changeCols_num <- colnames(Data)[vapply(Data, function(x) class(x)[1] %in% c('integer', 'logical'), logical(1))]
  if(length(changeCols_num) != 0)
  {
    Data[,(changeCols_num):= lapply(.SD, as.numeric), .SDcols = changeCols_num]
  }

  #numeric type creation of ordered factor columns
  Data_Results <- list('Cleaned_Data' = Data, 'New_Dependent' = New_Yvar)

  return(Data_Results)
}

#' Generalized Correlation function
#'
#' @param df The imported Data Frame
#' @param cor1 The correlation metric between two continuous features. Defaults to pearson
#' @param cor2 The correlation metric between one unordered categorical feature and one continuous feature, or between two ordered features. Defaults to polychoric
#' @param cor3 The correlation metric between two categorical features, or between an ordered feature and a continuous or unordered one. Defaults to spearman
#' @return Returns a correlation matrix containing the correlation values between the features

#' @examples
#' GeneralCor(df = TangledFeatures::Advertisement)
#' @export
#'

GeneralCor <- function(df, cor1 = 'pearson', cor2 = 'polychoric', cor3 = 'spearman')
{
  #Broad type of each feature, this decides which correlation metric is used
  get_type <- function(x)
  {
    if(is.ordered(x)) return('ordered')
    if(is.factor(x) || is.character(x)) return('factor')
    if(is.numeric(x) || is.logical(x)) return('numeric')
    return('other')
  }

  df <- as.data.frame(df)
  is_char <- vapply(df, is.character, logical(1))
  df[is_char] <- lapply(df[is_char], as.factor)
  is_logical <- vapply(df, is.logical, logical(1))
  df[is_logical] <- lapply(df[is_logical], as.numeric)
  types <- vapply(df, get_type, character(1))

  cor_fun <- function(pos_1, pos_2)
  {
    #Same value , we return 1
    if(identical(df[[pos_1]], df[[pos_2]])) return(1)

    pair <- types[c(pos_1, pos_2)]

    #No correlation is defined for other types, such as dates
    if(any(pair == 'other')) return(NA_real_)

    if(all(pair == 'numeric'))
    {
      method <- cor1
    }else if(all(pair == 'ordered') || setequal(pair, c('numeric', 'factor')))
    {
      method <- cor2
    }else
    {
      method <- cor3
    }

    if(method == 'PointBiserial') method <- 'pointbiserial'

    res <- correlation::cor_test(df, x = names(df)[pos_1], y = names(df)[pos_2], method = method)

    #The coefficient column is named after the method: r, rho or tau
    return(as.numeric(res[[intersect(c('r', 'rho', 'tau'), names(res))[1]]]))
  }

  #Computing the matrix, it is symmetric so each pair is only calculated once
  corrmat <- diag(1, nrow = ncol(df))
  for(i in seq_len(ncol(df)))
  {
    for(j in seq_len(i - 1))
    {
      corrmat[i, j] <- corrmat[j, i] <- cor_fun(j, i)
    }
  }

  rownames(corrmat) <- colnames(df)
  colnames(corrmat) <- colnames(df)

  return(corrmat)
}

#' The main TangledFeatures function
#'
#' @param Data The imported Data Frame
#' @param Y_var The dependent variable
#' @param Focus_variables The list of variables that you wish to give a certain bias to in the correlation matrix
#' @param corr_cutoff The correlation cutoff variable. Defaults to 0.85
#' @param RF_coverage The Random Forest coverage of explainable. Defaults to 95 percent
#' @param plot Return if plotting is to be done. Binary True or False
#' @param fast_calculation Returns variable list without many Random Forest iterations by simply picking a variable from a correlated group
#' @param cor1 The correlation metric between two continuous features. Defaults to pearson correlation
#' @param cor2 The correlation metric between one categorical feature and one continuous feature. Defaults to polychoric correlation
#' @param cor3 The correlation metric between two categorical features. Defaults to spearman correlation
#'
#' @return Returns a list of variables that are ready for future modelling, along with other metrics
#' @examples
#' TangledFeatures(Data = TangledFeatures::Advertisement, Y_var = 'Sales')

#' @importFrom methods as
#' @importFrom stats as.formula
#' @importFrom stats na.omit
#' @importFrom data.table as.data.table
#' @importFrom data.table dcast
#' @importFrom data.table melt
#' @importFrom data.table setDT
#' @importFrom ranger ranger
#' @importFrom igraph graph_from_adjacency_matrix
#' @importFrom ggplot2 aes
#' @importFrom ggplot2 geom_tile
#' @importFrom ggplot2 geom_text
#' @importFrom ggplot2 scale_fill_gradient2
#' @importFrom ggplot2 theme
#' @importFrom ggplot2 element_blank

#' @export
#'
TangledFeatures <- function(Data, Y_var, Focus_variables = list(), corr_cutoff = 0.85, RF_coverage = 0.95, plot = FALSE, fast_calculation = FALSE, cor1 = 'pearson', cor2 = 'polychoric', cor3 = 'spearman')
{
  #ToDo
  #Perform all subletting and initialization here
  #Creating clusters based upon graph theory

  Results <- list()
  var1 <- NULL
  var2 <- NULL
  value <- NULL
  connects <- c()
  heatmap <- NULL
  igraph_plot <- NULL

  #Focus variables can be given with their original names, map them to the cleaned names
  Focus_variables <- as.character(unlist(Focus_variables))
  raw_names <- colnames(Data)

  #Data Cleaning
  DataCleanRes <- DataCleaning(Data, Y_var = Y_var)

  #Updating the values after cleaning
  Y_var <- DataCleanRes$New_Dependent
  Data <- DataCleanRes$Cleaned_Data

  #Note to add all data checks that are needed in the system

  focus_pos <- match(Focus_variables, raw_names)
  clean_focus <- janitor::make_clean_names(make.names(raw_names, unique = TRUE))[focus_pos]
  Focus_variables <- ifelse(is.na(focus_pos), Focus_variables, clean_focus)
  if(any(!Focus_variables %in% colnames(Data)))
  {
    warning('Focus variables not found after cleaning: ', paste(setdiff(Focus_variables, colnames(Data)), collapse = ', '))
  }

  ###Correlation matrix creation
  #Examine this further of course
  cor_matrix <- GeneralCor(Data[, -Y_var, with = FALSE], cor1 = cor1, cor2 = cor2, cor3 = cor3)
  cor_matrix[is.na(cor_matrix)] <- 0

  ut <- upper.tri(cor_matrix)
  pairs_mat_total <- data.frame(
    var1 = rownames(cor_matrix)[row(cor_matrix)[ut]],
    var2 = colnames(cor_matrix)[col(cor_matrix)[ut]],
    value = cor_matrix[ut]
  )

  #Sub-setting values only above threshold values
  pairs_mat <- pairs_mat_total[which(abs(pairs_mat_total$value) >= corr_cutoff & (pairs_mat_total$var1 != pairs_mat_total$var2)),]
  rownames(pairs_mat) <- NULL


  ##Start of Random Forest iterations

  list1 <- list()

  if(dim(pairs_mat)[1] != 0)
  {
    for(j in seq(nrow(pairs_mat)))
    {
      list1[[j]] <- c(pairs_mat[j,1], pairs_mat[j,2])
      list1[[j]] <- sort(list1[[j]])
    }

    i <- rep(seq(length(list1)), lengths(list1))
    j <- factor(unlist(list1))
    tab <- Matrix::sparseMatrix(i = i , j = as.integer(j), x = TRUE, dimnames= list(NULL, levels(j)))
    connects <- Matrix::tcrossprod(tab, boolArith = TRUE)
    group <- igraph::components(igraph::graph_from_adjacency_matrix(as(connects, "lMatrix")))$membership
    var_groups <- tapply(list1, group, function(x) sort(unique(unlist(x))))
    var_groups <- as.list(var_groups)

    #All correlated variables, stored before the focus variables shrink the groups
    grouped_vars <- unlist(var_groups)

    #Condition to extract the focus variables
    for(i in seq(length(var_groups)))
    {
      if(any(var_groups[[i]] %in% Focus_variables))
      {
        if(length(intersect(var_groups[[i]], Focus_variables)) >= 2)
        {
          Intersection <- dplyr::intersect(Focus_variables, var_groups[[i]])
          var_groups[[i]] <- Intersection[1]

          next
        }

        var_groups[[i]] <- dplyr::intersect(Focus_variables, var_groups[[i]])
      }
    }

    # Stratified sampling of variable combinations (each variable appears at least k times)
    k <- 5  # adjust this to control coverage

    combos <- list()
    if(fast_calculation == TRUE)
    {
      #Simply pick the first variable of each group
      combos[[1]] <- vapply(var_groups, function(grp) grp[1], character(1))
    }else
    {
      for (g in seq_along(var_groups))
      {
        vars <- var_groups[[g]]
        for (v in vars) {
          forced <- replicate(k, {
            choice <- sapply(var_groups, function(grp) sample(grp, 1))
            choice[g] <- v  # force this variable into the combo
            choice
          }, simplify = FALSE)
          combos <- append(combos, forced)
        }
      }
    }

    result <- do.call(rbind, combos)
    result <- as.data.frame(result, stringsAsFactors = FALSE)
    rownames(result) <- NULL

    RF_list <- list()

    noncor_columns <- colnames(Data)[! colnames(Data) %in% grouped_vars] #This contains the Y_var variable as well
    Data_nocor <- Data[,noncor_columns, with = FALSE]

    ##Start of the RF, note we need to add multiprocessing here
    for(i in seq(nrow(result)))
    {
      message("Running RF ", i, " of ", nrow(result))
      Data_temp <- cbind(Data_nocor, Data[, unlist(result[i,]), with = FALSE])

      Rf <- ranger::ranger(as.formula(paste(Y_var, '~ .')), data = Data_temp, mtry = max(1, floor((ncol(Data_temp) - 1)/3)), importance = 'permutation')
      RF_list[[i]] <- data.frame(RowName = names(Rf$variable.importance), Rf = unname(Rf$variable.importance))
    }

    # #Average importance of each variable across the iterations it was part of
    Rf_2 <- data.table::rbindlist(RF_list)
    Rf_2 <- Rf_2[, list(Rf = mean(Rf, na.rm = TRUE)), by = 'RowName']

    # #Taking the best variable from each group
    for(bv in seq_along(var_groups))
    {
      comp <- var_groups[[bv]]
      temp <- Rf_2[Rf_2$RowName %in% comp, ]

      keep_var <- temp$RowName[which.max(temp$Rf)]
      rem_var <- setdiff(comp, keep_var)

      #Dropping all values not needed
      Rf_2 <- Rf_2[!(Rf_2$RowName %in% rem_var), ]
    }

    #Keeping only the best variable of each group for the final RF
    temp_var <- c(Rf_2$RowName, Y_var)
    Data_temp <- Data[,temp_var, with = FALSE]

  }else
  {
    var_groups <- NULL
    Data_temp <- Data
  }

  #Fitting the RF without the correlated variables
  #Here let us add RFE in order to run it
  Rf <- ranger(as.formula(paste(Y_var, '~ .')), data = Data_temp, mtry = max(1, floor((ncol(Data_temp) - 1)/3)), importance = 'permutation')
  Rf_2 <- data.frame(Rf$variable.importance)
  Rf_2$Var <- rownames(Rf_2)

  ##Simple 95%optimization

  #To ADD: RFE with cv based methods

  # #Final RF based on RFE , based on num_features or coverage methods
  Rf_2 <- na.omit(Rf_2)
  Rf_2 <- Rf_2[which(Rf_2$Rf.variable.importance  >= 0),]
  Rf_2 <- Rf_2[order(-Rf_2$Rf.variable.importance),]

  if(sum(Rf_2$Rf.variable.importance) > 0)
  {
    x1 <- cumsum(Rf_2$Rf.variable.importance)/sum(Rf_2$Rf.variable.importance)
    temp <- which(x1 >= RF_coverage)[1]
    if(is.na(temp)) temp <- nrow(Rf_2) #Coverage of 1 can be missed due to rounding

    final_variables <- Rf_2[seq_len(temp), "Var"]
  }else
  {
    warning('No variable has a positive importance, returning no final variables')
    final_variables <- character(0)
  }

  ##Plotting function for correlation methods
  if (plot == TRUE)
  {
    if (length(connects) != 0)
    {
      # Heatmap of correlations
      heatmap <- ggplot2::ggplot(pairs_mat, aes(var1, var2, fill = value)) +
        geom_tile(color = NA) +
        scale_fill_gradient2(low = "purple", high = "red", mid = "white",
                             midpoint = 0, limits = c(-1, 1),
                             space = "Lab", name = "Correlation") +
        ggplot2::theme_minimal() +
        theme(axis.text.x = ggplot2::element_text(angle = 45, vjust = 1,
                                         size = 12, hjust = 1)) +
        ggplot2::coord_fixed()

      # Graph object of correlation groups
      igraph_plot <- igraph::graph_from_adjacency_matrix(as.matrix(connects))
    }
  }


  Results <- list('Final_Variables' = final_variables, 'Variable_groups' = var_groups,
                  'Correlation_heatmap' = heatmap,'Graph_plot' = igraph_plot)

  return(Results)

}
