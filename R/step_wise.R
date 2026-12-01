#' @title Step Wise Selection Method
#' @author Girish Pulinkala
#' @description Does step-wise selection to select the best and accurate model
#' @import R.ROSETTA
#' @import data.table
#' @import tibble
#' @import stringr
#' @import grid
#' @import dplyr
#' @import ggplot2
#'
#' @param data decision table used in the training
#' @param iterations A rule set that was generated using the training set
#' @param reducer A character containing name of reducer method: Johnson or Genetic. Default is Johnson.
#' @param discrete Logical. Set TRUE for discrete data. Default is FALSE.
#' @param discreteMethod A character containing discretization method: EqualFrequency, MDL, Naive, SemiNaive or BROrthogonal. Default is EqualFrequency.
#' @param discreteParam A vector containing discretization parameters. May be of different length and values. See examples.
#' @param discreteMask Logical. Set FALSE to disable discretization mask. Default is TRUE.
#' @param cvNum A numeric value of the cross-validation number. Default is 10.
#' @param JohnsonParam A vector containing Johnson reducer parameters.
#' @param GeneticParam A vector containing Genetic reducer parameters. description
#'
#' @examples
#' # example code
#' # df<-fread('../path/to/decision_table)
#' # result<- step_wise(df, reducer='Johnson,discrete=FALSE)
#' # print(result[[2]])

step_wise <- function(data, step = 5, reducer = 'Johnson', discrete = FALSE, discreteMethod = 'EqualFrequency',
                      cvNum = 10, ruleFiltration = TRUE, discreteParam = 3,
                      JohnsonParam = list(Modulo = TRUE, BRT = FALSE, BRTprec = 0.9, Precompute = FALSE, Approximate = TRUE, Fraction = 0.95),
                      GeneticParam = list(Modulo = TRUE, BRT = FALSE, BRTprec = 0.9, Precompute = FALSE, Approximate = TRUE, Fraction = 0.95, Algorithm = "Simple")) {
  
  data <- as.data.frame(data)
  col_size <- ncol(data) - 1
  decision_var <- names(data)[ncol(data)]
  data[[decision_var]] <- factor(data[[decision_var]])
  decision_roc <- levels(data[[decision_var]])[1]
  
  feature_counts <- unique(c(seq(min(10, col_size), col_size, by = step), col_size))
  
  best_acc <- -Inf
  ros_max <- NULL
  data_max <- NULL
  recal <- NULL
  results <- list()
  
  for (n in feature_counts) {
    trim_data <- data[, c(seq_len(n), ncol(data)), drop = FALSE]
    
    ros <- R.ROSETTA::rosetta(trim_data,
                              reducerDiscernibility = 'Object',
                              roc = TRUE,
                              clroc = decision_roc,
                              fallBackClass = decision_roc,
                              discrete = discrete,
                              discreteMethod = discreteMethod,
                              discreteParam = discreteParam,
                              reducer = reducer,
                              ruleFiltration = ruleFiltration,
                              cvNum = cvNum,
                              JohnsonParam = JohnsonParam,
                              GeneticParam = GeneticParam)
    
    acc <- ros$quality$accuracyMean
    
    if (acc > best_acc) {
      best_acc <- acc
      ros_max <- ros
      data_max <- trim_data
      recal <- R.ROSETTA::recalculateRules(trim_data, ros$main, discrete = discrete)
    }
    
    results[[length(results) + 1]] <- data.frame(Nof = n,
                                                 RBM_accuracy = acc,
                                                 RBM_AUC_mean = ros$quality$ROC.AUC.MEAN)
  }
  
  results <- do.call(rbind, results)
  
  step_wise_plot <- ggplot2::ggplot(results) +
    ggplot2::geom_point(ggplot2::aes(Nof, RBM_accuracy, shape = 'meanAccuracy', color = 'meanAccuracy'), size = 5, show.legend = TRUE) +
    ggplot2::geom_point(ggplot2::aes(Nof, RBM_AUC_mean, shape = 'meanROC', color = 'meanROC'), size = 5, show.legend = TRUE) +
    ggplot2::scale_x_continuous(breaks = results$Nof) +
    ggplot2::scale_y_continuous(breaks = seq(0, 1, 0.1)) +
    ggplot2::expand_limits(x = 10, y = 0) +
    ggplot2::scale_shape_manual(values = c("meanAccuracy" = 3, "meanROC" = 4)) +
    ggplot2::scale_color_manual(values = c("meanAccuracy" = "black", "meanROC" = "red")) +
    ggplot2::labs(x = 'Number of top features selected ', y = 'Value', shape = 'Metric', color = 'Metric') +
    ggplot2::ggtitle('Step-wise Selection_Model') +
    ggplot2::theme_minimal() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(family = 'sans', face = 'plain', colour = 'black', size = 12),
                   axis.text.y = ggplot2::element_text(family = 'sans', face = 'plain', colour = 'black', size = 12),
                   axis.title.x = ggplot2::element_text(family = 'sans', face = 'plain', colour = 'black', size = 12),
                   axis.title.y = ggplot2::element_text(family = 'sans', face = 'plain', colour = 'black', size = 12),
                   panel.border = ggplot2::element_blank(),
                   panel.grid.major = ggplot2::element_blank(),
                   panel.grid.minor = ggplot2::element_blank(),
                   axis.line = ggplot2::element_line(colour = "black"))
  
  print(step_wise_plot)
  
  return(list(data_max, ros_max, recal, step_wise_plot))
}

boost_check_case <- function(mcfs_result, col_size) {
  cutoff <- mcfs_result$cutoff_value[1]
  
  if (cutoff < 10) {
    message('Significant features from MCFS less than 10')
    message('Boosting Features will be done in order of significance from MCFS')
    if (col_size > 500) {
      case_num <- 2
      message('Upto 500 features')
    } else {
      case_num <- 1
      message('Upto number of features present in data')
    }
  } else if (cutoff >= 10 & cutoff < 100) {
    message('Significant features from MCFS between 10 and 100')
    message('Boosting Features will be done in order of significance from MCFS')
    if (col_size > 500) {
      case_num <- 4
      message('Upto 500 features')
    } else {
      case_num <- 3
      message('Upto number of features present in data')
    }
  } else {
    message('Significant features from MCFS 100 or more')
    message('Boosting Features will not be done')
    case_num <- 5
  }
  
  return(case_num)
}

select_cols_boost <- function(boost_case_num, col_size, mcfs_result) {
  attrs <- mcfs_result$RI[['attribute']]
  
  if (boost_case_num == 1 | boost_case_num == 3) {
    cols <- head(attrs, col_size - 1)
  } else if (boost_case_num == 2 | boost_case_num == 4) {
    cols <- head(attrs, 500)
  } else if (boost_case_num == 5) {
    cols <- head(attrs, mcfs_result$cutoff_value[1])
  } else {
    stop("boost_case_num must be an integer from 1 to 5")
  }
  
  return(cols)
}


