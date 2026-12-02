# Sequential Searchs
#' @author Adan M. Rodriguez
#' @author Alfonso Jiménez-Vílchez
#' @author Francisco Aragón Royón
#' @title Sequential Forward Selection
#' @description Generates a search function based on sequential forward selection. This function is called internally within the \code{\link{searchAlgorithm}} function. The SFS method \insertCite{Whitney1971}{FSinR} starts with an empty set of features and add a single feature at each step with a view to improving the evaluation of the set.
#' 
#' @param stopCriterion Define a maximum number of iterations. Disabled if the value is -1 (default: -1 )
#' @param stop If true, the function stops if next iteration does not improve current results (default: FALSE)
#'
#' @return Returns a search function that is used to guide the feature selection process.
#' 
#' @references
#'    \insertAllCited{}
#' @importFrom Rdpack reprompt
#' @export
#'
#' @examples
#'\donttest{ 
#'
#' ## The direct application of this function is an advanced use that consists of using this 
#' # function directly and performing a search process in a feature space
#' ## Classification problem
#' 
#' # Generates the filter evaluation function with sfs
#' filter_evaluator <- filterEvaluator('IEConsistency')
#' 
#' # Generates the search function
#' sfs_search <- sequentialForwardSelection()
#' # Performs the search process directly (parameters: dataset, target variable and evaluator)
#' sfs_search(iris, 'Species', filter_evaluator)
#' }
sequentialForwardSelection <- function(stopCriterion=-1, stop=FALSE) {
  
  sequentialForwardSelectionSearch <- function(data, class, featureSetEval) {
    assertSetMeasure(featureSetEval)
    features <- featureNames(data, class)
    max <- isMaximize(featureSetEval, data, class)

    maxIterations <- length(features)
    if (stopCriterion != -1) {
      maxIterations <- min(maxIterations, stopCriterion)
    }

    # feat.sub holds the features included so far; feat.sub.best the best set found and value.max its value
    feat.sub <- c()
    feat.sub.best <- NULL
    value.max <- if (max) -Inf else Inf
    remaining <- features

    for (i in seq_len(maxIterations)) {
      # Include the feature that gives the best set
      values <- evaluateSets(data, class, featureSetEval, lapply(remaining, function(feat) c(feat.sub, feat)))
      best <- bestIndex(values, max)
      improves <- isBetter(values[[best]], value.max, max)
      if (stop && !improves) {
        break
      }
      feat.sub <- c(feat.sub, remaining[best])
      remaining <- remaining[-best]

      # If the new set is better than the best one, it becomes the best one
      if (improves) {
        feat.sub.best <- feat.sub
        value.max <- values[[best]]
      }
    }

    list(bestFeatures = subsetMatrix(features, feat.sub.best), bestFitness = value.max)
  }
  attr(sequentialForwardSelectionSearch,'shortName') <- "sfs"
  attr(sequentialForwardSelectionSearch,'name') <- "Sequential Forward Selection"
  
  return(sequentialForwardSelectionSearch)
}


#' @author Adan M. Rodriguez
#' @author Francisco Aragón Royón
#' @author Alfonso Jiménez Vílchez
#' @title Sequential Floating Forward Selection
#' @description Generates a search function based on sequential floating forward selection. This function is called internally within the \code{\link{searchAlgorithm}} function. The sffs method \insertCite{Pudil1994}{FSinR} starts with an empty set of features and add a single feature at each step with a view to improving the evaluation of the set. In addition, it checks whether removing any of the included features, improve the value of the set.
#'
#' @return Returns a search function that is used to guide the feature selection process.
#' 
#' @references
#'    \insertAllCited{}
#' @importFrom Rdpack reprompt
#' @export
#'
#' @examples
#'\donttest{ 
#'
#' ## The direct application of this function is an advanced use that consists of using this 
#' # function directly and performing a search process in a feature space
#' ## Classification problem
#' 
#' # Generates the filter evaluation function
#' filter_evaluator <- filterEvaluator('IEConsistency')
#' 
#' # Generates the search function with sffs
#' sffs_search <- sequentialFloatingForwardSelection()
#' # Performs the search process directly (parameters: dataset, target variable and evaluator)
#' sffs_search(iris, 'Species', filter_evaluator)
#' }
sequentialFloatingForwardSelection <- function(){
  
  sequentialFloatingForwardSelectionSearch <- function(data, class, featureSetEval) {
    assertSetMeasure(featureSetEval)
    all.features <- featureNames(data, class)
    max <- isMaximize(featureSetEval, data, class)

    feat.sub <- c()
    value.max <- if (max) -Inf else Inf
    remaining <- all.features

    for (i in seq_along(all.features)) {
      # Step 1 (Inclusion): find the best feature to be included in this step
      values <- evaluateSets(data, class, featureSetEval, lapply(remaining, function(feat) c(feat.sub, feat)))
      best <- bestIndex(values, max)
      best.feat <- remaining[best]

      # Always save the best evaluation
      if (length(feat.sub) > 0) {
        value.max <- featureSetEval(data, class, feat.sub)
      }

      # If including the new feature we get a better set of features, we include it
      if (isBetter(values[[best]], value.max, max)) {
        feat.sub <- c(feat.sub, best.feat)
        remaining <- remaining[-best]

        # Step 2: Conditional exclusion. We remove features while the set does not get worse
        # (the feature that was just included is not removed)
        if (length(feat.sub) > 1) {
          crit.func.max <- featureSetEval(data, class, feat.sub)
          repeat {
            worst.feat <- NULL
            for (feat in setdiff(feat.sub, best.feat)) {
              crit.func.eval <- featureSetEval(data, class, feat.sub[feat.sub != feat])
              if (isNoWorse(crit.func.eval, crit.func.max, max)) {
                worst.feat <- feat
                crit.func.max <- crit.func.eval
              }
            }
            # Maintain at least one feature
            if (is.null(worst.feat) || length(feat.sub) <= 1) {
              break
            }
            feat.sub <- feat.sub[feat.sub != worst.feat]
            remaining <- c(remaining, worst.feat)
          }
        }
      }
    }

    list(bestFeatures = subsetMatrix(all.features, feat.sub), bestFitness = featureSetEval(data, class, feat.sub))
  }
  attr(sequentialFloatingForwardSelectionSearch,'shortName') <- "sffs"
  attr(sequentialFloatingForwardSelectionSearch,'name') <- "Sequential Floating Forward Selection"
  
  return(sequentialFloatingForwardSelectionSearch)
}



#' @author Adan M. Rodriguez
#' @author Alfonso Jiménez-Vílchez
#' @author Francisco Aragón Royón
#' @title Sequential Backward Selection
#' @description Generates a search function based on sequential backward selection. This function is called internally within the \code{\link{searchAlgorithm}} function. The SBS method \insertCite{MarillGreen1963}{FSinR} starts with all the features and removes a single feature at each step with a view to improving the evaluation of the set. 
#' 
#' @param stopCriterion Define a maximum number of iterations. Disabled if the value is -1 (default: -1 )
#' @param stop If true, the function stops if next iteration does not improve current results (default: FALSE)
#'
#' @return Returns a search function that is used to guide the feature selection process.
#' 
#' @references
#'    \insertAllCited{}
#' @importFrom Rdpack reprompt
#' @export
#'
#' @examples
#'\donttest{ 
#'
#' ## The direct application of this function is an advanced use that consists of using this 
#' # function directly and performing a search process in a feature space
#' ## Classification problem
#' 
#' # Generates the filter evaluation function with sbs
#' filter_evaluator <- filterEvaluator('IEConsistency')
#' 
#' # Generates the search function
#' sbs_search <- sequentialBackwardSelection()
#' # Performs the search process directly (parameters: dataset, target variable and evaluator)
#' sbs_search(iris, 'Species', filter_evaluator)
#' }
sequentialBackwardSelection <- function(stopCriterion=-1, stop=FALSE) {
  
  sequentialBackwardSelectionSearch <- function(data, class, featureSetEval){
    assertSetMeasure(featureSetEval)
    features <- featureNames(data, class)
    max <- isMaximize(featureSetEval, data, class)

    feat.sub <- features
    maxIterations <- length(features) - 1
    if (stopCriterion != -1) {
      maxIterations <- min(maxIterations, stopCriterion)
    }

    best.value <- NULL
    for (i in seq_len(maxIterations)) {
      best.value <- featureSetEval(data, class, feat.sub)

      # Find the feature whose removal gives the best set
      values <- evaluateSets(data, class, featureSetEval, lapply(feat.sub, function(feat) feat.sub[feat.sub != feat]))
      best <- bestIndex(values, max)

      # Remove it if the set does not get worse
      if (isNoWorse(values[[best]], best.value, max)) {
        best.value <- values[[best]]
        feat.sub <- feat.sub[-best]
      } else if (stop) {
        break
      }
    }
    if (is.null(best.value)) {
      best.value <- featureSetEval(data, class, feat.sub)
    }

    list(bestFeatures = subsetMatrix(features, feat.sub), bestFitness = best.value)
  }
  attr(sequentialBackwardSelectionSearch,'shortName') <- "sbs"
  attr(sequentialBackwardSelectionSearch,'name') <- "Sequential Backward Selection"
  
  return(sequentialBackwardSelectionSearch)
}

#' @author Adan M. Rodriguez
#' @author Francisco Aragón Royón
#' @title Sequential Floating Backward Selection
#' @description Generates a search function based on sequential floating backward selection. This function is called internally within the \code{\link{searchAlgorithm}} function. The sfbs method \insertCite{Pudil1994}{FSinR} starts with all the features and removes a single feature at each step with a view to improving the evaluation of the set. In addition, it checks whether adding any of the removed features, improve the value of the set.
#'
#' @return Returns a search function that is used to guide the feature selection process.
#' 
#' @references
#'    \insertAllCited{}
#' @importFrom Rdpack reprompt
#' @export
#'
#' @examples
#'\donttest{ 
#'
#' ## The direct application of this function is an advanced use that consists of using this 
#' # function directly and performing a search process in a feature space
#' ## Classification problem
#' 
#' # Generates the filter evaluation function
#' filter_evaluator <- filterEvaluator('IEConsistency')
#' 
#' # Generates the search function with sfbs
#' sfbs_search <- sequentialFloatingBackwardSelection()
#' # Performs the search process directly (parameters: dataset, target variable and evaluator)
#' sfbs_search(iris, 'Species', filter_evaluator)
#' }
sequentialFloatingBackwardSelection <- function(){
  
  sequentialFloatingBackwardSelectionSearch <- function(data, class, featureSetEval) {
    assertSetMeasure(featureSetEval)
    features <- featureNames(data, class)
    max <- isMaximize(featureSetEval, data, class)

    feat.sub <- features
    excluded.features <- c()

    for (i in seq_len(length(features) - 1)) {
      best.value <- featureSetEval(data, class, feat.sub)

      # Step 1 (Exclusion): find the feature whose removal gives the best set
      values <- evaluateSets(data, class, featureSetEval, lapply(feat.sub, function(feat) feat.sub[feat.sub != feat]))
      best <- bestIndex(values, max)
      best.feat <- feat.sub[best]

      # Remove it if the set does not get worse
      if (isNoWorse(values[[best]], best.value, max)) {
        feat.sub <- feat.sub[-best]
        excluded.features <- c(excluded.features, best.feat)

        # Step 2: Conditional inclusion. We include removed features while the set gets better
        # (the feature that was just removed is not included again)
        crit.func.max <- featureSetEval(data, class, feat.sub)
        repeat {
          worst.feat <- NULL
          for (feat in setdiff(excluded.features, best.feat)) {
            crit.func.eval <- featureSetEval(data, class, c(feat.sub, feat))
            if (isBetter(crit.func.eval, crit.func.max, max)) {
              worst.feat <- feat
              crit.func.max <- crit.func.eval
            }
          }
          if (is.null(worst.feat)) {
            break
          }
          feat.sub <- c(feat.sub, worst.feat)
          excluded.features <- excluded.features[excluded.features != worst.feat]
        }
      }
    }

    list(bestFeatures = subsetMatrix(features, feat.sub), bestFitness = featureSetEval(data, class, feat.sub))
  }
  attr(sequentialFloatingBackwardSelectionSearch,'shortName') <- "sfbs"
  attr(sequentialFloatingBackwardSelectionSearch,'name') <- "Sequential Floating Backward Selection"
  
  return(sequentialFloatingBackwardSelectionSearch)
}


