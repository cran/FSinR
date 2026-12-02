# Cutting criteria

#' @author Adan M. Rodriguez
#' @author Francisco Aragón Royón
#' @title Select K best
#' @description Generates a direct search function that takes the 'k' features with the greatest evaluations (The features evaluation is individual). This function is called internally within the \code{\link{directSearchAlgorithm}} function.
#' 
#' @param k Number (positive integer) of returned features
#'
#' @return Returns a direct search function that is used in the feature selection process.
#'
#' @export
#'
#' @examples
#' \donttest{ 
#'
#' ## The direct application of this function is an advanced use that consists of using this 
#' # function directly and performing a direct search process
#' ## Classification problem
#' 
#' 
#' # Generates the filter evaluation function
#' filter_evaluator <- filterEvaluator('IEConsistency')
#' 
#' # Generates the direct search function with k-best
#' skb_direct_search <- selectKBest()
#' # Performs the direct search process directly (parameters: dataset, target variable and evaluator)
#' skb_direct_search(iris, 'Species', filter_evaluator)
#' }
selectKBest <- function(k=1) {
  
  selectKBestDirectSearch <- function(data, class, featureEval) {
    n <- length(featureNames(data, class))
    if (k <= 0) {
      stop("k should be > 0")
    } else if (k > n) {
      stop("k cannot be greater than the number of features")
    }
    values <- evaluateIndividualFeatures(data, class, featureEval)
    # The k features with the highest (or lowest, if minimizing) values
    directSearchResult(data, class, values, names(values)[seq_len(k)])
  }
  attr(selectKBestDirectSearch,'shortName') <- "selectKBest"
  attr(selectKBestDirectSearch,'name') <- "Select K Best"
  
  return(selectKBestDirectSearch)
}


#TODO: Reference
#' @author Adan M. Rodriguez
#' @author Francisco Aragón Royón
#' @title Select Percentile
#' @description Generates a direct search function that selects a fraction, given as a percentage, of the total number of available features (The features evaluation is individual). This function is called internally within the \code{\link{directSearchAlgorithm}} function.
#' 
#' @param percentile Number (positive integer) between 0 and 100
#'
#' @return Returns a direct search function that is used in the feature selection process.
#' 
#' @export
#'
#' @examples
#' \donttest{ 
#'
#' ## The direct application of this function is an advanced use that consists of using this 
#' # function directly and performing a direct search process
#' ## Classification problem
#' 
#' 
#' # Generates the filter evaluation function
#' filter_evaluator <- filterEvaluator('IEConsistency')
#' 
#' # Generates the direct search function with percentile
#' sp_direct_search <- selectPercentile()
#' # Performs the direct search process directly (parameters: dataset, target variable and evaluator)
#' sp_direct_search(iris, 'Species', filter_evaluator)
#' }
selectPercentile <- function(percentile=80) {
 
  selectPercentileDirectSearch <- function(data, class, featureEval) {
    if (percentile < 0 || percentile > 100) {
      stop ("Percentile should be >=0 and <= 100")
    }
    values <- evaluateIndividualFeatures(data, class, featureEval)
    # A percentile of the features with the highest (or lowest, if minimizing) values
    directSearchResult(data, class, values, names(values)[seq_len(round(length(values) * percentile / 100))])
  }
  attr(selectPercentileDirectSearch,'shortName') <- "selectPercentile"
  attr(selectPercentileDirectSearch,'name') <- "Select Percentile"

  return(selectPercentileDirectSearch)
}


#TODO: Reference
#' @author Adan M. Rodriguez
#' @author Francisco Aragón Royón
#' @title Select threshold
#' @description Generates a direct search function that selects the features whose evaluation is over/under a user given threshold (It depends on the method that generates the evaluation measure. For example: under for regression methods, over for classification methods, etc.)(The features evaluation is individual). Features that do not satisfy the threshold, will be removed. This function is called internally within the \code{\link{directSearchAlgorithm}} function.
#' 
#' @param threshold - Number between 0 and 1
#'
#' @return Returns a direct search function that is used in the feature selection process.
#' 
#' @export
#'
#' @examples
#' \donttest{ 
#'
#' ## The direct application of this function is an advanced use that consists of using this 
#' # function directly and performing a direct search process
#' ## Classification problem
#' 
#' 
#' # Generates the filter evaluation function
#' filter_evaluator <- filterEvaluator('IEConsistency')
#' 
#' # Generates the direct search function with threshold
#' st_direct_search <- selectThreshold()
#' # Performs the direct search process directly (parameters: dataset, target variable and evaluator)
#' st_direct_search(iris, 'Species', filter_evaluator) 
#' }
selectThreshold <- function(threshold=0.1) {
 
  selectThresholdDirectSearch <- function(data, class, featureEval) {
    values <- evaluateIndividualFeatures(data, class, featureEval)
    directSearchThreshold(data, class, featureEval, values, threshold)
  }
  attr(selectThresholdDirectSearch,'shortName') <- "selectThreshold"
  attr(selectThresholdDirectSearch,'name') <- "Select Threshold"
  
  return(selectThresholdDirectSearch)
}


#TODO: Reference
# Evaluation over a threshold given as a fraction of the range of evaluation
#' @author Adan M. Rodriguez
#' @author Francisco Aragón Royón
#' @title Select threshold range
#' @description Generates a direct search function that selects the features whose evaluation is over a threshold, where this threshold is given as: (((min - max) * p.threshold) + max)(The features evaluation is individual). This function is called internally within the \code{\link{directSearchAlgorithm}} function.
#' 
#' @param p.threshold - Number between 0 and 1
#'
#' @return Returns a direct search function that is used in the feature selection process.
#' 
#' @export
#'
#' @examples
#' \donttest{ 
#'
#' ## The direct application of this function is an advanced use that consists of using this 
#' # function directly and performing a direct search process
#' ## Classification problem
#' 
#' 
#' # Generates the filter evaluation function
#' filter_evaluator <- filterEvaluator('IEConsistency')
#' 
#' # Generates the direct search function with threshold range
#' str_direct_search <- selectThresholdRange()
#' # Performs the direct search process directly (parameters: dataset, target variable and evaluator)
#' str_direct_search(iris, 'Species', filter_evaluator)
#' }
selectThresholdRange <- function(p.threshold=0.8) {

  selectThresholdRangeDirectSearch <- function(data, class, featureEval) {
    values <- evaluateIndividualFeatures(data, class, featureEval)
    # The threshold is a proportion of the range of values
    threshold <- (max(values) - min(values)) * p.threshold + min(values)
    directSearchThreshold(data, class, featureEval, values, threshold)
  }
  attr(selectThresholdRangeDirectSearch,'shortName') <- "selectThresholdRange"
  attr(selectThresholdRangeDirectSearch,'name') <- "Select Threshold Range"
  
  return(selectThresholdRangeDirectSearch)
}

#TODO: Reference
#' @author Adan M. Rodriguez
#' @author Francisco Aragón Royón
#' @title Select difference
#' @description Generates a direct search function that selects features (in descending order from the best evaluation measure to the lowest) until evaluation difference is over a threshold (The features evaluation is individual). This function is called internally within the \code{\link{directSearchAlgorithm}} function.
#' 
#' @param d.threshold - Number between 0 and 1, to calculate the slope
#'
#' @return Returns a direct search function that is used in the feature selection process.
#' 
#' @export
#'
#' @examples
#' \donttest{ 
#'
#' ## The direct application of this function is an advanced use that consists of using this 
#' # function directly and performing a direct search process
#' ## Classification problem
#' 
#' 
#' # Generates the filter evaluation function
#' filter_evaluator <- filterEvaluator('IEConsistency')
#' 
#' # Generates the direct search function with difference
#' sd_direct_search <- selectDifference()
#' # Performs the direct search process directly (parameters: dataset, target variable and evaluator)
#' sd_direct_search(iris, 'Species', filter_evaluator)
#' }
selectDifference <- function(d.threshold=0.2) {
  
  selectDifferenceDirectSearch <- function(data, class, featureEval) {
    values <- evaluateIndividualFeatures(data, class, featureEval)
    # Select features, from the best one, while the difference with the next one is below the threshold
    big.difference <- which(abs(diff(values)) >= d.threshold)
    num.selected <- if (length(big.difference) == 0) length(values) else big.difference[1]
    directSearchResult(data, class, values, names(values)[seq_len(num.selected)])
  }
  attr(selectDifferenceDirectSearch,'shortName') <- "selectDifference"
  attr(selectDifferenceDirectSearch,'name') <- "Select Difference"
  
  return(selectDifferenceDirectSearch)
}


#TODO: Reference
#' @author Adan M. Rodriguez
#' @title Select slope
#' @description Generates a direct search function that selects features (in descending order from the best evaluation measure to the lowest) until the slope to the next feature is over a threshold (The features evaluation is individual). The slope is calculated as: (s.threshold) / (number of features). This function is called internally within the \code{\link{directSearchAlgorithm}} function.
#' 
#' @param s.threshold - Number between 0 and 1
#'
#' @return Returns a direct search function that is used in the feature selection process.
#' 
#' @export
#'
#' @examples
#' \donttest{ 
#'
#' ## The direct application of this function is an advanced use that consists of using this 
#' # function directly and performing a direct search process
#' ## Classification problem
#' 
#' 
#' # Generates the filter evaluation function
#' filter_evaluator <- filterEvaluator('IEConsistency')
#' 
#' # Generates the direct search function with slope
#' ss_direct_search <- selectSlope()
#' # Performs the direct search process directly (parameters: dataset, target variable and evaluator)
#' ss_direct_search(iris, 'Species', filter_evaluator)
#' }
selectSlope <- function(s.threshold=1.5) {

  selectSlopeDirectSearch <- function(data, class, featureEval) {
    # The slope is the difference between consecutive features, so the threshold is scaled by the number of features
    n <- length(featureNames(data, class))

    # Select features until the slope to the next feature is over a threshold
    selectDifference(s.threshold / n)(data, class, featureEval)
  }
  attr(selectSlopeDirectSearch,'shortName') <- "selectSlope"
  attr(selectSlopeDirectSearch,'name') <- "Select Slope"
  
  return(selectSlopeDirectSearch)

}
