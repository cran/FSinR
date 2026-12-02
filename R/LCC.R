orderFeatures <- function(data, class, features, measure) {
  values <- vapply(features, function(x) measure(data, class, x), numeric(1))
  # Best features first
  if (isMaximize(measure, data, class)) {
    features[order(-values)]
  } else {
    features[order(values)]
  }
}

#' @author Alfonso Jiménez-Vílchez
#' @title Linear Consistency-Constrained algorithm
#' @description Generates a hybrid search function based on Linear Consistency-Constrained algorithm described in \insertCite{ShinXu2009}{FSinR}. The algorithm combines two evaluation measures, the first evaluates each feature individually, and the second measure evaluate feature sets.
#' 
#' @param threshold Threshold
#'
#' @return Returns a hybrid search function that is used to guide the feature selection process.
#' 
#' @references
#'    \insertAllCited{}
#' @importFrom Rdpack reprompt
#' @export
#'
#' @examples
#' \donttest{ 
#'
#' ## The direct application of this function is an advanced use that consists of using this 
#' # function directly and performing a hybrid search process in a feature space
#' ## Classification problem
#' 
#' # Generates the first filter evaluation function (individual or set measure)
#' filter_evaluator_1 <- filterEvaluator('determinationCoefficient')
#' # Generates the second filter evaluation function (mandatory set measure)
#' filter_evaluator_2 <- filterEvaluator('ReliefFeatureSetMeasure')
#' 
#'   
#' # Generates the hybrid search function with LCC
#' LCC_hybrid_search <- LCC()
#' # Run the search process directly (params: dataset, target variable, evaluator1 & evaluator2)
#' LCC_hybrid_search(iris, 'Species', filter_evaluator_1, filter_evaluator_2)
#' }
LCC <- function(threshold = 0.9) {
  
  LCCHybridSearch <- function(data, class, featureEval=symmetricalUncertain(), featureSetEval=determinationCoefficient()) {
    
    assertSetMeasure(featureSetEval)
    features <- featureNames(data, class)
    feat.sub <- as.vector(features)
    
    best.value <- featureSetEval(data,class, features)
    
    # Check for maximization-minimization
    max <- isMaximize(featureSetEval, data, class)
    
    if ((max && best.value >= threshold) || (!max && best.value <= threshold)) {
      feat.sub <- orderFeatures(data, class, feat.sub, featureEval)
      for (i in rev(seq(along = feat.sub))) {
        if (length(feat.sub) > 1) {
          feat <- feat.sub[[i]]
          feat.prueba <- feat.sub
          feat.prueba <- feat.prueba[feat.prueba != feat]
          value <- featureSetEval(data, class, feat.prueba)
          
          # Find the feature that removing it, we can get a better evaluation
          if ((max && value >= threshold) || (!max && value <= threshold)) {
            best.value <- value
            feat.sub <- feat.prueba
          }
        }

      }
    }
    
    list(bestFeatures = subsetMatrix(featureNames(data, class), feat.sub), bestFitness = best.value)
  }
  attr(LCCHybridSearch,'shortName') <- "LCC"
  attr(LCCHybridSearch,'name') <- "Linear Consistency-Constrained"
  
  return(LCCHybridSearch)
}

