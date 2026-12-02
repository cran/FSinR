#' @author Adan M. Rodriguez
#' @title Gini index measure
#' @description Generates an evaluation function that calculates the gini index \insertCite{Ceriani2012}{FSinR} of discrete features (set measure). The features should be discrete: with continuous features almost every value is unique, so the index is trivially close to 1 and a warning is raised. This function is called internally within the \code{\link{filterEvaluator}} function.
#' 
#' @return Returns a function that is used to generate an evaluation set measure using the Gini index value for the selected features.
#' @references
#'    \insertAllCited{}
#' @importFrom Rdpack reprompt
#' @export
#'
#' @examples
#'\donttest{ 
#'
#' ## The direct application of this function is an advanced use that consists of using this 
#' # function directly to evaluate a set of features
#' ## Classification problem
#' 
#' data("Titanic")
#' titanic <- as.data.frame(Titanic)
#' 
#' # A discrete dataset is used (in this case we use only several discrete columns)
#' titanic_subset <- titanic[, c("Class", "Sex", "Age", "Survived")]
#' 
#' # Generate the evaluation function with Gini Index
#' giniIndex_evaluator <- giniIndex()
#' # Evaluate the features (parameters: dataset, target variable and features)
#' giniIndex_evaluator(titanic_subset, "Survived", c("Class", "Sex", "Age"))
#' }
giniIndex <- function() {
  
  giniIndexEvaluator <- function(data, class, features) {
    features <- unlist(features)

    # With continuous features almost every value is unique, so every group has a single example and the index is trivially 1
    if (!isDataframeDiscrete(data[, features, drop = FALSE])) {
      warning("The data seems not to be discrete, as it should be: the Gini index tends to 1 with continuous features. Discretize them first (see discretizeFeatures)")
    }

    # sum over the values v of the features of P(v) * sum over the classes c of P(c | v)^2
    counts <- contingencyTable(data, class, features)
    sum(rowSums(counts^2) / rowSums(counts)) / nrow(data)
  }

  attr(giniIndexEvaluator,'shortName') <- "giniIndex"
  attr(giniIndexEvaluator,'name') <- "Gini Index"
  attr(giniIndexEvaluator,'target') <- "maximize"
  attr(giniIndexEvaluator,'kind') <- "Set measure"
  attr(giniIndexEvaluator,'needsDataToBeDiscrete') <- TRUE
  attr(giniIndexEvaluator,'needsDataToBeContinuous') <- FALSE
  
  return(giniIndexEvaluator)
}