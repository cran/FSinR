#' F-score measure
#'
#' Generates an evaluation function that calculates the F-score approach defined in \insertCite{Wang2018}{FSinR} (individual measure). This function is called internally within the \code{\link{filterEvaluator}} function.
#'
#' @return Returns a function that is used to generate an individual evaluation measure using the F-score.
#' @references
#'    \insertAllCited{}
#' @importFrom Rdpack reprompt
#' @importFrom stats var
#' @export
#'
#' @examples
#'\donttest{ 
#'
#' ## The direct application of this function is an advanced use that consists of using this 
#' # function directly to individually evaluate a set of features
#' ## Classification problem
#' 
#' # Generate the evaluation function with F-Score
#' fscore_evaluator <- fscore()
#' # Evaluate the features (parameters: dataset, target variable and features)
#' fscore_evaluator(ToothGrowth, 'supp', c('len'))
#' }
fscore <- function() {

  fscoreEvaluator <- function(data, class, features) {
    if (!length(features)) {
      return(0);
    }

    classes <- data[[class]]
    class.values <- unique(classes)
    if (length(class.values) != 2) {
      stop('Data set is required to have only 2 classes');
    }
    positive <- classes == class.values[1]
    negative <- classes == class.values[2]

    # For each feature: separation between the classes (between-class scatter) / dispersion inside each class
    measures <- vapply(features, function(feature) {
      x <- data[[feature]]
      if (!is.numeric(x)) {
        stop('The F-score requires numeric features')
      }
      x.mean <- mean(x)
      x_plus <- x[positive]
      x_minus <- x[negative]
      ((mean(x_plus) - x.mean)^2 + (mean(x_minus) - x.mean)^2) / (var(x_plus) + var(x_minus))
    }, numeric(1))

    if (length(features) == 1) {
      return(unname(measures))
    }
    return(measures)
  }

  attr(fscoreEvaluator,'shortName') <- "fscore"
  attr(fscoreEvaluator,'name') <- "F-score"
  attr(fscoreEvaluator,'target') <- "maximize"
  attr(fscoreEvaluator,'kind') <- "Individual measure"
  attr(fscoreEvaluator,'needsDataToBeDiscrete') <- FALSE
  attr(fscoreEvaluator,'needsDataToBeContinuous') <- FALSE
  
  return(fscoreEvaluator)
}