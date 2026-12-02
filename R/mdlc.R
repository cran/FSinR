#' @author Alfonso Jiménez-Vílchez
#' @title MDLC evaluation measure
#' @description Generates an evaluation function that applies the Minimum-Description_Length-Criterion (MDLC) \insertCite{Sheinvald1990}{FSinR} to generate an evaluation measure for a set of features (set measure). This function is called internally within the \code{\link{filterEvaluator}} function.
#'
#' @return Returns a function that is used to generate an evaluation set measure using MDLC value for the selected features
#' @references
#'    \insertAllCited{}
#' @importFrom Rdpack reprompt
#' @importFrom stats cov
#' @export
#'
#' @examples
#'\donttest{ 
#'
#' ## The direct application of this function is an advanced use that consists of using this 
#' # function directly to evaluate a set of features
#' ## Classification problem
#' 
#' # Generate the evaluation function with Binary Consistency
#' MDLC_evaluator <- MDLC()
#' # Evaluate the features (parameters: dataset, target variable and features)
#' MDLC_evaluator(iris, "Species", c("Sepal.Length","Sepal.Width"))
#' }
MDLC <- function() {
  
  MDLCEvaluator <- function(data, class, features) {
    if (!length(features)) {
      return(0);
    }

    # Group all the projected examples by their class
    features <- unlist(features)
    feature.data <- data[, features, drop = FALSE]
    examples.by.class <- split(feature.data, droplevels(as.factor(data[[class]])))

    covMatrix = cov(feature.data)
    det = determinant(covMatrix, logarithm = FALSE)
    
    m = ncol(data) - 1
    
    j = length(features)
    n = nrow(feature.data)
    hk = 0.5 * (m - j) * (m + j + 3) * log2(n)
    
    s <- 0
    
    for (examples in examples.by.class) {
      ni <- nrow(examples)
      covMatrix <- cov(examples)
      deti <- determinant(covMatrix, logarithm = FALSE)
      if ((det$modulus > 0 || det$modulus < 0) && (deti$modulus / det$modulus > 0)) {
        s <- s + ni / 2.0 * log2(deti$modulus / det$modulus)
        hk <- hk + j * (j + 3) * log2(ni)
      }
    }
    return(as.numeric(s + hk))
  }
  attr(MDLCEvaluator,'shortName') <- "MDLC"
  attr(MDLCEvaluator,'name') <- "MDLC"
  attr(MDLCEvaluator,'target') <- "minimize"
  attr(MDLCEvaluator,'kind') <- "Set measure"
  attr(MDLCEvaluator, 'needsDataToBeDiscrete') <- FALSE
  attr(MDLCEvaluator,'needsDataToBeContinuous') <- TRUE
  
  return(MDLCEvaluator)
}
