# Measures based on consistency

#' @author Adan M. Rodriguez
#' @title Rough Set consistency measure
#' @description Generates an evaluation function that calculates the rough sets consistency value \insertCite{Pawlak1982}{FSinR} \insertCite{Pawlak1991}{FSinR}, using hash tables (set measure). This function is called internally within the \code{\link{filterEvaluator}} function.
#'
#' @return Returns a function that is used to generate an evaluation set measure using the rough sets consistency value for the selected features.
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
#' # Generate the evaluation function with Rough Set Consistency
#' rsc_evaluator <- roughsetConsistency()
#' # Evaluate the features (parameters: dataset, target variable and features)
#' rsc_evaluator(titanic_subset, "Survived", c("Class", "Sex", "Age"))
#' }
roughsetConsistency <- function() {
  
  roughsetConsistencyEvaluator <- function(data, class, features) {
    if (!isDataframeDiscrete(data)) {
      warning("The data seems not to be discrete, as it should be")
    }
    counts <- contingencyTable(data, class, unlist(features))
    # A group is consistent only if all its examples have the same class
    sizes <- rowSums(counts)
    sum(sizes[rowSums(counts > 0) <= 1]) / nrow(data)
  }

  attr(roughsetConsistencyEvaluator,'shortName') <- "roughsetConsistency"
  attr(roughsetConsistencyEvaluator,'name') <- "Rough Set Consistency"
  attr(roughsetConsistencyEvaluator,'target') <- "maximize"
  attr(roughsetConsistencyEvaluator,'kind') <- "Set measure"
  attr(roughsetConsistencyEvaluator,'needsDataToBeDiscrete') <- TRUE
  attr(roughsetConsistencyEvaluator,'needsDataToBeContinuous') <- FALSE

  return(roughsetConsistencyEvaluator)
}

#' @author Adan M. Rodriguez
#' @title Binary consistency measure
#' @description Generates an evaluation function that calculates the binary consistency, also known as "Sufficiency test" from FOCUS \insertCite{AlmuallimDietterich1991}{FSinR} (set measure). This function is called internally within the \code{\link{filterEvaluator}} function.
#'
#' @return Returns a function that is used to generate an evaluation set measure using the binary consistency value for the selected features.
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
#' # Generate the evaluation function with Binary Consistency
#' bc_evaluator <- binaryConsistency()
#' # Evaluate the features (parameters: dataset, target variable and features)
#' bc_evaluator(titanic_subset, "Survived", c("Class", "Sex", "Age"))
#' }
binaryConsistency <- function() {
  
  binaryConsistencyEvaluator <- function(data, class, features) {
    # Invoke the IEConsistency function
    binary <- IEConsistency()(data, class, features)
    
    # The feature will be consistent 100% or inconsistent 0%
    if (binary == 1) {
      result <- 1
    } else {
      result <- 0
    }
    
    return(result)
  }

  attr(binaryConsistencyEvaluator,'shortName') <- "binaryConsistency"
  attr(binaryConsistencyEvaluator,'name') <- "Binary Consistency"
  attr(binaryConsistencyEvaluator,'target') <- "maximize"
  attr(binaryConsistencyEvaluator,'kind') <- "Set measure"
  attr(binaryConsistencyEvaluator,'needsDataToBeDiscrete') <- TRUE
  attr(binaryConsistencyEvaluator,'needsDataToBeContinuous') <- FALSE
  
  return(binaryConsistencyEvaluator)
}

#' @author Adan M. Rodriguez
#' @title Inconsistent Examples consistency measure
#' @description Generates an evaluation function that calculates the inconsistent examples consistency value \insertCite{DashLiu2003}{FSinR}, using hash tables (set measure). This function is called internally within the \code{\link{filterEvaluator}} function.
#'
#' @return Returns a function that is used to generate an evaluation set measure using the inconsistent examples consistency value for the selected features.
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
#' # Generate the evaluation function with Binary Consistency
#' IEC_evaluator <- IEConsistency()
#' # Evaluate the features (parameters: dataset, target variable and features)
#' IEC_evaluator(titanic_subset, "Survived", c("Class", "Sex", "Age"))
#' }
IEConsistency <- function() {
  
  IEConsistencyEvaluator <- function(data, class, features) {
    if (!isDataframeDiscrete(data)) {
      warning("The data seems not to be discrete, as it should be")
    }
    counts <- contingencyTable(data, class, unlist(features))
    # The examples of the majority class of each group are the consistent ones
    sum(do.call(pmax, unname(as.data.frame(counts)))) / nrow(data)
  }

  attr(IEConsistencyEvaluator,'shortName') <- "IEConsistency"
  attr(IEConsistencyEvaluator,'name') <- "Inconsistent Examples Consistency"
  attr(IEConsistencyEvaluator,'target') <- "maximize"
  attr(IEConsistencyEvaluator,'kind') <- "Set measure"
  attr(IEConsistencyEvaluator,'needsDataToBeDiscrete') <- TRUE
  attr(IEConsistencyEvaluator,'needsDataToBeContinuous') <- FALSE
  
  return(IEConsistencyEvaluator)
}


#' @author Adan M. Rodriguez
#' @title Inconsistent Examples Pairs consistency measure
#' @description Generates an evaluation function that calculates the inconsistent examples pairs consistency value, using hash tables \insertCite{Arauzo2007}{FSinR} (set measure). This function is called internally within the \code{\link{filterEvaluator}} function.
#'
#' @return Returns a function that is used to generate an evaluation set measure using the inconsistent examples pairs consistency value for the selected features.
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
#' # Generate the evaluation function with Binary Consistency
#' IEPC_evaluator <- IEPConsistency()
#' # Evaluate the features (parameters: dataset, target variable and features)
#' IEPC_evaluator(titanic_subset, "Survived", c("Class", "Sex", "Age"))
#' }
IEPConsistency <- function() {
  
  IEPConsistencyEvaluator <- function(data, class, features) {
    if (!isDataframeDiscrete(data)) {
      warning("The data seems not to be discrete, as it should be")
    }
    counts <- contingencyTable(data, class, unlist(features))
    # Inconsistent pairs: pairs of examples with the same feature values and different class
    sizes <- rowSums(counts)
    inconsistent.pairs <- sum((sizes^2 - rowSums(counts^2)) / 2)
    num.pairs <- nrow(data) * (nrow(data) - 1) / 2
    1 - inconsistent.pairs / num.pairs
  }

  attr(IEPConsistencyEvaluator,'shortName') <- "IEPConsistency"
  attr(IEPConsistencyEvaluator,'name') <- "Inconsistent Examples Pairs Consistency"
  attr(IEPConsistencyEvaluator,'target') <- "maximize"
  attr(IEPConsistencyEvaluator,'kind') <- "Set measure"
  attr(IEPConsistencyEvaluator,'needsDataToBeDiscrete') <- TRUE
  attr(IEPConsistencyEvaluator,'needsDataToBeContinuous') <- FALSE
  
  return(IEPConsistencyEvaluator)
}
