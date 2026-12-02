# Exhaustive searchs
#' @author Adan M. Rodriguez
#' @author Francisco Aragón Royón
#' @title Breadth First Search (exhaustive search)
#' @description Generates a search function based on the breadth first search. This function is called internally within the \code{\link{searchAlgorithm}} function. Breadth First Search searches the whole features subset in breadth first order \insertCite{Kozen1992}{FSinR}.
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
#' # Generates the search function with Breadth first
#' bfs_search <- breadthFirst()
#' # Performs the search process directly (parameters: dataset, target variable and evaluator)
#' bfs_search(iris, 'Species', filter_evaluator)
#' }
breadthFirst <- function() {
  
  breadthFirstSearch <- function(data, class, featureSetEval) {
    assertSetMeasure(featureSetEval)
    features <- featureNames(data, class)
    max <- isMaximize(featureSetEval, data, class)

    best.set <- NULL
    best.value <- NULL

    # Each node of the queue is a set of features (trunk) and the features that can still be added (branches)
    queue <- list(list(character(0), features))
    while (length(queue) > 0) {
      node <- queue[[1]]
      queue[[1]] <- NULL
      trunk <- node[[1]]
      branches <- node[[2]]
      for (i in seq_along(branches)) {
        set <- c(trunk, branches[i])
        value <- featureSetEval(data, class, set)
        if (is.null(best.value) || isBetter(value, best.value, max)) {
          best.value <- value
          best.set <- set
        }
        if (i < length(branches)) {
          queue[[length(queue) + 1]] <- list(set, branches[(i + 1):length(branches)])
        }
      }
    }

    list(bestFeatures = subsetMatrix(features, best.set), bestFitness = best.value)
  }
  attr(breadthFirstSearch,'shortName') <- "breadthFirstSearch"
  attr(breadthFirstSearch,'name') <- "Breadth First Search"
  
  return(breadthFirstSearch)
}

#' @author Francisco Aragón Royón
#' @title Deep First Search (exhaustive search)
#' @description Generates a search function based on the deep first search. This function is called internally within the \code{\link{searchAlgorithm}} function. Deep First Search searches the whole features subset in deep first order \insertCite{Kozen1992}{FSinR}.
#'
#' @return Returns a search function that is used to guide the feature selection process.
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
#' # Generates the search function with Deep first
#' dfs_search <- deepFirst()
#' # Performs the search process directly (parameters: dataset, target variable and evaluator)
#' dfs_search(iris, 'Species', filter_evaluator)
#' }
deepFirst <- function() {
  
  deepFirstSearch <- function(data, class, featureSetEval) {
    assertSetMeasure(featureSetEval)
    features <- featureNames(data, class)
    max <- isMaximize(featureSetEval, data, class)

    best.set <- NULL
    best.value <- NULL

    # Each node of the stack is a set of features (trunk) and the features that can still be added (branches)
    stack <- list(list(character(0), features))
    while (length(stack) > 0) {
      node <- stack[[1]]
      stack[[1]] <- NULL
      trunk <- node[[1]]
      branches <- node[[2]]
      set <- c(trunk, branches[1])
      value <- featureSetEval(data, class, set)
      if (is.null(best.value) || isBetter(value, best.value, max)) {
        best.value <- value
        best.set <- set
      }
      if (length(branches) > 1) {
        rest <- branches[-1]
        # First the sets that include the new feature, then the ones that do not
        stack <- c(list(list(set, rest), list(trunk, rest)), stack)
      }
    }

    list(bestFeatures = subsetMatrix(features, best.set), bestFitness = best.value)
  }
  attr(deepFirstSearch,'shortName') <- "deepFirstSearch"
  attr(deepFirstSearch,'name') <- "Deep First Search"
  
  return(deepFirstSearch)
}
