# Distance between the example e1 (one row) and every example in e2 (one or more rows) for the feature f.
# Discrete features: 0 if equal, 1 otherwise. Continuous features: normalized absolute difference.
RFSM_diff <- function(data, f, e1, e2) {
  f_column <- data[[f]]
  if (is.discrete(f_column)) {
    return(as.numeric(e1[[f]] != e2[[f]]))
  }
  f_range <- range(f_column)
  as.numeric(abs(e1[[f]] - e2[[f]]) / (f_range[2] - f_range[1]))
}

# Distance between the example e1 and every example in e2 for the set of features S.
# Discrete features are combined with a logical OR; continuous features with the maximum
# (or the minimum when penalization is TRUE).
RFSM_diffS <- function(data, S, e1, e2, penalization = FALSE) {
  result <- NULL
  for (feature in S) {
    difference <- RFSM_diff(data, feature, e1, e2)
    if (is.discrete(data[[feature]])) {
      result <- as.numeric((if (is.null(result)) 0 else result) != 0 | difference != 0)
    } else if (is.null(result)) {
      result <- difference
    } else if (penalization) {
      result <- pmin(result, difference)
    } else {
      result <- pmax(result, difference)
    }
  }
  as.numeric(result)
}

# The k examples (rows of `examples`) nearest to `example`, with their distance in the column rfsm_distance
selectKNeighbours <- function(data, S, examples, example, k, penalization = FALSE) {
  distances <- RFSM_diffS(data, S, example, examples, penalization)
  nearest <- order(distances)[seq_len(min(k, length(distances)))]
  result <- examples[nearest, , drop = FALSE]
  result$rfsm_distance <- distances[nearest]
  rownames(result) <- NULL
  result
}

#' @title Relief Feature Set Measure evaluation measure
#' @description Generates an evaluation function that applies Feature set measure based on Relief (set measure). Described in \insertCite{Arauzo2004}{FSinR}. This function is called internally within the \code{\link{filterEvaluator}} function.
#' 
#' @param iterations Number of iterations
#' @param kNeightbours Number of neighbours
#'
#' @return Returns a function that is used to generate an evaluation set measure (between -1 and 1) using RFSM value for the selected features.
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
#' # Generate the evaluation function with Cramer
#' RFSM_evaluator <- ReliefFeatureSetMeasure()
#' # Evaluate the features (parameters: dataset, target variable and features)
#' RFSM_evaluator(iris,'Species',c('Sepal.Length','Sepal.Width','Petal.Length','Petal.Width'))
#' }
ReliefFeatureSetMeasure <- function(iterations = 5, kNeightbours = 4) {

  RFSMevaluator <- function(original_data, class, features) {
    if (!length(features)) {
      return(0);
    }
    features <- unlist(features)
    feature.data <- original_data[, features, drop = FALSE]
    classes <- original_data[[class]]
    n <- nrow(original_data)

    # Rows of each class and probability of each class
    class.values <- unique(classes)
    class.rows <- lapply(class.values, function(value) which(classes == value))
    class.prob <- lengths(class.rows) / n

    w <- 0
    for (i in 1:iterations) {
      e1.row <- sample(n, 1)
      e1.data <- feature.data[e1.row, , drop = FALSE]
      for (j in seq_along(class.values)) {
        rows <- class.rows[[j]]
        if (classes[e1.row] == class.values[j]) {
          # Nearest hits (the example itself is not a neighbour of itself)
          rows <- rows[rows != e1.row]
          if (length(rows) > 0) {
            hits <- selectKNeighbours(original_data, features, feature.data[rows, , drop = FALSE], e1.data, kNeightbours)$rfsm_distance
            w <- w - sum(hits) / length(hits)
          }
        } else {
          # Nearest misses of this class
          misses <- selectKNeighbours(original_data, features, feature.data[rows, , drop = FALSE], e1.data, kNeightbours, TRUE)$rfsm_distance
          w <- w + class.prob[j] * sum(misses) / length(misses)
        }
      }
    }
    return(w / iterations)
  }
  attr(RFSMevaluator,'shortName') <- "RFSM"
  attr(RFSMevaluator,'name') <- "ReliefFeatureSetMeasure"
  attr(RFSMevaluator,'target') <- "maximize"
  attr(RFSMevaluator,'kind') <- "Set measure"
  attr(RFSMevaluator,'needsDataToBeDiscrete') <- FALSE
  attr(RFSMevaluator,'needsDataToBeContinuous') <- FALSE

  return(RFSMevaluator)
}


#' @author Alfonso Jiménez-Vílchez
#' @title Relief Feature Set Measure evaluation measure
#' @description Generates an evaluation function that applies Feature set measure based on Relief (set measure). Described in \insertCite{Arauzo2004}{FSinR}. This function is called internally within the \code{\link{filterEvaluator}} function.
#' 
#' @param iterations Number of iterations
#' @param kNeightbours Number of neighbours
#'
#' @return Returns a function that is used to generate an evaluation set measure (between -1 and 1) using RFSM value for the selected features.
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
#' # Generate the evaluation function with Cramer
#' RFSM_evaluator <- ReliefFeatureSetMeasure()
#' # Evaluate the features (parameters: dataset, target variable and features)
#' RFSM_evaluator(iris,'Species',c('Sepal.Length','Sepal.Width','Petal.Length','Petal.Width'))
#' }
normalizedReliefFeatureSetMeasure <- function(iterations = 5, kNeightbours = 4) {
  originalRelief <- ReliefFeatureSetMeasure(iterations = iterations, kNeightbours = kNeightbours)
  normalizedRFSMEvaluator <- function(data, class, features) {
    originalValue <- originalRelief(data, class, features)
    return(originalValue / 2 + 0.5)
  }
  
  attr(normalizedRFSMEvaluator,'shortName') <- "normalizedRFSM"
  attr(normalizedRFSMEvaluator,'name') <- "Normalized ReliefFeatureSetMeasure"
  attr(normalizedRFSMEvaluator,'target') <- "maximize"
  attr(normalizedRFSMEvaluator,'kind') <- "Set measure"
  attr(normalizedRFSMEvaluator,'needsDataToBeDiscrete') <- FALSE
  attr(normalizedRFSMEvaluator,'needsDataToBeContinuous') <- FALSE
  
  return(normalizedRFSMEvaluator)
}

