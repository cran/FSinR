#' @author Alfonso Jiménez-Vílchez
#' @title Jd evaluation measure
#' @description Generates an evaluation function that applies the discriminant function designed by Narendra and Fukunaga \insertCite{Narendra1977}{FSinR} to generate an evaluation measure for a set of features (set measure). This function is called internally within the \code{\link{filterEvaluator}} function.
#'
#' @return Returns a function that is used to generate an evaluation set measure using the Jd.
#' @references
#'    \insertAllCited{}
#' @importFrom Rdpack reprompt
#' @importFrom stats cov
#' @export
#'
#' @examples
#'\dontrun{
#'
#' ## The direct application of this function is an advanced use that consists of using this
#' # function directly to evaluate a set of features
#' ## Classification problem
#'
#' # Generate the evaluation function with JD
#' Jd_evaluator <- Jd()
#' # Evaluate the features (parametes: dataset, target variable and features)
#' Jd_evaluator(ToothGrowth,'supp',c('len','dose'))
#' }
Jd <- function() {
  JdEvaluator <- function(data, class, features) {
    if (!length(features)) {
      return(0)
    }

    classes <- data[[class]]
    class.values <- unique(classes)
    if (length(class.values) != 2) {
      stop('Data set is required to have only 2 classes')
    }

    x_plus <- as.matrix(data[classes == class.values[1], features, drop = FALSE])
    x_minus <- as.matrix(data[classes == class.values[2], features, drop = FALSE])

    # Distance between the class means, weighted by the average covariance of the classes
    difference <- colMeans(x_plus) - colMeans(x_minus)
    pooled <- (cov(x_plus) + cov(x_minus)) / 2
    as.numeric(t(difference) %*% solve(pooled) %*% difference)
  }

  attr(JdEvaluator, 'shortName') <- "Jd"
  attr(JdEvaluator, 'name') <- "Jd"
  attr(JdEvaluator, 'target') <- "maximize"
  attr(JdEvaluator, 'kind') <- "Set measure"
  attr(JdEvaluator, 'needsDataToBeDiscrete') <- FALSE
  attr(JdEvaluator, 'needsDataToBeContinuous') <- FALSE
  
  return(JdEvaluator)
}
