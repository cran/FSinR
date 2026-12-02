#' @author Alfonso Jiménez Vílchez
#' @title Discretize the continuous features of a dataset
#' @description Converts the continuous features of a data frame into discrete ones (integer codes \code{1..bins}) so that they can be used with the measures that need discrete data (e.g. \code{\link{giniIndex}}, \code{\link{IEConsistency}}, \code{\link{mutualInformation}}). The class and the features that are already discrete (see \code{\link{is.discrete}}) are left untouched.
#'
#' @param data A data frame with the features and the class.
#' @param class Name of the class column (it is never modified).
#' @param bins Number of intervals (default: 3). Must be at least 2.
#' @param method How the intervals are built: \code{"interval"} (equal-width intervals, the default) or \code{"frequency"} (equal-frequency intervals, based on quantiles).
#'
#' @details Missing values are preserved. A constant feature is converted into a single interval (all values equal to 1). With \code{method = "frequency"} the number of intervals can be lower than \code{bins} if there are many repeated values.
#'
#' @return A data frame with the same columns and rows as \code{data}, where each continuous feature has been replaced by integer codes (\code{1..bins}).
#' @export
#'
#' @examples
#' # The Gini index is not meaningful for continuous features
#' iris_discrete <- discretizeFeatures(iris, "Species", bins = 3)
#' head(iris_discrete)
#' giniIndex()(iris_discrete, "Species", c("Petal.Length", "Petal.Width"))
#'
#' # Equal-frequency intervals
#' iris_freq <- discretizeFeatures(iris, "Species", bins = 4, method = "frequency")
#' table(iris_freq$Petal.Length)
discretizeFeatures <- function(data, class, bins = 3, method = c("interval", "frequency")) {
  method <- match.arg(method)
  if (!class %in% colnames(data)) {
    stop("The dependent variable does not exist in the dataset.")
  }
  if (!is.numeric(bins) || length(bins) != 1 || is.na(bins) || bins < 2) {
    stop("The number of bins must be at least 2")
  }
  bins <- as.integer(bins)

  discretize <- function(x) {
    if (all(is.na(x))) {
      return(x)
    }
    rng <- range(x, na.rm = TRUE)
    if (rng[1] == rng[2]) {
      return(ifelse(is.na(x), NA_integer_, 1L))
    }
    if (method == "interval") {
      breaks <- seq(rng[1], rng[2], length.out = bins + 1)
    } else {
      breaks <- unique(stats::quantile(x, probs = seq(0, 1, length.out = bins + 1), na.rm = TRUE, names = FALSE))
    }
    as.integer(cut(x, breaks = breaks, labels = FALSE, include.lowest = TRUE))
  }

  features <- setdiff(colnames(data), class)
  for (feature in features) {
    column <- data[[feature]]
    if (is.numeric(column) && !is.discrete(column)) {
      data[[feature]] <- discretize(column)
    }
  }
  data
}
