# Internal helpers shared by the measures and the search algorithms

# Returns TRUE if the evaluator has to be maximized, FALSE if it has to be minimized.
# If the evaluator does not specify it, classification (factor class) maximizes and regression minimizes.
isMaximize <- function(evaluator, data, class) {
  target <- attr(evaluator, "target")
  if (identical(target, "maximize")) {
    TRUE
  } else if (identical(target, "minimize")) {
    FALSE
  } else {
    is.factor(data[[class]])
  }
}

# Names of the features of a dataset (every column but the class)
featureNames <- function(data, class) {
  setdiff(colnames(data), class)
}

# One key per row, so that two rows have the same key if and only if all their values are equal
rowKeys <- function(x) {
  if (ncol(x) == 0) {
    return(rep("", nrow(x)))
  }
  do.call(paste, c(unname(as.list(x)), sep = "\r"))
}

# Contingency matrix: one row per combination of values of the features, one column per class value
contingencyTable <- function(data, class, features) {
  key <- rowKeys(data[, features, drop = FALSE])
  group <- match(key, unique(key))
  classes <- factor(data[[class]])
  nGroups <- max(group, 0L)
  nClasses <- nlevels(classes)
  counts <- tabulate(group + (as.integer(classes) - 1L) * nGroups, nGroups * nClasses)
  matrix(counts, nrow = nGroups, ncol = nClasses)
}

# 1-row matrix with 1 for the selected features and 0 for the rest (the format of the bestFeatures result)
subsetMatrix <- function(features, selected) {
  matrix(as.numeric(features %in% selected), nrow = 1, dimnames = list(NULL, features))
}

# Evaluates every feature individually. Returns a named numeric vector sorted from the best to the worst value.
evaluateIndividualFeatures <- function(data, class, featureEval) {
  features <- featureNames(data, class)
  values <- vapply(features, function(feature) as.numeric(featureEval(data, class, feature)), numeric(1))
  if (isMaximize(featureEval, data, class)) {
    values[order(-values)]
  } else {
    values[order(values)]
  }
}

# Result of the direct (individual features) search algorithms
directSearchResult <- function(data, class, sortedValues, selected = names(sortedValues)) {
  features <- featureNames(data, class)
  list(bestFeatures = subsetMatrix(features, selected),
       featuresSelected = selected,
       valuePerFeature = unname(sortedValues[selected]))
}

# Features whose value is over (maximize) or under (minimize) a threshold, or NA if there is none
directSearchThreshold <- function(data, class, featureEval, sortedValues, threshold) {
  selected <- if (isMaximize(featureEval, data, class)) {
    names(sortedValues)[sortedValues > threshold]
  } else {
    names(sortedValues)[sortedValues < threshold]
  }
  if (length(selected) == 0) {
    result <- directSearchResult(data, class, sortedValues, character(0))
    result$featuresSelected <- NA
    result$valuePerFeature <- NA
    return(result)
  }
  directSearchResult(data, class, sortedValues, selected)
}

# Comparisons that depend on the optimization direction (max = TRUE: maximize, FALSE: minimize)
isBetter <- function(value, reference, max) {
  if (max) value > reference else value < reference
}
isNoWorse <- function(value, reference, max) {
  if (max) value >= reference else value <= reference
}

# Index of the best value (the first one if there are ties)
bestIndex <- function(values, max) {
  if (max) which.max(values) else which.min(values)
}

# Evaluates each candidate set of features. `candidates` is a list of character vectors.
evaluateSets <- function(data, class, featureSetEval, candidates) {
  vapply(candidates, function(set) as.numeric(featureSetEval(data, class, set)), numeric(1))
}

# The search algorithms only work with measures of sets of features
assertSetMeasure <- function(featureSetEval) {
  if (attr(featureSetEval, "kind") == "Individual measure") {
    stop("Only feature set measures can be used")
  }
}

# Checks shared by the feature selection processes
checkFeatureSelectionInput <- function(data, class) {
  if (!class %in% colnames(data)) {
    stop('The dependent variable does not exist in the dataset.')
  }
  if ((ncol(data) - 1) < 2) {
    stop('The feature selection process requires more than 1 feature')
  }
  if (anyNA(data, recursive = TRUE)) {
    stop('Feature selection cannot be performed with missing values. Try to impute them previously with the preProcces function of the caret package')
  }
}

# Type (Wrapper or Filter) and method of an evaluation measure, from its name
describeEvaluator <- function(evaluator) {
  name <- attr(evaluator, "name")
  words <- strsplit(name, " ")[[1]]
  if (words[length(words)] == "Wrapper") {
    list(type = "Wrapper", method = words[1])
  } else {
    list(type = "Filter", method = name)
  }
}
