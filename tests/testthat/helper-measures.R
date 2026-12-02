# Toy problem shared by the search algorithm tests.
# The measure does not depend on the data: it rewards the relevant features f1, f3 and f4 and penalises the rest,
# so the optimum is unique: {f1, f3, f4}.
toyRelevant <- c("f1", "f3", "f4")
toyOptimum <- c(f1 = 1, f2 = 0, f3 = 1, f4 = 1, f5 = 0, f6 = 0)
toyScore <- function(features) sum(features %in% toyRelevant) - 0.6 * sum(!(features %in% toyRelevant))
toyData <- local({
  set.seed(2024)
  d <- as.data.frame(matrix(rnorm(24 * 7), nrow = 24, ncol = 7))
  colnames(d) <- c(paste0("f", 1:6), "y")
  d$y <- rep(c(0, 1), 12)
  d
})
makeToyMeasure <- function(fun = toyScore, target = "maximize") {
  m <- function(data, class, features) fun(features)
  attr(m, "name") <- "Toy measure"
  attr(m, "shortName") <- "toy"
  attr(m, "target") <- target
  attr(m, "kind") <- "Set measure"
  attr(m, "needsDataToBeDiscrete") <- FALSE
  attr(m, "needsDataToBeContinuous") <- FALSE
  m
}
toyMax <- makeToyMeasure()
toyMin <- makeToyMeasure(function(features) -toyScore(features), "minimize")
