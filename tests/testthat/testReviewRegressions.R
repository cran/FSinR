context("Regression tests for bugs found in the implementation review")

makeMeasure <- function(fun, target = "maximize") {
  m <- function(data, class, features) fun(features)
  attr(m, "name") <- "Test measure"
  attr(m, "shortName") <- "test"
  attr(m, "target") <- target
  attr(m, "kind") <- "Set measure"
  attr(m, "needsDataToBeDiscrete") <- FALSE
  attr(m, "needsDataToBeContinuous") <- FALSE
  m
}
selectedNames <- function(res) colnames(res$bestFeatures)[res$bestFeatures[1, ] == 1]

# ---- Sequential selection ------------------------------------------------
set.seed(1)
n <- 80
reg <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n))
reg$y <- reg$x1 + reg$x2 + reg$x3 + rnorm(n, sd = 0.05)

test_that("SFS reports the value of the final subset when the last step improves it", {
  res <- sequentialForwardSelection()(reg, "y", determinationCoefficient())
  expect_equal(selectedNames(res), c("x1", "x2", "x3"))
  expect_equal(as.numeric(res$bestFitness), determinationCoefficient()(reg, "y", c("x1", "x2", "x3")))
})

test_that("SFS with stop=TRUE works with a numeric class and a maximized measure", {
  res <- sequentialForwardSelection(stop = TRUE)(reg, "y", determinationCoefficient())
  expect_equal(selectedNames(res), c("x1", "x2", "x3"))
  expect_equal(as.numeric(res$bestFitness), determinationCoefficient()(reg, "y", c("x1", "x2", "x3")))
})

test_that("SFS with stop=TRUE works with a factor class and a minimized measure", {
  res <- sequentialForwardSelection(stop = TRUE)(iris, "Species", MDLC())
  sel <- selectedNames(res)
  expect_gt(length(sel), 0)
  expect_equal(as.numeric(res$bestFitness), MDLC()(iris, "Species", sel))
  # It stops as soon as a new feature does not improve the (lower is better) value
  expect_lt(as.numeric(res$bestFitness), MDLC()(iris, "Species", "Petal.Length") + 1e-8)
})

test_that("SBS with stop=TRUE keeps coherent results", {
  res <- sequentialBackwardSelection(stop = TRUE)(reg, "y", determinationCoefficient())
  expect_equal(as.numeric(res$bestFitness), determinationCoefficient()(reg, "y", selectedNames(res)))
})

# ---- Measures whose best values are negative -----------------------------
relevant <- c("Petal.Length", "Petal.Width")
score <- function(f) sum(f %in% relevant) - 0.6 * sum(!(f %in% relevant))
negMax <- makeMeasure(function(f) score(f) - 10, "maximize")

test_that("Searches do not return an empty subset when a maximized measure is negative", {
  for (searcher in list(sequentialForwardSelection(), sequentialFloatingForwardSelection(),
                        geneticAlgorithm(popSize = 20, maxiter = 20))) {
    set.seed(1)
    res <- searcher(iris, "Species", negMax)
    expect_gt(sum(res$bestFeatures[1, ]), 0)
    expect_equal(as.numeric(res$bestFitness), negMax(iris, "Species", selectedNames(res)))
  }
  set.seed(1)
  expect_setequal(selectedNames(sequentialForwardSelection()(iris, "Species", negMax)), relevant)
  expect_setequal(selectedNames(sequentialFloatingForwardSelection()(iris, "Species", negMax)), relevant)
})

test_that("Reported fitness equals the measure on the returned subset (any sign, any target)", {
  measures <- list(
    negMax,
    makeMeasure(function(f) 10 - score(f), "minimize"),
    makeMeasure(function(f) -score(f) - 10, "minimize"),
    makeMeasure(function(f) score(f) + 10, "maximize"))
  searchers <- list(breadthFirst(), deepFirst(), sequentialForwardSelection(), sequentialBackwardSelection(),
                    sequentialFloatingForwardSelection(), sequentialFloatingBackwardSelection(),
                    hillClimbing(), geneticAlgorithm(popSize = 20, maxiter = 15), simulatedAnnealing(),
                    tabu(), antColony(), whaleOptimization(population = 15, iter = 15), LasVegas())
  for (m in measures) for (s in searchers) {
    set.seed(1)
    res <- s(iris, "Species", m)
    expect_equal(as.numeric(res$bestFitness), m(iris, "Species", selectedNames(res)))
  }
})

# ---- Individual feature selection ----------------------------------------
perFeature <- function(target) {
  m <- function(data, class, features) switch(features, Sepal.Length = 1, Sepal.Width = 2, Petal.Length = 3, Petal.Width = 4)
  attr(m, "name") <- "values"; attr(m, "shortName") <- "values"; attr(m, "target") <- target
  attr(m, "kind") <- "Individual measure"
  attr(m, "needsDataToBeDiscrete") <- FALSE; attr(m, "needsDataToBeContinuous") <- FALSE
  m
}

test_that("selectThresholdRange respects the target of the measure", {
  expect_setequal(selectThresholdRange(0.5)(iris, "Species", perFeature("maximize"))$featuresSelected, c("Petal.Length", "Petal.Width"))
  expect_setequal(selectThresholdRange(0.5)(iris, "Species", perFeature("minimize"))$featuresSelected, c("Sepal.Length", "Sepal.Width"))
})

test_that("selectPercentile selects nothing when the percentile rounds to 0 features", {
  res <- selectPercentile(5)(iris, "Species", perFeature("maximize"))
  expect_equal(sum(res$bestFeatures), 0)
  expect_length(res$featuresSelected, 0)
})

# ---- Measures -------------------------------------------------------------
test_that("cramer ignores unused factor levels of the class", {
  d <- data.frame(x = c(1, 1, 2, 2, 1, 2), y = factor(c("a", "a", "b", "b", "a", "b"), levels = c("a", "b", "c")))
  expect_equal(cramer()(d, "y", "x"), cramer()(transform(d, y = droplevels(y)), "y", "x"))
  expect_equal(cramer()(d, "y", "x"), 1)
  expect_equal(chiSquared()(d, "y", "x"), chiSquared()(transform(d, y = droplevels(y)), "y", "x"))
})

test_that("determinationCoefficient of an empty set is 0", {
  expect_equal(determinationCoefficient()(reg, "y", character(0)), 0)
})

# ---- Other searchers ------------------------------------------------------
test_that("hillClimbing works with only two features", {
  d <- irisDiscrete[, c("Petal.Length", "Petal.Width", "Species")]
  set.seed(1)
  res <- hillClimbing(start = c(1, 0))(d, "Species", giniIndex())
  expect_equal(dim(res$bestFeatures), c(1, 2))
  expect_gt(sum(res$bestFeatures), 0)
})

test_that("antColony does not depend on the position of the class column", {
  last <- irisDiscrete
  first <- irisDiscrete[, c("Species", "Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width")]
  set.seed(5); r1 <- antColony(population = 5, iter = 5)(last, "Species", giniIndex())
  set.seed(5); r2 <- antColony(population = 5, iter = 5)(first, "Species", giniIndex())
  expect_equal(r1$bestFeatures, r2$bestFeatures)
})

test_that("antColony accepts a minimized measure with a factor class", {
  set.seed(1)
  res <- antColony(population = 5, iter = 5)(iris, "Species", makeMeasure(function(f) 10 - score(f), "minimize"))
  expect_equal(dim(res$bestFeatures), c(1, 4))
})

test_that("Every method advertised by a generator can be generated by name", {
  generators <- list(filterEvaluator = filterEvaluator, searchAlgorithm = searchAlgorithm,
                     directSearchAlgorithm = directSearchAlgorithm, hybridSearchAlgorithm = hybridSearchAlgorithm)
  for (g in names(generators)) {
    for (method in attr(generators[[g]], "methods")) {
      expect_true(is.function(generators[[g]](method)), label = paste(g, method))
    }
  }
  expect_equal(attr(filterEvaluator("fscore"), "name"), attr(fscore(), "name"))
  # RFSM is kept as a short name of ReliefFeatureSetMeasure
  expect_equal(attr(filterEvaluator("RFSM"), "name"), attr(ReliefFeatureSetMeasure(), "name"))
  expect_error(filterEvaluator("cramed"), "not supported")
  expect_error(filterEvaluator("print"), "not supported")
})
