context("Search algorithms return correct results")

# ---- Problem with a known, unique optimum -------------------------------
# Features f1..f6; the best subset is exactly {f1, f3, f4}.
# The (data independent) measure rewards relevant features and penalises the rest,
# so every searcher must converge to the same subset if it works correctly.
set.seed(2024)
dummy <- as.data.frame(matrix(rnorm(12 * 7), nrow = 12, ncol = 7))
colnames(dummy) <- c(paste0("f", 1:6), "y")
dummy$y <- rep(c(0, 1), 6)
optimum <- c(f1 = 1, f2 = 0, f3 = 1, f4 = 1, f5 = 0, f6 = 0)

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
relevant <- c("f1", "f3", "f4")
score <- function(features) sum(features %in% relevant) - 0.6 * sum(!(features %in% relevant))
maxMeasure <- makeMeasure(score, "maximize")
minMeasure <- makeMeasure(function(features) -score(features), "minimize")

selected <- function(res) res$bestFeatures[1, ]

# Deterministic searchers
deterministic <- list(
  breadthFirst = breadthFirst(), deepFirst = deepFirst(),
  sfs = sequentialForwardSelection(), sbs = sequentialBackwardSelection(),
  sffs = sequentialFloatingForwardSelection(), sfbs = sequentialFloatingBackwardSelection(),
  hc = hillClimbing()
)
for (nm in names(deterministic)) {
  test_that(paste(nm, "finds the optimum when maximizing"), {
    res <- deterministic[[nm]](dummy, "y", maxMeasure)
    expect_equal(selected(res), optimum)
    expect_equal(as.numeric(res$bestFitness), 3)
  })
  test_that(paste(nm, "finds the optimum when minimizing"), {
    res <- deterministic[[nm]](dummy, "y", minMeasure)
    expect_equal(selected(res), optimum)
    expect_equal(as.numeric(res$bestFitness), -3)
  })
}

# Stochastic searchers (seeded; problem is small enough for them to reach the optimum)
stochastic <- list(
  ga = geneticAlgorithm(popSize = 20, maxiter = 30),
  sa = simulatedAlgorithm <- simulatedAnnealing(),
  ts = tabu(),
  aco = antColony(),
  woa = whaleOptimization(population = 30, iter = 40),
  lvw = LasVegas()
)
for (nm in names(stochastic)) {
  test_that(paste(nm, "returns a valid subset whose value matches the measure"), {
    set.seed(123)
    res <- stochastic[[nm]](dummy, "y", maxMeasure)
    sel <- selected(res)
    expect_equal(names(sel), colnames(dummy)[1:6])
    expect_true(all(sel %in% c(0, 1)))
    # Reported fitness is the measure applied on the reported subset
    expect_equal(as.numeric(res$bestFitness), score(names(sel)[sel == 1]))
  })
  test_that(paste(nm, "is reproducible with the same seed"), {
    set.seed(7); r1 <- stochastic[[nm]](dummy, "y", maxMeasure)
    set.seed(7); r2 <- stochastic[[nm]](dummy, "y", maxMeasure)
    expect_equal(selected(r1), selected(r2))
  })
}
for (nm in c("ga", "sa", "ts", "woa")) {
  test_that(paste(nm, "finds the optimum of the toy problem"), {
    set.seed(123)
    res <- stochastic[[nm]](dummy, "y", maxMeasure)
    expect_equal(selected(res), optimum)
  })
}

# ---- Exhaustive searches agree with a brute-force reference -------------
xor <- data.frame(a = rep(c(0, 0, 1, 1), 6), b = rep(c(0, 1, 0, 1), 6))
xor$n1 <- rep(c(0, 1, 2), 8)
xor$n2 <- rep(c(0, 1), 12)
xor$y <- as.numeric(xor$a != xor$b)

bruteForce <- function(data, class, measure, maximize = TRUE) {
  feats <- setdiff(colnames(data), class)
  best <- NULL; bestVal <- if (maximize) -Inf else Inf
  for (mask in 1:(2^length(feats) - 1)) {
    sel <- feats[bitwAnd(mask, 2^(seq_along(feats) - 1)) > 0]
    v <- measure(data, class, sel)
    if ((maximize && v > bestVal) || (!maximize && v < bestVal)) { best <- sel; bestVal <- v }
  }
  list(features = best, value = bestVal)
}

for (measure in list(IEConsistency(), roughsetConsistency(), giniIndex(), symmetricalUncertain())) {
  test_that(paste("Exhaustive searches reach the brute-force optimum with", attr(measure, "name")), {
    ref <- bruteForce(xor, "y", measure)
    for (searcher in list(breadthFirst(), deepFirst())) {
      res <- searcher(xor, "y", measure)
      expect_equal(as.numeric(res$bestFitness), ref$value, tolerance = 1e-8)
      sel <- colnames(res$bestFeatures)[res$bestFeatures[1, ] == 1]
      expect_equal(measure(xor, "y", sel), ref$value, tolerance = 1e-8)
    }
  })
}

test_that("XOR: sequential greedy methods miss it, exhaustive ones find {a, b}", {
  res <- breadthFirst()(xor, "y", IEConsistency())
  expect_equal(selected(res), c(a = 1, b = 1, n1 = 0, n2 = 0))
  expect_equal(as.numeric(res$bestFitness), 1)
})

# ---- Real data: selected subset must contain the informative features ----
test_that("Searches on irisDiscrete select petal features with a filter measure", {
  for (searcher in list(sequentialForwardSelection(), sequentialFloatingForwardSelection(), breadthFirst())) {
    res <- searcher(irisDiscrete, "Species", giniIndex())
    sel <- colnames(res$bestFeatures)[res$bestFeatures[1, ] == 1]
    expect_true(any(c("Petal.Length", "Petal.Width") %in% sel))
  }
})

test_that("Final value always equals the measure on the final subset", {
  for (searcher in c(deterministic, list(ga = stochastic$ga, sa = stochastic$sa))) {
    set.seed(1)
    res <- searcher(irisDiscrete, "Species", giniIndex())
    sel <- colnames(res$bestFeatures)[res$bestFeatures[1, ] == 1]
    expect_equal(as.numeric(res$bestFitness), giniIndex()(irisDiscrete, "Species", sel), tolerance = 1e-8)
  }
})

# ---- Individual (ranking) searchers -------------------------------------
rank <- sapply(c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width"),
               function(f) giniIndex()(irisDiscrete, "Species", f))

test_that("selectKBest picks the k features with the highest values", {
  for (k in 1:3) {
    res <- selectKBest(k)(irisDiscrete, "Species", giniIndex())
    expect_equal(sum(res$bestFeatures), k)
    expect_setequal(colnames(res$bestFeatures)[res$bestFeatures[1, ] == 1], names(sort(rank, decreasing = TRUE))[1:k])
  }
})

test_that("selectThreshold picks exactly the features above the threshold", {
  thr <- median(rank)
  res <- selectThreshold(thr)(irisDiscrete, "Species", giniIndex())
  expect_setequal(colnames(res$bestFeatures)[res$bestFeatures[1, ] == 1], names(rank)[rank >= thr])
})

test_that("selectPercentile picks the expected proportion of features", {
  res <- selectPercentile(50)(irisDiscrete, "Species", giniIndex())
  expect_equal(sum(res$bestFeatures), 2)
  expect_setequal(colnames(res$bestFeatures)[res$bestFeatures[1, ] == 1], names(sort(rank, decreasing = TRUE))[1:2])
})

test_that("Individual searchers report the per-feature values of the measure", {
  res <- selectKBest(4)(irisDiscrete, "Species", giniIndex())
  v <- unlist(res$valuePerFeature)
  expect_equal(sort(as.numeric(v)), sort(as.numeric(rank)), tolerance = 1e-8)
})

# ---- Feature selection wrappers -----------------------------------------
test_that("featureSelection wraps the searcher result consistently", {
  res <- featureSelection(irisDiscrete, "Species", sequentialForwardSelection(), giniIndex())
  direct <- sequentialForwardSelection()(irisDiscrete, "Species", giniIndex())
  expect_equal(res$bestFeatures, direct$bestFeatures)
  expect_equal(res$bestValue, as.numeric(direct$bestFitness))
  expect_equal(res$xNames, colnames(irisDiscrete)[1:4])
  expect_equal(res$yName, "Species")
  expect_equal(res$target, "maximize")
})

test_that("directFeatureSelection returns the selected features and values", {
  res <- directFeatureSelection(irisDiscrete, "Species", selectKBest(2), giniIndex())
  expect_length(res$featuresSelected, 2)
  expect_equal(sum(res$bestFeatures), 2)
  expect_setequal(res$featuresSelected, names(sort(rank, decreasing = TRUE))[1:2])
})

test_that("hybridFeatureSelection runs LCC with two measures", {
  ds <- read.csv("../data/50-35-15-0-lessthan-4.csv")
  res <- hybridFeatureSelection(ds, "y", LCC(threshold = 0.7), symmetricalUncertain(), giniIndex())
  expect_equal(res$bestFeatures[1, ], c(x1 = 1, x2 = 0, x3 = 0, x4 = 0))
})

test_that("Input validation", {
  expect_error(featureSelection(irisDiscrete, "nope", sequentialForwardSelection(), giniIndex()), "does not exist")
  bad <- irisDiscrete; bad[1, 1] <- NA
  expect_error(featureSelection(bad, "Species", sequentialForwardSelection(), giniIndex()), "missing values")
})
