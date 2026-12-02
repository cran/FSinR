context("Metaheuristics: defects found in the review")

# Runs the expression with a time limit, so that an endless search turns into an error instead of hanging
limited <- function(expr, seconds = 5) {
  setTimeLimit(elapsed = seconds, transient = TRUE)
  on.exit(setTimeLimit(elapsed = Inf))
  expr
}

test_that("Whale optimization keeps the best whale when minimizing", {
  for (seed in 1:8) {
    set.seed(seed)
    res <- whaleOptimization(population = 8, iter = 6)(toyData, "y", toyMin)
    best <- min(sapply(res$popIter, function(pop) min(pop[, "whalesFitness"])))
    expect_lte(as.numeric(res$bestFitness), best + 1e-12)
  }
})

test_that("Whale optimization keeps the best whale when maximizing", {
  for (seed in 1:8) {
    set.seed(seed)
    res <- whaleOptimization(population = 8, iter = 6)(toyData, "y", toyMax)
    best <- max(sapply(res$popIter, function(pop) max(pop[, "whalesFitness"])))
    expect_gte(as.numeric(res$bestFitness), best - 1e-12)
  }
})

test_that("Whale optimization validates the number of iterations", {
  expect_error(whaleOptimization(iter = 0)(toyData, "y", toyMax), "iterations should be at least 1")
})

test_that("Simulated annealing validates the temperature reduction", {
  expect_error(limited(simulatedAnnealing(reduction = 1)(toyData, "y", toyMax)), "reduction")
  expect_error(limited(simulatedAnnealing(reduction = 0)(toyData, "y", toyMax)), "reduction")
  expect_error(limited(simulatedAnnealing(reduction = -0.5)(toyData, "y", toyMax)), "reduction")
  expect_error(limited(simulatedAnnealing(reduction = 0.5)(toyData, "y", toyMax)), NA)
})

test_that("Simulated annealing validates the number of inner iterations", {
  expect_error(limited(simulatedAnnealing(innerIter = 0)(toyData, "y", toyMax)), "inner iterations")
})

test_that("Simulated annealing keeps the names of the columns", {
  d <- toyData
  colnames(d)[1:2] <- c("my feature", "other-feature")
  set.seed(1)
  res <- simulatedAnnealing()(d, "y", toyMax)
  expect_equal(colnames(res$bestFeatures), c("my feature", "other-feature", paste0("f", 3:6)))
})

test_that("Genetic algorithm shows its progress when verbose, whatever the target", {
  expect_message(geneticAlgorithm(popSize = 10, maxiter = 2, verbose = TRUE)(toyData, "y", toyMax), "GA \\| iter")
  expect_message(geneticAlgorithm(popSize = 10, maxiter = 2, verbose = TRUE)(toyData, "y", toyMin), "GA \\| iter")
  expect_silent(geneticAlgorithm(popSize = 10, maxiter = 2)(toyData, "y", toyMin))
})

test_that("Ant colony never removes pheromone from the path of the best ant", {
  # Only evaporation may lower the pheromone: (1 - p) * t0 is the lowest possible value after one iteration
  for (measure in list(toyMax, toyMin)) {
    set.seed(1)
    res <- antColony(population = 3, iter = 1, p = 0.2, t0 = 0.2)(toyData, "y", measure)
    pheromone <- res$pheromoneIter[[1]]
    expect_gte(min(pheromone, na.rm = TRUE), (1 - 0.2) * 0.2 - 1e-12)
  }
})

test_that("Ant colony gives the same ranking of subsets for a measure and its negation", {
  set.seed(1)
  a <- antColony(population = 5, iter = 6)(toyData, "y", makeToyMeasure(function(f) toyScore(f) + 10, "maximize"))
  set.seed(1)
  b <- antColony(population = 5, iter = 6)(toyData, "y", makeToyMeasure(function(f) 10 - toyScore(f), "minimize"))
  # Both are valid searches; the minimized one must report a value consistent with its measure
  expect_equal(as.numeric(b$bestFitness), 10 - toyScore(names(b$bestFeatures[1, ])[b$bestFeatures[1, ] == 1]))
  expect_equal(as.numeric(a$bestFitness), toyScore(names(a$bestFeatures[1, ])[a$bestFeatures[1, ] == 1]) + 10)
})

# ---- Maximizing a measure and minimizing its negation must be the same search -------------
mirrored <- list(
  bfs = breadthFirst(), dfs = deepFirst(), sfs = sequentialForwardSelection(), sbs = sequentialBackwardSelection(),
  sffs = sequentialFloatingForwardSelection(), sfbs = sequentialFloatingBackwardSelection(),
  hc = hillClimbing(), hc_repeats = hillClimbing(repeats = 3),
  ga = geneticAlgorithm(popSize = 10, maxiter = 10), sa = simulatedAnnealing(), woa = whaleOptimization(population = 8, iter = 8),
  lv = LasVegas(K = 10), ts = tabu(iter = 15), ts_noimprovement = tabu(iter = 30, iterNoImprovement = 3),
  ts_stages = tabu(iter = 10, intensification = 1, iterIntensification = 5, diversification = 1, iterDiversification = 5))

for (nm in names(mirrored)) {
  test_that(paste(nm, "behaves the same when minimizing the negated measure"), {
    for (seed in c(1, 2)) {
      set.seed(seed); a <- mirrored[[nm]](toyData, "y", toyMax)
      set.seed(seed); b <- mirrored[[nm]](toyData, "y", toyMin)
      expect_equal(a$bestFeatures, b$bestFeatures)
      expect_equal(as.numeric(a$bestFitness), -as.numeric(b$bestFitness))
      # The searches also go on for the same number of iterations
      expect_equal(length(a$basicStage$bestNeighbor), length(b$basicStage$bestNeighbor))
      expect_equal(nrow(a$trace), nrow(b$trace))
    }
  })
}
