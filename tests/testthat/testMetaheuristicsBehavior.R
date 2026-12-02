context("Metaheuristics: behaviour")

algorithms <- list(
  ga = geneticAlgorithm(popSize = 10, maxiter = 8), sa = simulatedAnnealing(), ts = tabu(iter = 10),
  hc = hillClimbing(), woa = whaleOptimization(population = 8, iter = 6),
  aco = antColony(population = 5, iter = 4), lv = LasVegas(K = 10))
featureCols <- paste0("f", 1:6)
chosen <- function(res) names(res$bestFeatures[1, ])[res$bestFeatures[1, ] == 1]

# ---- Pinned results of the toy problem (seeded) ---------------------------
pinnedMax <- list(ga = "101000", sa = "101100", ts = "101100", hc = "101100", woa = "001100", aco = "111101", lv = "101010")
pinnedMaxFitness <- c(ga = 2, sa = 3, ts = 3, hc = 3, woa = 2, aco = 1.8, lv = 1.4)
pinnedMin <- list(ga = "101000", sa = "101100", ts = "101100", hc = "101100", woa = "001100", aco = "111101", lv = "101010")
pinnedMinFitness <- c(ga = -2, sa = -3, ts = -3, hc = -3, woa = -2, aco = -1.8, lv = -1.4)

for (nm in names(algorithms)) {
  test_that(paste(nm, "gives the same result as before (maximizing, seed 123)"), {
    set.seed(123)
    res <- algorithms[[nm]](toyData, "y", toyMax)
    expect_equal(paste(res$bestFeatures[1, ], collapse = ""), pinnedMax[[nm]])
    expect_equal(as.numeric(res$bestFitness), pinnedMaxFitness[[nm]])
  })
  test_that(paste(nm, "gives the same result as before (minimizing, seed 123)"), {
    set.seed(123)
    res <- algorithms[[nm]](toyData, "y", toyMin)
    expect_equal(paste(res$bestFeatures[1, ], collapse = ""), pinnedMin[[nm]])
    expect_equal(as.numeric(res$bestFitness), pinnedMinFitness[[nm]])
  })
  test_that(paste(nm, "returns a 0/1 matrix with one column per feature"), {
    set.seed(1)
    res <- algorithms[[nm]](toyData, "y", toyMax)
    expect_true(is.matrix(res$bestFeatures))
    expect_equal(colnames(res$bestFeatures), featureCols)
    expect_true(all(res$bestFeatures %in% c(0, 1)))
    expect_true(all(rowSums(res$bestFeatures) > 0))
  })
  test_that(paste(nm, "rejects individual measures"), {
    ind <- toyMax; attr(ind, "kind") <- "Individual measure"
    expect_error(algorithms[[nm]](toyData, "y", ind), "Only feature set measures")
  })
  test_that(paste(nm, "does not depend on the position of the class column"), {
    set.seed(5); a <- algorithms[[nm]](toyData, "y", toyMax)
    set.seed(5); b <- algorithms[[nm]](toyData[, c("y", featureCols)], "y", toyMax)
    expect_equal(a$bestFeatures, b$bestFeatures)
    expect_equal(a$bestFitness, b$bestFitness)
  })
}

# ---- Easy problems: reaching the optimum ----------------------------------
test_that("Hill climbing, tabu and GA reach the optimum when minimizing", {
  set.seed(3)
  expect_equal(chosen(hillClimbing()(toyData, "y", toyMin)), toyRelevant)
  expect_equal(chosen(tabu()(toyData, "y", toyMin)), toyRelevant)
  expect_equal(chosen(geneticAlgorithm(popSize = 20, maxiter = 30)(toyData, "y", toyMin)), toyRelevant)
})

test_that("Whale optimization and annealing reach the optimum with enough effort", {
  set.seed(123)
  expect_equal(chosen(whaleOptimization(population = 30, iter = 40)(toyData, "y", toyMax)), toyRelevant)
  set.seed(123)
  expect_equal(chosen(simulatedAnnealing()(toyData, "y", toyMax)), toyRelevant)
})

# ---- Traces and search progress ------------------------------------------
test_that("Genetic algorithm returns the final population with its fitness", {
  set.seed(1)
  res <- geneticAlgorithm(popSize = 10, maxiter = 5)(toyData, "y", toyMax)
  expect_equal(dim(res$population), c(10, 7))
  expect_equal(colnames(res$population), c(paste0("x", 1:6), "fitness"))
  expect_true(res$bestFitness >= max(res$population[, "fitness"]) - 1e-12)
})

test_that("Whale optimization keeps one population per iteration and never loses the best", {
  set.seed(1)
  res <- whaleOptimization(population = 8, iter = 6)(toyData, "y", toyMax)
  expect_length(res$popIter, 7)
  expect_equal(names(res$popIter)[1:2], c("InitialIteration", "Iteration1"))
  for (pop in res$popIter) {
    expect_equal(dim(pop), c(8, 7))
    expect_true(all(pop[, 1:6] %in% c(0, 1)))
    expect_true(all(rowSums(pop[, 1:6]) > 0))
    expect_true(res$bestFitness >= max(pop[, "whalesFitness"]) - 1e-12)
  }
})

test_that("Ant colony keeps one population and pheromone matrix per iteration", {
  set.seed(1)
  res <- antColony(population = 5, iter = 4)(toyData, "y", toyMax)
  expect_length(res$antsIter, 4)
  expect_length(res$pheromoneIter, 4)
  expect_equal(dim(res$antsIter[[1]]), c(5, 7))
  expect_equal(dim(res$pheromoneIter[[1]]), c(12, 12))
  pheromone <- unlist(res$pheromoneIter)
  expect_true(all(pheromone[!is.na(pheromone)] >= 0 & pheromone[!is.na(pheromone)] <= 1))
  expect_true(res$bestFitness >= max(sapply(res$antsIter, function(p) max(p[, "antsFitness"]))) - 1e-12)
})

for (mode in 1:4) {
  test_that(paste("Ant colony works in heuristic mode", mode), {
    set.seed(1)
    res <- antColony(population = 4, iter = 3, mode = mode)(irisDiscrete, "Species", IEConsistency())
    expect_equal(dim(res$bestFeatures), c(1, 4))
    expect_equal(as.numeric(res$bestFitness), IEConsistency()(irisDiscrete, "Species", chosen(res)))
  })
}

test_that("Las Vegas keeps a trace where the best value never gets worse", {
  set.seed(1)
  res <- LasVegas(K = 10)(toyData, "y", toyMax)
  tr <- res$trace
  expect_equal(colnames(tr), c("iter", "k", paste0("x", 1:6), "fitness"))
  expect_equal(tr[, "iter"], seq_len(nrow(tr)))
  expect_false(is.unsorted(tr[, "fitness"]))
  expect_true(res$initialFitness <= res$bestFitness)
  # It stops after K iterations without improvement
  expect_equal(tail(tr[, "k"], 1), 10)
  expect_true(all(tr[-nrow(tr), "k"] < 10))
})

test_that("Las Vegas starts from the given subset", {
  set.seed(1)
  res <- LasVegas(start = c(1, 1, 1, 1, 1, 1), K = 5)(toyData, "y", toyMax)
  expect_equal(res$initialVector, c(1, 1, 1, 1, 1, 1))
  expect_equal(res$initialFitness, toyScore(featureCols))
})

test_that("Hill climbing never ends worse than where it started", {
  set.seed(1)
  res <- hillClimbing(start = c(0, 1, 0, 0, 1, 1))(toyData, "y", toyMax)
  expect_equal(unname(res$initialVector[[1]]), c(0, 1, 0, 0, 1, 1))
  expect_equal(res$initialFitness[[1]], toyScore(c("f2", "f5", "f6")))
  expect_gte(res$bestFitness, res$initialFitness[[1]])
})

test_that("Hill climbing with several repetitions keeps the best one", {
  set.seed(2)
  res <- hillClimbing(repeats = 4)(toyData, "y", toyMax)
  expect_length(res$initialVector, 4)
  expect_equal(names(res$initialVector), paste0("Repetition", 1:4))
  expect_equal(as.numeric(res$bestFitness), 3)
})

test_that("Simulated annealing cools down geometrically until the minimum temperature", {
  set.seed(1)
  res <- simulatedAnnealing(temperature = 1, temperature_min = 0.05, reduction = 0.5)(toyData, "y", toyMax)
  temps <- res$traceOutter[, "temperature"]
  expect_equal(temps, 0.5^(seq_along(temps) - 1))
  expect_true(all(temps > 0.05))
  expect_lte(tail(temps, 1) * 0.5, 0.05)
  expect_gte(res$bestFitness, res$initialEnergy)
})

test_that("Simulated annealing records the inner iterations", {
  set.seed(1)
  res <- simulatedAnnealing(innerIter = 3, temperature_min = 0.3, reduction = 0.5)(toyData, "y", toyMax)
  expect_equal(length(res$traceInner), nrow(res$traceOutter))
  expect_equal(nrow(res$traceInner[[1]]), 3)
  expect_equal(unname(res$traceInner[[1]][, "n_inner"]), 1:3)
})

test_that("Simulated annealing starts from the given subset", {
  set.seed(1)
  res <- simulatedAnnealing(start = c(1, 1, 1, 1, 1, 1))(toyData, "y", toyMax)
  expect_equal(res$initialVector, c(1, 1, 1, 1, 1, 1))
  expect_equal(res$initialEnergy, toyScore(featureCols))
})

test_that("Tabu search records the explored neighbours and the tabu list", {
  set.seed(1)
  res <- tabu(iter = 6, tamTabuList = 3)(toyData, "y", toyMax)
  stage <- res$basicStage
  expect_equal(names(stage$bestNeighbor)[1], "IterInitial")
  expect_equal(nrow(stage$tabuList[[1]]), 3)
  expect_equal(ncol(stage$tabuList[[1]]), 6)
  expect_equal(length(stage$bestNeighbor), length(stage$tabuList))
})

test_that("Tabu search with intensification and diversification adds stages", {
  set.seed(1)
  res <- tabu(iter = 6, intensification = 1, iterIntensification = 3, diversification = 1, iterDiversification = 3)(toyData, "y", toyMax)
  expect_true(any(grepl("intensificationStage", names(res))))
  expect_true(any(grepl("diversificationStage", names(res))))
  expect_equal(as.numeric(res$bestFitness), toyScore(chosen(res)))
})

# ---- Parameter validation -------------------------------------------------
test_that("Parameters are validated", {
  expect_error(simulatedAnnealing(temperature = -1)(toyData, "y", toyMax), "Temperature less than 0")
  expect_error(simulatedAnnealing(temperature_min = -1)(toyData, "y", toyMax), "Minimum temperature less than 0")
  expect_error(simulatedAnnealing(temperature = 1, temperature_min = 2)(toyData, "y", toyMax), "greater than temperature")
  expect_error(whaleOptimization(population = 1)(toyData, "y", toyMax), "population should be at least 2")
  expect_error(antColony(population = 1)(toyData, "y", toyMax), "population should be at least 2")
  expect_error(antColony(iter = 0)(toyData, "y", toyMax), "iterations should be at least 1")
  expect_error(antColony(p = 0)(toyData, "y", toyMax), "evaporation")
  expect_error(antColony(tmin = 1, tmax = 0.5)(toyData, "y", toyMax), "maximum value of the pheromone")
  expect_error(antColony(t0 = 2)(toyData, "y", toyMax), "initial pheromone")
  expect_error(antColony(a = -1)(toyData, "y", toyMax), "value of a")
  expect_error(antColony(b = -1)(toyData, "y", toyMax), "value of b")
  expect_error(antColony(mode = 5)(toyData, "y", toyMax), "Invalid mode")
  expect_error(antColony()(iris, "Species", toyMax), NA)
  expect_error(antColony()(data.frame(a = factor(c("u", "v", "u")), b = 1:3, y = c(1, 2, 3)), "y", toyMax), "must contain numerical values")
  expect_error(hillClimbing(nneigh = 0)(toyData, "y", toyMax), "number of neighbors")
  expect_error(hillClimbing(nneigh = 99)(toyData, "y", toyMax), "number of neighbors")
  expect_error(hillClimbing(start = c(1, 0))(toyData, "y", toyMax), "initial vector")
  expect_error(hillClimbing(repeats = 0)(toyData, "y", toyMax), "repetitions")
  expect_error(tabu(numNeigh = 0)(toyData, "y", toyMax), "number of neighbors")
  expect_error(tabu(tamTabuList = 1000)(toyData, "y", toyMax), "taboo list")
  expect_error(LasVegas(K = 0)(toyData, "y", toyMax), "at least 1")
})

test_that("Tabu search works examining a single neighbour per iteration", {
  set.seed(1)
  res <- tabu(numNeigh = 1, iter = 10)(toyData, "y", toyMax)
  expect_equal(dim(res$bestFeatures), c(1, 6))
  expect_equal(as.numeric(res$bestFitness), toyScore(chosen(res)))
})

test_that("Tabu search stops after the given number of iterations without improvement", {
  set.seed(1)
  res <- tabu(iter = 50, iterNoImprovement = 2)(toyData, "y", toyMax)
  expect_lt(length(res$basicStage$bestNeighbor), 51)
})

test_that("Hill climbing trace records only the moves, each one better than the last", {
  set.seed(1)
  res <- hillClimbing(start = c(0, 1, 0, 0, 1, 1))(toyData, "y", toyMax)
  tr <- res$trace[[1]]
  expect_equal(colnames(tr), c("iter", paste0("x", 1:6), "fitness"))
  expect_null(rownames(tr))
  expect_equal(unname(tr[, "iter"]), seq_len(nrow(tr)))
  expect_false(is.unsorted(tr[, "fitness"]))
  expect_equal(unname(tr[nrow(tr), "fitness"]), as.numeric(res$bestFitness))
})
