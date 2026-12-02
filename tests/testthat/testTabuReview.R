context("Tabu search review")

# Measure with many ties and local optima over 8 features (it does not depend on the data)
ruggedData <- as.data.frame(matrix(0, 4, 9, dimnames = list(NULL, c(paste0("g", 1:8), "y"))))
rugged <- makeToyMeasure(function(features) {
  k <- sum(2^(match(features, paste0("g", 1:8)) - 1))
  round(sin(k * 1.7) * 3)
})
selected <- function(neighbor) sum(neighbor[1, colnames(neighbor) != "Fitness"])

test_that("Tabu search works with a tabu list of size 1", {
  set.seed(1)
  res <- tabu(iter = 10, tamTabuList = 1)(toyData, "y", toyMax)
  expect_equal(nrow(res$basicStage$tabuList[[1]]), 1)
  expect_equal(res$bestFitness, 3)
  expect_error(tabu(tamTabuList = 0)(toyData, "y", toyMax), "at least 1")
})

test_that("Intensification starts from a solution without the excluded features", {
  # With interPercentaje = 50 only 4 of the 8 features can be used in the intensification stage
  for (seed in 1:10) {
    set.seed(seed)
    res <- tabu(iter = 8, intensification = 1, iterIntensification = 4, interPercentaje = 50)(ruggedData, "y", rugged)
    stage <- res$intensificationStage1$bestNeighbor
    expect_lte(selected(stage$IterInitial), 4)
    used <- colSums(do.call(rbind, stage))[paste0("g", 1:8)]
    expect_lte(sum(used > 0), 4)
  }
})

test_that("Intensification works with every percentage of features", {
  for (pct in c(0, 50, 100)) {
    set.seed(1)
    res <- tabu(iter = 5, intensification = 1, iterIntensification = 3, interPercentaje = pct)(toyData, "y", toyMax)
    expect_true(is.numeric(res$bestFitness))
  }
})

test_that("Intensification works when the intermediate memory is not full", {
  set.seed(1)
  res <- tabu(iter = 2, intensification = 1, iterIntensification = 3, tamIntermediateMemory = 20)(toyData, "y", toyMax)
  expect_true("intensificationStage1" %in% names(res))
})

test_that("Every stage is kept in the results with its trace", {
  set.seed(1)
  res <- tabu(iter = 4, intensification = 2, iterIntensification = 3, diversification = 2, iterDiversification = 3)(toyData, "y", toyMax)
  expect_equal(names(res), c("bestFeatures", "bestFitness", "basicStage", "intensificationStage1", "intensificationStage2",
                             "diversificationStage1", "diversificationStage2"))
  for (stage in res[-(1:2)]) {
    expect_equal(names(stage), c("bestNeighbor", "tabuList"))
    expect_equal(names(stage$bestNeighbor), names(stage$tabuList))
    expect_equal(names(stage$bestNeighbor)[1], "IterInitial")
  }
  expect_equal(dim(res$bestFeatures), c(1, 6))
})

verboseSearches <- list(
  hc = hillClimbing(verbose = TRUE), ts = tabu(iter = 3, intensification = 1, iterIntensification = 2, diversification = 1, iterDiversification = 2, verbose = TRUE),
  lv = LasVegas(K = 3, verbose = TRUE), ga = geneticAlgorithm(popSize = 10, maxiter = 2, verbose = TRUE),
  sa = simulatedAnnealing(verbose = TRUE), woa = whaleOptimization(population = 4, iter = 2, verbose = TRUE),
  aco = antColony(population = 4, iter = 2, verbose = TRUE))

for (nm in names(verboseSearches)) {
  test_that(paste(nm, "reports its progress with messages that can be silenced"), {
    set.seed(1)
    expect_message(verboseSearches[[nm]](toyData, "y", toyMax))
    set.seed(1)
    expect_silent(suppressMessages(verboseSearches[[nm]](toyData, "y", toyMax)))
  })
}
