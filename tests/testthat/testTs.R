context("Tabu Search")

test_that("Tabu search works", {
  result <- tabu(iter = 20)(irisDiscrete, 'Species', giniIndex())
  # Gini never decreases when a feature is added, so the optimum uses every feature
  optimum <- breadthFirst()(irisDiscrete, 'Species', giniIndex())$bestFitness
  expect_equal(result$bestFitness, optimum)
  expect_equal(result$bestFitness, giniIndex()(irisDiscrete, 'Species', colnames(result$bestFeatures)[result$bestFeatures[1,] == 1]))
})

test_that("Name is set", {
  expect_equal(attr(tabu(),'name'),"Tabu Search");
  expect_equal(attr(tabu(),'shortName'),"tabu");
})