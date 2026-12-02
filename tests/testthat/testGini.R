context("Gini Index")

data1 <- get(load('../data/example.RData'))
data2 <- get(load("../data/example2.RData"))

test_that("Gini functions work", {
  expect_equal(giniIndex()(data1, 'clase', 'x1'), 0.3888, tolerance = 1e-3)
  expect_equal(giniIndex()(data1, 'clase', 'x2'), 0.5833, tolerance = 1e-4)
  expect_equal(giniIndex()(data1, 'clase', 'x3'), 0.5555, tolerance = 1e-3)
  expect_equal(giniIndex()(data2, 'clase', c('x2', 'x3')), 0.7777, tolerance = 1e-3)
  expect_equal(giniIndex()(data2, 'clase', c('x1', 'x3')), 0.5555, tolerance = 1e-3)
  expect_equal(giniIndex()(data2, 'clase', c('x1', 'x3', 'x5', 'x6')), 1)
})

test_that("Name is correct", {
  expect_equal(attr(giniIndex(),'name'),"Gini Index");
  expect_equal(attr(giniIndex(),'shortName'),"giniIndex");
})

test_that("A warning is raised with continuous features, but not with discrete ones", {
  expect_warning(giniIndex()(iris, "Species", c("Petal.Length", "Petal.Width")), "tends to 1 with continuous features")
  expect_warning(giniIndex()(mtcars, "cyl", c("gear", "am")), regexp = NA)
})

test_that("With continuous features the index is trivially 1 (why the warning exists)", {
  d <- data.frame(x = seq(0.5, 15, by = 0.5), y = rep(c("a", "b"), 15))
  expect_equal(suppressWarnings(giniIndex()(d, "y", "x")), 1)
})
