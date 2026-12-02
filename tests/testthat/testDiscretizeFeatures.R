context("Discretize features")

test_that("Equal-width intervals match a manual computation", {
  d <- data.frame(x = c(0, 1, 2, 3, 4, 5, 6) + 0.5, y = c("a", "b", "a", "b", "a", "b", "a"))
  # Width 2: [0.5,2.5], (2.5,4.5], (4.5,6.5]
  expect_equal(discretizeFeatures(d, "y", bins = 3)$x, c(1, 1, 1, 2, 2, 3, 3))
})

test_that("Equal-frequency intervals contain a similar number of examples", {
  set.seed(1)
  d <- data.frame(x = rexp(100), y = rep(c("a", "b"), 50))
  r <- discretizeFeatures(d, "y", bins = 4, method = "frequency")
  expect_equal(sort(unique(r$x)), 1:4)
  expect_true(all(abs(as.vector(table(r$x)) - 25) <= 2))
})

test_that("Result has integer codes between 1 and bins, with the same shape", {
  r <- discretizeFeatures(iris, "Species", bins = 5)
  expect_equal(dim(r), dim(iris))
  expect_equal(colnames(r), colnames(iris))
  for (f in colnames(iris)[1:4]) {
    expect_true(is.integer(r[[f]]))
    expect_true(all(r[[f]] %in% 1:5))
    expect_true(is.discrete(r[[f]]))
    # Monotone: a larger value never gets a smaller code
    expect_false(is.unsorted(r[[f]][order(iris[[f]])]))
  }
  expect_true(isDataframeDiscrete(r))
})

test_that("Class and already discrete features are not modified", {
  d <- data.frame(cont = seq(0.5, 15, by = 0.5), disc = rep(1:3, 10), fac = factor(rep(c("u", "v"), 15)), y = factor(rep(c("a", "b"), 15)))
  r <- discretizeFeatures(d, "y")
  expect_identical(r$disc, d$disc)
  expect_identical(r$fac, d$fac)
  expect_identical(r$y, d$y)
  expect_false(identical(r$cont, d$cont))
  # A numeric class is never touched either
  d$y <- seq(0.1, 3, length.out = 30)
  expect_identical(discretizeFeatures(d, "y")$y, d$y)
})

test_that("Missing values are preserved and constant features get a single interval", {
  d <- data.frame(x = c(1.5, NA, 3.2, 4.8, 2.1, 9.9), k = rep(2.5, 6), y = c("a", "b", "a", "b", "a", "b"))
  r <- discretizeFeatures(d, "y", bins = 2)
  expect_equal(is.na(r$x), is.na(d$x))
  expect_equal(r$k, rep(1, 6))
})

test_that("Discretized data fixes the Gini index degeneration", {
  expect_warning(giniIndex()(iris, "Species", "Petal.Length"), "tends to 1 with continuous features")
  expect_warning(giniIndex()(irisDiscrete, "Species", "Petal.Length"), regexp = NA)
  expect_lt(giniIndex()(irisDiscrete, "Species", "Sepal.Width"), giniIndex()(irisDiscrete, "Species", "Petal.Width"))
})

test_that("Input is validated", {
  expect_error(discretizeFeatures(iris, "nope"), "does not exist")
  expect_error(discretizeFeatures(iris, "Species", bins = 1), "at least 2")
  expect_error(discretizeFeatures(iris, "Species", method = "other"))
})
