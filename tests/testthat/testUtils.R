context("Internal helpers")

test_that("rowKeys gives equal keys only to equal rows", {
  d <- data.frame(a = c(1, 1, 2, 1), b = c("x", "y", "x", "x"))
  k <- rowKeys(d)
  expect_equal(k[1] == k[4], TRUE)
  expect_equal(length(unique(k)), 3)
  # Values that look alike once concatenated are not mixed up
  e <- data.frame(a = c("1", "11"), b = c("11", "1"))
  expect_equal(length(unique(rowKeys(e))), 2)
  # Without columns every row is equal
  expect_equal(rowKeys(d[, character(0), drop = FALSE]), rep("", 4))
})

test_that("contingencyTable counts the examples of each group and class", {
  d <- data.frame(a = c(1, 1, 2, 2, 2), b = c(0, 0, 0, 1, 1), y = c("p", "q", "p", "p", "q"))
  tab <- contingencyTable(d, "y", "a")
  expect_equal(dim(tab), c(2, 2))
  expect_equal(sum(tab), 5)
  expect_equal(unname(sort(rowSums(tab))), c(2, 3))
  tab2 <- contingencyTable(d, "y", c("a", "b"))
  expect_equal(dim(tab2), c(3, 2))
  expect_equal(unname(colSums(tab2)), c(3, 2))
  # Without features there is a single group
  expect_equal(dim(contingencyTable(d, "y", character(0))), c(1, 2))
})

test_that("subsetMatrix marks the selected features", {
  m <- subsetMatrix(c("a", "b", "c"), c("c", "a"))
  expect_equal(m, matrix(c(1, 0, 1), nrow = 1, dimnames = list(NULL, c("a", "b", "c"))))
  expect_equal(sum(subsetMatrix(c("a", "b"), NULL)), 0)
})

test_that("isMaximize uses the target and falls back on the class type", {
  max <- function(t) { f <- function(...) 0; attr(f, "target") <- t; f }
  expect_true(isMaximize(max("maximize"), iris, "Sepal.Length"))
  expect_false(isMaximize(max("minimize"), iris, "Species"))
  expect_true(isMaximize(max(NULL), iris, "Species"))
  expect_false(isMaximize(max(NULL), iris, "Sepal.Length"))
})

test_that("Comparison helpers respect the direction", {
  expect_true(isBetter(2, 1, TRUE)); expect_false(isBetter(1, 1, TRUE)); expect_true(isBetter(1, 2, FALSE))
  expect_true(isNoWorse(1, 1, TRUE)); expect_true(isNoWorse(1, 1, FALSE)); expect_false(isNoWorse(2, 1, FALSE))
  expect_equal(bestIndex(c(1, 3, 3, 2), TRUE), 2)
  expect_equal(bestIndex(c(2, 1, 1, 3), FALSE), 2)
})

test_that("evaluateIndividualFeatures sorts from the best to the worst", {
  v <- evaluateIndividualFeatures(iris, "Species", fscore2 <- (function() {
    f <- function(data, class, features) switch(features, Sepal.Length = 1, Sepal.Width = 4, Petal.Length = 3, Petal.Width = 2)
    attr(f, "target") <- "maximize"; f })())
  expect_equal(names(v), c("Sepal.Width", "Petal.Length", "Petal.Width", "Sepal.Length"))
  expect_equal(unname(v), c(4, 3, 2, 1))
})

test_that("describeEvaluator tells wrappers and filters apart", {
  expect_equal(describeEvaluator(giniIndex()), list(type = "Filter", method = "Gini Index"))
  skip_if_not_installed("caret")
  w <- wrapperEvaluator("knn", list(method = "cv", number = 2), list())
  expect_equal(describeEvaluator(w)$type, "Wrapper")
})

test_that("Measures give the same value regardless of the number of groups (large dataset)", {
  set.seed(1)
  d <- data.frame(a = sample(1:5, 5000, TRUE), b = sample(1:5, 5000, TRUE))
  d$y <- factor(ifelse(d$a + sample(0:1, 5000, TRUE) > 3, "p", "q"))
  # Reference computed group by group with base R
  groups <- split(d$y, interaction(d$a, d$b, drop = TRUE))
  ref <- sum(sapply(groups, function(g) max(table(g)))) / nrow(d)
  expect_equal(IEConsistency()(d, "y", c("a", "b")), ref)
})
