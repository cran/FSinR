context("Relief Feature Set Measure")

test_that("RFSM_diff works with continuous features", {
  e1 <- iris[1,]
  e2 <- iris[51,]
  f_max = max(iris[,"Petal.Length"])
  f_min = min(iris[,"Petal.Length"])
  result = abs(e1$Petal.Length - e2$Petal.Length) / (f_max - f_min)
  expect_equal(RFSM_diff(iris, "Petal.Length", e1, e2),result)
})

test_that("RFSM_diff works with discrete features", {
  e1 <- mtcars[1,]
  e2 <- mtcars[2,]
  e3 <- mtcars[4,]
  expect_equal(RFSM_diff(mtcars, "gear", e1, e2),0)
  expect_equal(RFSM_diff(mtcars, "gear", e1, e3),1)
})

test_that("RFSM_diffS works without penalization", {
  e1 <- iris[1,]
  e2 <- iris[51,]
  pl_max = max(iris[,"Petal.Length"])
  pl_min = min(iris[,"Petal.Length"])
  sl_max = max(iris[,"Sepal.Length"])
  sl_min = min(iris[,"Sepal.Length"])
  result = max(abs(e1$Petal.Length - e2$Petal.Length) / (pl_max - pl_min), abs(e1$Sepal.Length - e2$Sepal.Length) / (sl_max - sl_min))
  expect_equal(RFSM_diffS(iris, c("Petal.Length","Sepal.Length"), e1, e2),result)
})

test_that("RFSM_diffS works with penalization", {
  e1 <- iris[1,]
  e2 <- iris[51,]
  pl_max = max(iris[,"Petal.Length"])
  pl_min = min(iris[,"Petal.Length"])
  sl_max = max(iris[,"Sepal.Length"])
  sl_min = min(iris[,"Sepal.Length"])
  result = min(abs(e1$Petal.Length - e2$Petal.Length) / (pl_max - pl_min), abs(e1$Sepal.Length - e2$Sepal.Length) / (sl_max - sl_min))
  expect_equal(RFSM_diffS(iris, c("Petal.Length","Sepal.Length"), e1, e2, TRUE),result)
})

test_that("selectKNeighbours returns the k nearest examples", {
  S <- c("Petal.Length", "Sepal.Length")
  e1 <- iris[1, ]
  examples <- iris[2:5, ]
  d <- sapply(1:4, function(i) RFSM_diffS(iris, S, e1, examples[i, ]))
  result <- selectKNeighbours(iris, S, examples, e1, 2)
  expect_equal(nrow(result), 2)
  expect_equal(sort(result$rfsm_distance), sort(d)[1:2])
  # None of the discarded examples is nearer than the selected ones
  expect_true(max(result$rfsm_distance) <= min(d[!(d %in% result$rfsm_distance)]) + 1e-12)
})

test_that("selectKNeighbours returns exactly k examples even with ties", {
  d <- data.frame(a = c(0, 0.1, 0.1, 0.1, 0.1, 1.5), b = c(0, 0, 0, 1, 1, 1))
  result <- selectKNeighbours(d, "a", d[2:6, "a", drop = FALSE], d[1, "a", drop = FALSE], 2)
  expect_equal(nrow(result), 2)
  expect_equal(result$rfsm_distance, rep(0.1 / 1.5, 2), tolerance = 1e-8)
})

test_that("selectKNeighbours does not fail if there are less than k examples", {
  d <- data.frame(a = c(0, 0.1, 1.5), b = c(0, 0, 1))
  result <- selectKNeighbours(d, "a", d[2:3, "a", drop = FALSE], d[1, "a", drop = FALSE], 5)
  expect_equal(nrow(result), 2)
})

test_that("ReliefFeatureSetMeasure ranks a relevant feature above noise", {
  set.seed(10)
  n <- 120
  cls <- factor(rep(c("a", "b"), each = n / 2))
  d <- data.frame(good = rnorm(n) + ifelse(cls == "a", 3, -3), noise = rnorm(n), cls = cls)
  set.seed(1); good <- ReliefFeatureSetMeasure(iterations = 40)(d, "cls", "good")
  set.seed(1); noise <- ReliefFeatureSetMeasure(iterations = 40)(d, "cls", "noise")
  expect_gt(good, noise)
  expect_gt(good, 0)
})

test_that("normalizedReliefFeatureSetMeasure uses its parameters", {
  set.seed(3); raw <- ReliefFeatureSetMeasure(iterations = 3, kNeightbours = 2)(iris, "Species", c("Petal.Length", "Sepal.Width"))
  set.seed(3); norm <- normalizedReliefFeatureSetMeasure(iterations = 3, kNeightbours = 2)(iris, "Species", c("Petal.Length", "Sepal.Width"))
  expect_equal(norm, raw / 2 + 0.5)
})

test_that("ReliefFeatureSetMeasure measure returns 0 on empty set", {
  expect_equal( ReliefFeatureSetMeasure()(iris, 'Species', c()), 0)
})


test_that("ReliefFeatureSetMeasure works with 1 feature", {
  result <- ReliefFeatureSetMeasure()(iris, 'Species', c('Petal.Length'))
  expect_gte(result, -1)
  expect_lte(result, 1)
})

test_that("ReliefFeatureSetMeasure works multiple features", {
  result <- ReliefFeatureSetMeasure()(iris, 'Species', c('Sepal.Length','Petal.Length'))
  expect_gte(result, -1)
  expect_lte(result, 1)
})

test_that("ReliefFeatureSetMeasure works with all features", {
  result <- ReliefFeatureSetMeasure()(iris, 'Species', c('Sepal.Length','Sepal.Width','Petal.Length','Petal.Width'))
  expect_gte(result, -1)
  expect_lte(result, 1)
})

test_that("Name is set", {
  expect_equal(attr(ReliefFeatureSetMeasure(),'name'),"ReliefFeatureSetMeasure");
  expect_equal(attr(ReliefFeatureSetMeasure(),'shortName'),"RFSM");
})