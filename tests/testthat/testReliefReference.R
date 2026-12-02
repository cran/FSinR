context("Relief: reference implementation and pinned results")

# ---- Data ---------------------------------------------------------------
makeReliefData <- function() {
  set.seed(11)
  n <- 40
  d <- data.frame(a = rnorm(n), b = runif(n), c = rnorm(n))
  d$cls <- factor(ifelse(d$a + rnorm(n, sd = .5) > 0, "u", "v"))
  d$reg <- d$a * 2 + d$b + rnorm(n, sd = .2)
  d$f <- factor(sample(c("x", "y", "z"), n, TRUE))
  d$cls3 <- factor(sample(c("p", "q", "r"), n, TRUE, prob = c(.5, .3, .2)))
  d$withNA <- d$a; d$withNA[c(3, 17, 30)] <- NA
  d$fNA <- d$f; d$fNA[c(5, 9)] <- NA
  d$const <- 3
  d$zero <- 0
  d
}
d <- makeReliefData()
n <- nrow(d)
minmax <- function(v) (v - min(v)) / (max(v) - min(v))

# ---- Independent implementations (plain loops, no sampling: every example is used) ----
reliefClassificationReference <- function(data, class, features, k = 5) {
  X <- sapply(data[, features, drop = FALSE], minmax)
  y <- data[[class]]
  prob <- as.vector(table(y)) / length(y)
  names(prob) <- levels(y)
  w <- numeric(length(features))
  for (i in seq_len(nrow(X))) {
    own <- as.character(y[i])
    for (cl in levels(y)) {
      candidates <- setdiff(which(y == cl), i)
      dist <- rowSums((X[candidates, , drop = FALSE] - matrix(X[i, ], nrow = length(candidates), ncol = ncol(X), byrow = TRUE))^2)
      nearest <- candidates[order(dist)[seq_len(min(k, length(candidates)))]]
      diffs <- colMeans(abs(X[nearest, , drop = FALSE] - matrix(X[i, ], nrow = length(nearest), ncol = ncol(X), byrow = TRUE)))
      if (cl == own) {
        w <- w - diffs
      } else {
        w <- w + diffs * prob[[cl]] / (1 - prob[[own]])
      }
    }
  }
  unname(w / nrow(X))
}

# RReliefF (Robnik-Sikonja and Kononenko, 1997) with uniform weights 1/k for the k nearest neighbours:
# every accumulator (N_dC, N_dA, N_dC&dA) adds the differences divided by k.
reliefRegressionReference <- function(data, class, features, k = 5) {
  X <- sapply(data[, features, drop = FALSE], minmax)
  y <- minmax(data[[class]])
  m <- nrow(X)
  ndc <- 0; nda <- numeric(ncol(X)); ndcda <- numeric(ncol(X))
  for (i in seq_len(m)) {
    candidates <- setdiff(seq_len(m), i)
    dist <- rowSums((X[candidates, , drop = FALSE] - matrix(X[i, ], nrow = length(candidates), ncol = ncol(X), byrow = TRUE))^2)
    for (j in candidates[order(dist)[seq_len(k)]]) {
      classDiff <- abs(y[i] - y[j])
      ndc <- ndc + classDiff / k
      attrDiff <- abs(X[i, ] - X[j, ]) / k
      nda <- nda + attrDiff
      ndcda <- ndcda + classDiff * attrDiff
    }
  }
  unname(ndcda / ndc - (nda - ndcda) / (m - ndc))
}

all.examples <- n + 10 # a sample size above the number of examples makes relief use every example

test_that("Classification matches the reference implementation (2 classes)", {
  expect_equal(unname(relief(sample.size = all.examples)(d, "cls", c("a", "b", "c"))),
               reliefClassificationReference(d, "cls", c("a", "b", "c")), tolerance = 1e-10)
})

test_that("Classification matches the reference implementation (3 classes, k = 3)", {
  expect_equal(unname(relief(neighbours.count = 3, sample.size = all.examples)(d, "cls3", c("a", "b", "c"))),
               reliefClassificationReference(d, "cls3", c("a", "b", "c"), k = 3), tolerance = 1e-10)
})

test_that("Relief of a single feature is a value, and of several features a named vector", {
  one <- relief(sample.size = all.examples)(d, "cls", "a")
  expect_length(one, 1)
  expect_null(names(one))
  several <- relief(sample.size = all.examples)(d, "cls", c("a", "b"))
  expect_equal(names(several), c("a", "b"))
})

test_that("Regression (numeric class) matches the reference implementation", {
  expect_equal(unname(relief(sample.size = all.examples)(d, "reg", c("a", "b", "c"))),
               reliefRegressionReference(d, "reg", c("a", "b", "c")), tolerance = 1e-10)
})

test_that("Regression relief ranks the relevant feature first", {
  v <- relief(sample.size = all.examples)(d, "reg", c("a", "b", "c"))
  expect_equal(names(which.max(v)), "a")
  expect_false(all(v == 0))
})

test_that("A relevant feature gets a higher weight than noise", {
  v <- relief(sample.size = all.examples)(d, "cls", c("a", "c"))
  expect_gt(v[["a"]], v[["c"]])
})

# ---- Pinned results (random sampling, mixed types, missing values, constants) ----
test_that("Pinned: sampled classification", {
  set.seed(1); expect_equal(unname(relief()(d, "cls", c("a", "b", "c"))), c(0.0799658310, 0.0071192591, -0.0061535959), tolerance = 1e-8)
  set.seed(1); expect_equal(unname(relief(sample.size = 100)(d, "cls", c("a", "b", "c"))), c(0.0778885814, 0.0267527880, 0.0340393989), tolerance = 1e-8)
  set.seed(1); expect_equal(unname(relief(neighbours.count = 3, sample.size = 25)(d, "cls3", c("a", "b", "c"))), c(0.0048887160, 0.0233956373, 0.0298407350), tolerance = 1e-8)
})

test_that("Pinned: factor features, missing values and constants", {
  set.seed(1); expect_equal(unname(relief(sample.size = 30)(d, "cls", c("a", "f"))), c(0.0640233756, 0.1533333333), tolerance = 1e-8)
  set.seed(1); expect_equal(unname(relief(sample.size = 30)(d, "cls", c("a", "withNA"))), c(0.0914314945, 0.0914314945), tolerance = 1e-8)
  set.seed(1); expect_equal(unname(relief(sample.size = 30)(d, "cls", c("f", "fNA"))), c(0.1533333333, 0.1361904762), tolerance = 1e-8)
  set.seed(1); expect_equal(unname(relief(sample.size = 30)(d, "cls", c("a", "const"))), c(0.0972709993, 0), tolerance = 1e-8)
  set.seed(1); expect_equal(unname(relief(sample.size = 30)(d, "cls", c("a", "zero"))), c(0.0972709993, 0), tolerance = 1e-8)
})

test_that("Pinned: single feature, normalized and degenerate sample sizes", {
  set.seed(1); expect_equal(relief()(d, "cls", "a"), 0.0753998091, tolerance = 1e-8)
  set.seed(1); expect_equal(unname(normalizedRelief()(d, "cls", c("a", "b"))), c(0.5425483133, 0.5003846724), tolerance = 1e-8)
  set.seed(1); expect_equal(unname(relief(sample.size = 0)(d, "cls", c("a", "b"))), c(0.2646551544, 0.1243219285), tolerance = 1e-8)
})

test_that("Pinned: iris with a sample as large as the dataset (sampling with replacement)", {
  set.seed(1)
  expect_equal(unname(relief(sample.size = 150)(iris, "Species", colnames(iris)[1:4])),
               c(0.1591296296, 0.1465833333, 0.3580564972, 0.3614166667), tolerance = 1e-8)
})

test_that("Results do not depend on the position of the class column", {
  set.seed(1); a <- relief(sample.size = 30)(d, "cls", c("a", "b"))
  set.seed(1); b <- relief(sample.size = 30)(d[, c("cls", "b", "a")], "cls", c("a", "b"))
  expect_equal(a, b)
})
