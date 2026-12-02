context("Measures against independent reference implementations")

# Small discrete dataset with 3 classes and features of varying relevance
d <- data.frame(
  a = c(1,1,1,1,2,2,2,2,3,3,3,3,1,2,3,1,2,3,1,2),
  b = c(1,2,1,2,1,2,1,2,1,2,1,2,2,2,1,1,2,1,1,2),
  n = c(1,2,3,1,2,3,1,2,3,1,2,3,1,2,3,1,2,3,1,2),
  clase = c(1,1,1,1,2,2,2,2,3,3,3,3,1,2,3,1,3,2,2,3)
)
N <- nrow(d)

H <- function(x) { p <- as.vector(table(x)) / length(x); -sum(p * log2(p)) }
key <- function(feats) apply(d[, feats, drop = FALSE], 1, paste, collapse = "|")
mi <- function(feats) H(d$clase) + H(key(feats)) - H(paste(key(feats), d$clase))

test_that("chiSquared equals stats::chisq.test statistic", {
  for (f in c("a", "b", "n")) {
    ref <- unname(suppressWarnings(chisq.test(table(d[[f]], d$clase), correct = FALSE)$statistic))
    expect_equal(chiSquared()(d, "clase", f), ref, tolerance = 1e-8)
  }
})

test_that("cramer equals sqrt(chi2 / (n * min(r-1, c-1)))", {
  for (f in c("a", "b", "n")) {
    tb <- table(d[[f]], d$clase)
    chi <- unname(suppressWarnings(chisq.test(tb, correct = FALSE)$statistic))
    ref <- sqrt(chi / (N * min(dim(tb) - 1)))
    expect_equal(cramer()(d, "clase", f), ref, tolerance = 1e-8)
  }
})

test_that("mutualInformation, gainRatio and symmetricalUncertain match entropy formulas", {
  for (feats in list("a", "b", c("a", "b"), c("a", "n"))) {
    m <- mi(feats)
    expect_equal(mutualInformation()(d, "clase", feats), m, tolerance = 1e-8)
    expect_equal(gainRatio()(d, "clase", feats), m / H(key(feats)), tolerance = 1e-8)
    expect_equal(symmetricalUncertain()(d, "clase", feats), 2 * m / (H(d$clase) + H(key(feats))), tolerance = 1e-8)
  }
})

test_that("Information measures have the expected bounds and extremes", {
  # A feature identical to the class carries all the information
  d2 <- data.frame(f = d$clase, clase = d$clase)
  expect_equal(mutualInformation()(d2, "clase", "f"), H(d$clase), tolerance = 1e-8)
  expect_equal(symmetricalUncertain()(d2, "clase", "f"), 1, tolerance = 1e-8)
  # A constant feature carries none
  d3 <- data.frame(f = rep(1, N), clase = d$clase)
  expect_equal(mutualInformation()(d3, "clase", "f"), 0, tolerance = 1e-8)
  expect_equal(gainRatio()(d3, "clase", "f"), 0)
  for (feats in list("a", "n", c("a", "b"))) {
    su <- symmetricalUncertain()(d, "clase", feats)
    expect_true(su >= 0 && su <= 1)
  }
})

test_that("Consistency measures match a group-wise computation", {
  for (feats in list("a", "b", "n", c("a", "b"), c("a", "n"))) {
    groups <- split(d$clase, key(feats))
    ie <- sum(sapply(groups, function(g) max(table(g)))) / N
    rough <- sum(sapply(groups, function(g) if (length(unique(g)) == 1) length(g) else 0)) / N
    expect_equal(IEConsistency()(d, "clase", feats), ie, tolerance = 1e-8)
    expect_equal(roughsetConsistency()(d, "clase", feats), rough, tolerance = 1e-8)
    expect_equal(binaryConsistency()(d, "clase", feats), as.numeric(ie == 1))
    expect_true(rough <= ie + 1e-12)
  }
  # A feature that is a copy of the class is perfectly consistent
  dd <- data.frame(f = d$clase, clase = d$clase)
  expect_equal(IEConsistency()(dd, "clase", "f"), 1)
  expect_equal(roughsetConsistency()(dd, "clase", "f"), 1)
  expect_equal(binaryConsistency()(dd, "clase", "f"), 1)
})

test_that("giniIndex matches sum_v P(v) * sum_c P(c|v)^2", {
  for (feats in list("a", "b", c("a", "b"))) {
    groups <- split(d$clase, key(feats))
    ref <- sum(sapply(groups, function(g) (length(g) / N) * sum((table(g) / length(g))^2)))
    expect_equal(giniIndex()(d, "clase", feats), ref, tolerance = 1e-8)
  }
  # A perfect predictor has gini 1
  expect_equal(giniIndex()(data.frame(f = d$clase, clase = d$clase), "clase", "f"), 1)
})

test_that("Measures do not depend on the order of features or rows", {
  set.seed(1)
  rows <- sample(N)
  for (m in list(IEConsistency(), roughsetConsistency(), mutualInformation(), symmetricalUncertain(), giniIndex(), gainRatio())) {
    ref <- m(d, "clase", c("a", "b"))
    expect_equal(m(d, "clase", c("b", "a")), ref, tolerance = 1e-8)
    expect_equal(m(d[rows, ], "clase", c("a", "b")), ref, tolerance = 1e-8)
  }
})

# ---- Continuous data ----
set.seed(42)
n <- 60
x1 <- rnorm(n); x2 <- rnorm(n); x3 <- rnorm(n)
yc <- factor(rep(c("p", "q"), each = n / 2))
x1 <- x1 + ifelse(yc == "p", 2, -2)           # strongly informative
x2 <- x2 + ifelse(yc == "p", 0.3, -0.3)       # weakly informative
dc <- data.frame(x1, x2, x3, yc)

test_that("fscore matches the Chen & Lin formula", {
  for (f in c("x1", "x2", "x3")) {
    x <- dc[[f]]; xp <- x[yc == "p"]; xm <- x[yc == "q"]
    ref <- ((mean(xp) - mean(x))^2 + (mean(xm) - mean(x))^2) / (var(xp) + var(xm))
    expect_equal(fscore()(dc, "yc", f), ref, tolerance = 1e-8)
  }
  v <- fscore()(dc, "yc", c("x1", "x2", "x3"))
  expect_equal(names(which.max(v)), "x1")
  expect_equal(names(which.min(v)), "x3")
})

test_that("Jd equals the Mahalanobis-like distance with pooled covariance", {
  fs <- c("x1", "x2")
  A <- as.matrix(dc[yc == "p", fs]); B <- as.matrix(dc[yc == "q", fs])
  dm <- colMeans(A) - colMeans(B)
  ref <- as.numeric(t(dm) %*% solve((cov(A) + cov(B)) / 2) %*% dm)
  expect_equal(Jd()(dc, "yc", fs), ref, tolerance = 1e-8)
  expect_gt(Jd()(dc, "yc", c("x1", "x2")), Jd()(dc, "yc", "x2"))
  expect_equal(Jd()(dc, "yc", character(0)), 0)
})

test_that("determinationCoefficient matches R^2 of the linear model", {
  dr <- data.frame(x1 = x1, x2 = x2, x3 = x3)
  dr$y <- 3 * dr$x1 - 2 * dr$x2 + rnorm(n, sd = 0.1)
  expect_equal(determinationCoefficient()(dr, "y", c("x1", "x2")), summary(lm(y ~ x1 + x2, dr))$r.squared, tolerance = 1e-10)
  expect_gt(determinationCoefficient()(dr, "y", c("x1", "x2")), 0.99)
  expect_lt(determinationCoefficient()(dr, "y", "x3"), 0.2)
  dr$exact <- 2 * dr$x1 + 1
  expect_equal(determinationCoefficient()(dr, "exact", "x1"), 1, tolerance = 1e-10)
})

test_that("relief ranks the relevant feature above noise", {
  v <- relief()(dc, "yc", c("x1", "x2", "x3"))
  expect_equal(names(which.max(v)), "x1")
  expect_gt(v[["x1"]], v[["x3"]])
})

test_that("MDLC: informative feature gets a lower description length than noise", {
  expect_lt(MDLC()(dc, "yc", "x1"), MDLC()(dc, "yc", "x3"))
})

test_that("MDLC target is consistent with its value (description length -> minimize)", {
  expect_equal(attr(MDLC(), "target"), "minimize")
})
