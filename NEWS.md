# FSinR 3.0.0

This release fixes bugs that changed the results of several measures and
search algorithms. Results obtained with earlier versions may differ.

## Breaking changes

* `MDLC()` now has `target = "minimize"`. It returns a description length
  (lower is better), but was marked as "maximize", so search algorithms
  preferred the worst feature subsets.
* `relief()` with a numeric class (RReliefF) always returned 0. It now returns
  the correct weights, and the class difference is divided by `k` like the
  other accumulators.
* `giniIndex()` warns when features are continuous (the index tends to 1).
  Features should be discrete; see `discretizeFeatures()`.
* The `verbose` output of every search algorithm (including the progress of
  `geneticAlgorithm()`) is now sent with `message()` instead of being printed
  with `cat()`, so it can be silenced with `suppressMessages()`. Code that
  captured it with `capture.output()` must use `type = "message"`.

## New features

* `discretizeFeatures()` converts continuous features into integer codes
  `1..bins` (equal-width or equal-frequency intervals), for the measures
  that need discrete data.

## Bug fixes

### Search algorithms

* `sequentialForwardSelection()`: the returned `bestFitness` was not the value
  of the returned subset when the last step improved it; `stop = TRUE` used
  the class type instead of the measure target, returning an empty set with
  numeric classes or minimized measures.
* `sequentialForwardSelection()`, `sequentialFloatingForwardSelection()` and
  `geneticAlgorithm()` scored the empty set as 0, so maximized measures with
  negative values returned an empty subset. They now start from `-Inf`.
  `sequentialFloatingForwardSelection()` no longer requires a positive value
  to exclude a feature.
* `sequentialFloatingForwardSelection()` and
  `sequentialFloatingBackwardSelection()` skip the feature just included or
  removed instead of evaluating it again.
* `antColony()` used the last column as the class and inferred the problem
  type from the measure target; the pheromone deposit was negative with
  negative measure values.
* `hillClimbing()` failed with few features.
* `tabu()`: when minimizing, `iterNoImprovement` counted improvements as
  non-improvements; `numNeigh = 1` and `tamTabuList = 1` failed.
* `tabu()` intensification stage:
  * it did not start from a solution of the intermediate memory without the
    excluded features: with one such solution it kept the last position,
    and with several it picked a random row of the whole memory;
  * it failed when the intermediate memory was not full, and excluded a wrong
    feature with `interPercentaje = 100`;
  * the start of each stage overwrote the first solution of the intermediate
    memory, which could be the best one.
* `whaleOptimization()`: when minimizing, the best whale was only updated if
  every whale improved; the exploration phase compared the whale index with a
  feature index; the number of iterations was validated with `population`.
* `simulatedAnnealing()` rejects `reduction` outside (0, 1), which looped
  forever, and `innerIter < 1`; it keeps the original column names.
* `geneticAlgorithm()`: `verbose` printed nothing in non-interactive sessions
  and when minimizing.
* `selectThresholdRange()` ignored the measure target.
* `selectPercentile()` selected one feature when the percentile rounded to 0.

### Measures

* `filterEvaluator("fscore")` and `filterEvaluator("RFSM")` failed although
  both were listed in `attr(filterEvaluator, "methods")`. The list and the
  accepted names now come from the same table; `normalizedRelief` and
  `normalizedReliefFeatureSetMeasure` are also available by name, and
  `"RFSM"` is kept as a short name of `"ReliefFeatureSetMeasure"`.
* `giniIndex()` has `needsDataToBeDiscrete = TRUE`, as it needs discrete
  features, and its warning starts like the other discrete measures.
* `ReliefFeatureSetMeasure()` picked the k farthest examples (and all ties)
  instead of the k nearest neighbours.
* `normalizedReliefFeatureSetMeasure()` ignored its parameters.
* `cramer()`: unused factor levels inflated the statistic.
* `determinationCoefficient()` failed on an empty feature set.
* `fscore()` raises a clear error with non-numeric features.

## Performance

* Consistency, Gini and information measures use a contingency table instead
  of hashing every row (about 50x faster).
* `ReliefFeatureSetMeasure()` computes all distances at once (about 80x
  faster) and `relief()` vectorizes the distance computation (about 50x
  faster), with identical results.
* `fscore()`, `Jd()`, `MDLC()` and `LCC()` use base R.

## Dependencies

* Removed `digest`, `dplyr`, `tidyr`, `prodlim`, `rlang` and `purrr` from
  Imports.
* `caret` and `e1071` moved from Imports to Suggests: they are only needed
  for wrapper measures (`e1071` only in classification problems).
  `wrapperEvaluator()` raises a clear error if they are not installed.
  Installing FSinR no longer pulls in caret and its dependencies.
* The package no longer calls `library()` on `caret` and `GA` when it is
  loaded; they are used through the namespace imports.

## Documentation

* Vignettes revised: discrete measures are used with discretized data (they
  produced 169 warnings and meaningless results on continuous data), the
  hybrid example now removes features (the previous one never reached the
  LCC threshold), results are reproducible (`set.seed()`), the wrapper
  example of the methods vignette is actually run, a table of the filter
  methods is built from their attributes, and the text matches the code.
* New `README.md` with installation and usage examples.
* Removed the outdated copies of the vignettes from `inst/` and the `NEWS`
  file, superseded by `NEWS.md`.

## Internal

* `tabu()` was rewritten (630 -> 425 lines in `localSearch.R`); apart from
  the intensification fixes above it gives the same results.
* Shared helpers replace code repeated in every search algorithm; the
  sequential, exhaustive and individual feature searches and the
  `featureSelection()` wrappers were rewritten with them.
* New tests check measures against independent reference implementations,
  search algorithms against known optima and brute force, and add
  regression tests for every fix above.

# FSinR 2.0.10

* Fixed warning "prepare_Rd: Undefined bibtex string name: october"

# FSinR 2.0.9

* Added ORCIDs to package authors description

# FSinR 2.0.8

* Fixed bugs in demos

# FSinR 2.0.7

* Outdated package updated to comply with CRAN current requirements.
