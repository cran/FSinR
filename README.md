# FSinR: Feature Selection in R

FSinR implements feature subset selection as the combination of two
independent pieces:

* an **evaluation measure**, either a filter measure, computed from the data,
  or a wrapper measure, the performance of any model available in
  [caret](https://topepo.github.io/caret/available-models.html);
* a **search algorithm** that explores the space of feature subsets guided by
  that measure.

Any measure can be combined with any search algorithm that supports it.

## Installation

```r
install.packages("FSinR")
```

Wrapper measures need the suggested packages `caret` and, for
classification problems, `e1071`:

```r
install.packages(c("caret", "e1071"))
```

## Usage

### Search algorithm + filter measure

Consistency measures need discrete features; `discretizeFeatures()` converts
the continuous ones.

```r
library(FSinR)

irisDiscrete <- discretizeFeatures(iris, "Species")

searcher <- searchAlgorithm("sequentialForwardSelection")
evaluator <- filterEvaluator("IEConsistency")

result <- featureSelection(irisDiscrete, "Species", searcher, evaluator)
result$bestFeatures
#>      Sepal.Length Sepal.Width Petal.Length Petal.Width
#> [1,]            1           1            1           1
result$bestValue
#> [1] 0.98
```

### Search algorithm + wrapper measure

```r
evaluator <- wrapperEvaluator("knn")
result <- featureSelection(iris, "Species", searchAlgorithm("hillClimbing"), evaluator)
```

### Direct selection: rank the features individually

```r
directSearcher <- directSearchAlgorithm("selectKBest", list(k = 3))
evaluator <- filterEvaluator("determinationCoefficient")

result <- directFeatureSelection(mtcars, "mpg", directSearcher, evaluator)
result$featuresSelected
#> [1] "wt"   "cyl"  "disp"
```

### Hybrid selection

`hybridFeatureSelection()` combines an individual measure and a set measure
with the LCC algorithm.

## Available methods

| Kind | Methods |
|---|---|
| Filter measures | `binaryConsistency`, `chiSquared`, `cramer`, `determinationCoefficient`, `fscore`, `gainRatio`, `giniIndex`, `IEConsistency`, `IEPConsistency`, `Jd`, `MDLC`, `mutualInformation`, `roughsetConsistency`, `relief`, `RFSM`, `symmetricalUncertain` |
| Wrapper measures | any [caret model](https://topepo.github.io/caret/available-models.html), through `wrapperEvaluator()` |
| Search algorithms | `antColony`, `breadthFirst`, `deepFirst`, `geneticAlgorithm`, `hillClimbing`, `LasVegas`, `sequentialForwardSelection`, `sequentialBackwardSelection`, `sequentialFloatingForwardSelection`, `sequentialFloatingBackwardSelection`, `simulatedAnnealing`, `tabu`, `whaleOptimization` |
| Direct search | `selectKBest`, `selectPercentile`, `selectThreshold`, `selectThresholdRange`, `selectDifference`, `selectSlope` |
| Hybrid search | `LCC` |

The vignettes cover every method and its parameters:

```r
vignette("FSinR")
vignette("methods", package = "FSinR")
```

## Citation

```r
citation("FSinR")
```

## License

GPL-3
