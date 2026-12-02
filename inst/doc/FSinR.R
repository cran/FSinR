## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)
# Wrapper measures need the caret and e1071 packages (suggested, not required)
has_caret <- requireNamespace("caret", quietly = TRUE) && requireNamespace("e1071", quietly = TRUE)

## ----eval = FALSE, 'Install package'------------------------------------------
# install.packages("FSinR")

## ----eval = FALSE, 'Install suggested packages'-------------------------------
# install.packages(c("caret", "e1071"))

## ----'Filter methods table'---------------------------------------------------
library(FSinR)

methods <- attr(filterEvaluator, "methods")
describe <- function(method) {
  measure <- filterEvaluator(method)
  data.frame(
    Method = method,
    Kind = attr(measure, "kind"),
    Target = attr(measure, "target"),
    Data = if (attr(measure, "needsDataToBeDiscrete")) "discrete"
           else if (attr(measure, "needsDataToBeContinuous")) "continuous"
           else "any"
  )
}
knitr::kable(do.call(rbind, lapply(methods, describe)))

## ----'Discretize'-------------------------------------------------------------
irisDiscrete <- discretizeFeatures(iris, "Species", bins = 3)
head(irisDiscrete, 3)

## ----echo = FALSE, results = "asis"-------------------------------------------
if (!has_caret) cat("*The caret or e1071 package is not installed, so the wrapper examples of this vignette are shown without being run.*")

## ----eval = has_caret, 'Generate Evaluator (S+W)'-----------------------------
evaluator <- wrapperEvaluator("knn")

## ----eval = has_caret, 'Generate searcher (S+W)'------------------------------
searcher <- searchAlgorithm('sequentialForwardSelection')

## ----eval = has_caret, message = FALSE, 'Feature Selection (S+W)'-------------
set.seed(1)
results <- featureSelection(iris, 'Species', searcher, evaluator)

## ----eval = has_caret, 'Results (S+W)'----------------------------------------
results$bestFeatures
results$bestValue

## ----eval = has_caret, 'Results (S+W) 2'--------------------------------------
names(results)
results$evaluationMethod
results$searchMethod

## ----eval = has_caret, message = FALSE, 'Generate wrapper (S+W) 2'------------
resamplingParams <- list(method = "cv", number = 10)
fittingParams <- list(preProc = c("center", "scale"), metric = "Accuracy", tuneGrid = expand.grid(k = 1:20))

evaluator <- wrapperEvaluator("knn", resamplingParams, fittingParams)

set.seed(1)
results <- featureSelection(iris, 'Species', searcher, evaluator)
results$bestFeatures
results$bestValue

## ----'Generate Evaluator (S+F)'-----------------------------------------------
evaluator <- filterEvaluator('MDLC')

## ----'Generate searcher (S+F)'------------------------------------------------
searcher <- searchAlgorithm('sequentialForwardSelection')

## ----'Feature Selection (S+F)'------------------------------------------------
results <- featureSelection(iris, 'Species', searcher, evaluator)

## ----'Results (S+F)'----------------------------------------------------------
results$bestFeatures
results$bestValue

## ----'Target (S+F)'-----------------------------------------------------------
attr(evaluator, "target")
results$target

## ----'Search generator (S+F) 2'-----------------------------------------------
searcher <- searchAlgorithm('tabu', list(tamTabuList = 4, iter = 5, intensification = 2, iterIntensification = 5, diversification = 1, iterDiversification = 5))

set.seed(1)
results <- featureSelection(iris, 'Species', searcher, evaluator)
results$bestFeatures
results$bestValue

## ----'Generate Evaluator (F)'-------------------------------------------------
filter_evaluator <- filterEvaluator("IEConsistency")

## ----'Results (F)'------------------------------------------------------------
filter_evaluator(irisDiscrete, 'Species', c("Sepal.Length", "Sepal.Width",  "Petal.Length", "Petal.Width"))
filter_evaluator(irisDiscrete, 'Species', c("Petal.Length", "Petal.Width"))

## ----eval = has_caret, message = FALSE, 'Results (W)'-------------------------
wrapper_evaluator <- wrapperEvaluator("lvq")

set.seed(1)
wrapper_evaluator(iris, 'Species', c("Petal.Length", "Petal.Width"))

## ----'DFS'--------------------------------------------------------------------
evaluator <- filterEvaluator('determinationCoefficient')

directSearcher <- directSearchAlgorithm('selectKBest', list(k = 3))

results <- directFeatureSelection(mtcars, 'mpg', directSearcher, evaluator)
results$bestFeatures
results$featuresSelected
results$valuePerFeature

## ----'HFS'--------------------------------------------------------------------
evaluator_1 <- filterEvaluator('symmetricalUncertain')
evaluator_2 <- filterEvaluator('IEConsistency')

hybridSearcher <- hybridSearchAlgorithm('LCC')

results <- hybridFeatureSelection(irisDiscrete, 'Species', hybridSearcher, evaluator_1, evaluator_2)
results$bestFeatures
results$bestValue

