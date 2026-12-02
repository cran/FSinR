## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)
# Wrapper measures need the caret and e1071 packages (suggested, not required)
has_caret <- requireNamespace("caret", quietly = TRUE) && requireNamespace("e1071", quietly = TRUE)

## ----'Simple'-----------------------------------------------------------------
library(FSinR)

irisDiscrete <- discretizeFeatures(iris, 'Species')

sequentialForwardSelection()(iris, 'Species', MDLC())
sequentialForwardSelection()(irisDiscrete, 'Species', gainRatio())

## ----'Attributes'-------------------------------------------------------------
attr(MDLC(), 'target')
attr(MDLC(), 'needsDataToBeContinuous')
attr(gainRatio(), 'target')
attr(gainRatio(), 'needsDataToBeDiscrete')

## ----'List of measures'-------------------------------------------------------
measures <- list(
  list(measure = MDLC(), data = iris),
  list(measure = gainRatio(), data = irisDiscrete),
  list(measure = symmetricalUncertain(), data = irisDiscrete)
)
for (m in measures) {
  result <- sequentialForwardSelection()(m$data, 'Species', m$measure)
  print(attr(m$measure, 'name'))
  print(result$bestFeatures)
}

## ----'List of algorithms'-----------------------------------------------------
algorithms <- list(
  sequentialForwardSelection(),
  LasVegas(),
  geneticAlgorithm(popSize = 10, maxiter = 10),
  tabu(iter = 10)
)

runAll <- function(algorithms, measures) {
  rows <- list()
  for (algorithm in algorithms) {
    for (m in measures) {
      set.seed(1)
      result <- algorithm(m$data, 'Species', m$measure)
      selected <- colnames(result$bestFeatures)[result$bestFeatures[1, ] == 1]
      rows[[length(rows) + 1]] <- data.frame(
        Algorithm = attr(algorithm, 'name'),
        Measure = attr(m$measure, 'name'),
        Features = paste(selected, collapse = ', '),
        Value = round(as.numeric(result$bestFitness), 4)
      )
    }
  }
  do.call(rbind, rows)
}

knitr::kable(runAll(algorithms, measures))

## ----eval = has_caret, message = FALSE, 'Add wrapper'-------------------------
resamplingParams <- list(method = "cv", number = 5)
fittingParams <- list(preProc = c("center", "scale"), metric = "Accuracy", tuneGrid = expand.grid(k = seq(1, 15, by = 2)))

wra <- wrapperEvaluator("knn", resamplingParams, fittingParams)
attr(wra, 'target')

measures[[length(measures) + 1]] <- list(measure = wra, data = iris)

knitr::kable(runAll(algorithms[1:2], measures))

