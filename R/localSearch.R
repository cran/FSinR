# Local Search

#' @author Francisco Aragón Royón
#' @title Hill-Climbing
#' @description Generates a search function based on the hill climbing method. This function is called internally within the \code{\link{searchAlgorithm}} function. The Hill-Climbing \insertCite{Russell2009}{FSinR} method starts with a certain set of features and in each iteration it searches among its neighbors to advance towards a better solution. The method ends as soon as no better solutions are found.
#'
#' @param start Binary vector with the set of initial features
#' @param nneigh Number of neighbors to evaluate in each iteration of the algorithm. By default: all posibles. It is important to note that a high value of this parameter considerably increases the computation time.
#' @param repeats Number of repetitions of the algorithm
#' @param verbose Print the partial results in each iteration
#'
#' @return Returns a search function that is used to guide the feature selection process.
#'
#' @references
#'    \insertAllCited{}
#' @importFrom Rdpack reprompt
#' @export
#'
#' @examples
#'\donttest{ 
#'
#' ## The direct application of this function is an advanced use that consists of using this 
#' # function directly and performing a search process in a feature space
#' ## Classification problem
#' 
#' # Generates the filter evaluation function
#' filter_evaluator <- filterEvaluator('IEConsistency')
#' 
#' # Generates the search function with Hill-Climbing
#' hc_search <- hillClimbing()
#' # Performs the search process directly (parameters: dataset, target variable and evaluator)
#' hc_search(iris, 'Species', filter_evaluator)
#' }
hillClimbing <- function(start=NULL, nneigh=NULL, repeats=1, verbose=FALSE){

  hillClimbingSearch <- function(data, class, featureSetEval){
    assertSetMeasure(featureSetEval)
    # Check parameters
    nFeatures <- length(data) - 1
    if(is.null(nneigh)){
      nneigh <- nFeatures
    }else{
      if((nneigh < 1) || (nneigh > nFeatures)) stop('The number of neighbors to consider must be a number between 1 and the total number of features')
    }
    if(!is.null(start)){
      if(length(start) != nFeatures) stop('The initial vector has a number of erroneous features')
    }
    if(repeats < 1) stop('Incorrect number of repetitions')

    features <- featureNames(data, class)
    max <- isMaximize(featureSetEval, data, class)

    # A random non-empty subset of features
    randomSubset <- function(){
      repeat{
        random <- sample(0:1, nFeatures, replace = TRUE)
        if(any(random != 0)) return(random)
      }
    }

    # Neighbors: the subsets that differ from the current one in one feature (the empty subset is not allowed)
    generateNeighbors <- function(current, nneigh){
      repeat{
        pos <- sample(seq_along(current), nneigh, replace = FALSE)
        neigh <- matrix(rep(current, each = nneigh), nrow = nneigh)
        neigh[cbind(seq_len(nneigh), pos)] <- 1 - neigh[cbind(seq_len(nneigh), pos)]
        neigh <- neigh[rowSums(neigh) != 0, , drop = FALSE]
        if(nrow(neigh) != 0) return(neigh)
      }
    }

    evaluate <- function(subset) featureSetEval(data, class, features[which(subset == 1)])

    if(is.null(start)){
      start <- randomSubset()
    }

    # List with results
    res <- list(bestFeatures = NA, bestFitness = NA, initialVector = list(NULL), initialFitness = list(NULL), trace = list(NULL))
    traceNames <- c("iter", paste0("x", seq_along(start)), "fitness")

    # Best solution of all the repetitions (a solution is better if it has a better value, or the same one with fewer features)
    updateGlobal <- function(subset, fitness){
      if(isBetter(fitness, bestGlobalFitness, max) || (fitness == bestGlobalFitness && sum(subset) < sum(bestGlobalFeatures))){
        bestGlobalFeatures <<- subset
        bestGlobalFitness <<- fitness
      }
    }

    for(j in 1:repeats){
      if(j > 1 || all(start == 0)){
        start <- randomSubset()
      }
      bestFeatures <- start
      bestFitness <- evaluate(start)
      if(j == 1){
        bestGlobalFeatures <- bestFeatures
        bestGlobalFitness <- bestFitness
      }else{
        updateGlobal(bestFeatures, bestFitness)
      }
      res$initialVector[[j]] <- bestFeatures; names(res$initialVector)[j] <- paste("Repetition", j, sep = "")
      res$initialFitness[[j]] <- bestFitness; names(res$initialFitness)[j] <- paste("Repetition", j, sep = "")
      if(verbose == TRUE){
        if(repeats > 1){
          message(paste("HC | Repetition = ", j, sep = ""))
        }
        message(paste("HC | InitialVector = ", paste(bestFeatures, collapse = ""), " | InitialFitness = ", round(bestFitness, 7)))
      }

      iter <- 1
      repeat{
        neighbors <- generateNeighbors(bestFeatures, nneigh)
        fitness <- apply(neighbors, 1, evaluate)

        # Best neighbor (with the fewest number of features; at random if there is still a tie)
        neighFitness <- if(max) max(fitness) else min(fitness)
        best <- which(fitness == neighFitness)
        if(length(best) > 1){
          numFeatures <- rowSums(neighbors[best, , drop = FALSE])
          fewest <- which(numFeatures == min(numFeatures))
          best <- if(length(fewest) == 1) best[fewest] else best[sample(fewest, 1)]
        }
        neigh <- neighbors[best, ]

        # Move to the neighbor if it is better, or equal with fewer features; otherwise the search ends
        move <- isBetter(neighFitness, bestFitness, max) || (neighFitness == bestFitness && sum(neigh) < sum(bestFeatures))
        if(move){
          bestFitness <- neighFitness
          bestFeatures <- neigh
          updateGlobal(bestFeatures, bestFitness)
        }
        end <- if(move) "no" else "yes"
        if(verbose == TRUE){
          message(paste("HC | Vector = ", paste(neigh, collapse = ""), " | Fitness = ", round(neighFitness, 7), " | End? = ", end))
        }

        # Save the trace of the moves
        if(move){
          row <- c(iter, neigh, neighFitness)
          if(iter == 1){
            res$trace[[j]] <- matrix(row, ncol = length(traceNames), dimnames = list(c(), traceNames))
            names(res$trace)[j] <- paste("Repetition", j, sep = "")
          }else{
            res$trace[[j]] <- rbind(res$trace[[j]], row, deparse.level = 0)
          }
        }
        iter <- iter + 1
        if(!move) break
      }
    }
    res$bestFeatures <- matrix(bestGlobalFeatures, ncol = nFeatures, byrow = FALSE, dimnames = list(c(), features))
    res$bestFitness <- bestGlobalFitness
    res
  }
  attr(hillClimbingSearch,'shortName') <- "hc"
  attr(hillClimbingSearch,'name') <- "Hill Climbing"
  
  return(hillClimbingSearch)
}


#' @author Francisco Aragón Royón
#' @title Tabu Search
#' @description Generates a search function based on the tabu search. This function is called internally within the \code{\link{searchAlgorithm}} function. The Tabu Search\insertCite{glover1986}{FSinR} \insertCite{glover1990}{FSinR} method starts with a certain set of features and in each iteration it searches among its neighbors to advance towards a better solution. The method has a memory (tabu list) that prevents returning to recently visited neighbors. The method ends when a certain number of iterations are performed, or when a certain number of iterations are performed without improvement, or when there are no possible neighbors. Once the method is finished, an intensification phase can be carried out that begins in the space of the best solutions found, or a diversification phase can be carried out in which solutions not previously visited are explored.
#' 
#' @param start Binary vector with the set of initial features
#' @param numNeigh The number of neighbor to consider in each iteration. By default: all posibles. It is important to note that a high value of this parameter considerably increases the computation time.
#' @param tamTabuList The size of the tabu list. By default: 5
#' @param iter The number of iterations of the algorithm. By default: 100
#' @param iterNoImprovement Number of iterations without improvement to start/reset the intensification/diversification phase. By default, it is not taken into account (all iterations are performed)
#' @param intensification Number of times the intensification phase is applied. None by default
#' @param iterIntensification Number of iterations of the intensification phase
#' @param interPercentaje Percentage of the most significant features to be taken into account in the intensification phase
#' @param tamIntermediateMemory Number of best solutions saved in the intermediate memory
#' @param diversification Number of times the diversification phase is applied. None by default
#' @param iterDiversification Number of iterations of the diversification phase
#' @param forgetTabuList Forget tabu list for intensification/diversification phases. By default: TRUE
#' @param verbose Print the partial results in each iteration
#'
#' @return Returns a search function that is used to guide the feature selection process.
#' 
#' @references
#'    \insertAllCited{}
#' @importFrom Rdpack reprompt
#' @export
#'
#' @examples
#'\donttest{ 
#'
#' ## The direct application of this function is an advanced use that consists of using this 
#' # function directly and performing a search process in a feature space
#' ## Classification problem
#' 
#' # Generates the filter evaluation function
#' filter_evaluator <- filterEvaluator('IEConsistency')
#' 
#' # Generates the search function wit Tabu search
#' ts_search <- tabu()
#' # Performs the search process directly (parameters: dataset, target variable and evaluator)
#' ts_search(iris, 'Species', filter_evaluator)
#' }
tabu <- function(start=NULL, numNeigh=NULL, tamTabuList=5, iter=100, iterNoImprovement=NULL, intensification=NULL, iterIntensification=50, interPercentaje=75, tamIntermediateMemory=5, diversification=NULL, iterDiversification=50, forgetTabuList=TRUE, verbose=FALSE){

  tabuSearch <- function(data, class, featureSetEval){

    assertSetMeasure(featureSetEval)

    features <- featureNames(data, class)
    nFeatures <- length(features)

    # Check parameters
    if(is.null(numNeigh)){
      numNeigh <- nFeatures
    }else if(numNeigh < 1 || numNeigh > nFeatures){
      stop('The number of neighbors to consider must be a number between 1 and the total number of features')
    }
    if(tamTabuList < 1) stop('The size of the taboo list must be at least 1')
    if(tamTabuList >= ncol(data)*ncol(data)) stop('The size of the taboo list cannot be equal to or greater than the number of possible moves')

    # Check for maximization-minimization
    max <- isMaximize(featureSetEval, data, class)

    evaluate <- function(subset) featureSetEval(data, class, features[which(subset == 1)])
    # A subset is better if it has a better value, or the same value with fewer features
    improves <- function(subset, fitness, refSubset, refFitness){
      isBetter(fitness, refFitness, max) || (fitness == refFitness && sum(subset) < sum(refSubset))
    }
    key <- function(m) apply(m, 1, paste, collapse = "")

    emptyTabuList <- function(){
      matrix(NA, nrow = tamTabuList, ncol = nFeatures, dimnames = list(paste0(tamTabuList:1, "IterToLeave"), features))
    }

    # Neighbors (one feature flipped) that are not empty, do not add an excluded feature and are not in the tabu list
    feasibleNeighbors <- function(position, tabuList, excluded){
      neighbors <- matrix(position, nrow = nFeatures, ncol = nFeatures, byrow = TRUE, dimnames = list(paste0("Neighbor", seq_len(nFeatures)), features))
      diag(neighbors) <- 1 - position
      feasible <- rowSums(neighbors) > 0
      if(length(excluded) > 0){
        feasible <- feasible & rowSums(neighbors[, excluded, drop = FALSE]) == 0
      }
      tabuRows <- tabuList[rowSums(!is.na(tabuList)) > 0, , drop = FALSE]
      if(nrow(tabuRows) > 0){
        feasible <- feasible & !(key(neighbors) %in% key(tabuRows))
      }
      neighbors[feasible, , drop = FALSE]
    }

    # The newest position enters the tabu list and the oldest one leaves it
    refreshTabuList <- function(tabuList, position){
      if(tamTabuList > 1){
        tabuList[2:tamTabuList, ] <- tabuList[1:(tamTabuList - 1), ]
      }
      tabuList[1, ] <- position
      tabuList
    }

    # The intermediate memory keeps the best distinct solutions found (one per row, with their fitness in the last column)
    addToMemory <- function(memory, position, fitness){
      filled <- !is.na(memory[, 1])
      if(key(matrix(position, nrow = 1)) %in% key(memory[filled, seq_len(nFeatures), drop = FALSE])){
        return(memory)
      }
      if(all(filled)){
        memoryFitness <- memory[, nFeatures + 1]
        worst <- if(max) min(memoryFitness) else max(memoryFitness)
        if(isBetter(fitness, worst, max)){
          memory[which(memoryFitness == worst)[1], ] <- c(position, fitness)
        }
      }else{
        memory[which(!filled)[1], ] <- c(position, fitness)
      }
      memory
    }

    # State shared by every stage
    tabuList <- emptyTabuList()
    longMemory <- matrix(0, nrow = 1, ncol = nFeatures, dimnames = list(NULL, features)) # Times each feature has been selected
    visited <- 0 # Number of positions added to the long memory
    intermediateMemory <- matrix(NA, nrow = tamIntermediateMemory, ncol = nFeatures + 1, dimnames = list(NULL, c(features, "Fitness")))

    # One stage of tabu search from a position; excluded features are never added
    runStage <- function(position, iterations, excluded){
      fitness <- evaluate(position)
      bestFeatures <- position
      bestFitness <- fitness

      trackPosition <- function(position, fitness){
        longMemory <<- longMemory + position
        visited <<- visited + 1
        intermediateMemory <<- addToMemory(intermediateMemory, position, fitness)
        tabuList <<- refreshTabuList(tabuList, position)
      }
      trackPosition(position, fitness)
      if(verbose){
        message(paste("TS | InitialVector = ", paste(position, collapse = ""), " | InitialFitness = ", round(fitness, 7)))
      }

      bestNeighbor <- list(IterInitial = matrix(c(position, fitness), nrow = 1, dimnames = list("neighborInitial", c(features, "Fitness"))))
      tabuLists <- list(IterInitial = tabuList)

      count <- 0 # Iterations without improvement with respect to the previous position
      for(i in seq_len(iterations)){
        candidates <- feasibleNeighbors(position, tabuList, excluded)
        if(nrow(candidates) == 0){
          if(verbose){
            message(paste("TS | Iter = ", i, " | There are no more feasible movements"))
          }
          break
        }
        if(nrow(candidates) > numNeigh){
          candidates <- candidates[sample(seq_len(nrow(candidates)), numNeigh, replace = FALSE), , drop = FALSE]
        }

        # Move to the best neighbor (at random if several neighbors tie)
        moveFitness <- vapply(seq_len(nrow(candidates)), function(j) evaluate(candidates[j, ]), numeric(1))
        bestMove <- if(max) max(moveFitness) else min(moveFitness)
        bestMoves <- which(moveFitness == bestMove)
        if(length(bestMoves) > 1){
          bestMoves <- bestMoves[sample(seq_along(bestMoves), 1)]
        }
        previousFitness <- fitness
        position <- candidates[bestMoves, ]
        fitness <- bestMove

        if(improves(position, fitness, bestFeatures, bestFitness)){
          bestFeatures <- position
          bestFitness <- fitness
        }
        trackPosition(position, fitness)

        bestNeighbor[[paste0("Iter", i)]] <- matrix(c(position, fitness), nrow = 1, dimnames = list("bestNeighbor", c(features, "Fitness")))
        tabuLists[[paste0("Iter", i)]] <- tabuList

        if(verbose){
          message(paste("TS | Iter = ", i, " | Vector = ", paste(position, collapse = ""), " | Fitness = ", round(fitness, 7), "| BestFitness = ", round(bestFitness, 7)))
        }

        count <- if(isBetter(fitness, previousFitness, max)) 0 else count + 1
        if(!is.null(iterNoImprovement) && count == iterNoImprovement){
          if(verbose){
            message(paste("TS | Iter = ", i, " | Maximum number of iterations without improvement achieved"))
          }
          break
        }
      }

      list(bestFeatures = bestFeatures, bestFitness = bestFitness, trace = list(bestNeighbor = bestNeighbor, tabuList = tabuLists))
    }

    # Starting point of an intensification stage: a good solution of the intermediate memory without the less frequent features
    intensificationStart <- function(){
      memory <- intermediateMemory[!is.na(intermediateMemory[, 1]), seq_len(nFeatures), drop = FALSE]
      numFeatures <- max(1, round(nFeatures * interPercentaje / 100))
      frequency <- colSums(memory)
      excluded <- order(frequency, decreasing = TRUE)[-seq_len(numFeatures)]
      candidates <- which(rowSums(memory[, excluded, drop = FALSE]) == 0)
      if(length(candidates) > 1){
        candidates <- candidates[sample(seq_along(candidates), 1)]
      }
      if(length(candidates) == 1){
        position <- memory[candidates, ]
      }else{ # All the features that are not excluded
        position <- as.numeric(!(seq_len(nFeatures) %in% excluded))
      }
      list(position = position, excluded = excluded)
    }

    # Starting point of a diversification stage: features seldom selected so far are more likely
    diversificationStart <- function(){
      prob <- 1 - longMemory / visited
      repeat{
        position <- as.numeric(runif(nFeatures) <= prob)
        if(any(position != 0)) return(position)
      }
    }

    # Random start point (not empty)
    if(is.null(start)){
      repeat{
        start <- sample(0:1, nFeatures, replace = TRUE)
        if(any(start != 0)) break
      }
    }

    ## BASIC TABU SEARCH
    basic <- runStage(start, iter, NULL)
    res <- list(bestFeatures = basic$bestFeatures, bestFitness = basic$bestFitness, basicStage = basic$trace)

    runExtraStage <- function(name, position, iterations, excluded){
      if(verbose){
        message(paste("TS |", name))
      }
      if(forgetTabuList){
        tabuList <<- emptyTabuList()
      }
      stage <- runStage(position, iterations, excluded)
      if(improves(stage$bestFeatures, stage$bestFitness, res$bestFeatures, res$bestFitness)){
        res$bestFeatures <<- stage$bestFeatures
        res$bestFitness <<- stage$bestFitness
      }
      stage$trace
    }

    ## INTENSIFICATION STAGE
    for(i in seq_len(if(is.null(intensification)) 0 else intensification)){
      begin <- intensificationStart()
      res[[paste0("intensificationStage", i)]] <- runExtraStage(paste("Intensification stage", i), begin$position, iterIntensification, begin$excluded)
    }

    ## DIVERSIFICATION STAGE
    for(i in seq_len(if(is.null(diversification)) 0 else diversification)){
      res[[paste0("diversificationStage", i)]] <- runExtraStage(paste("Diversification stage", i), diversificationStart(), iterDiversification, NULL)
    }

    res$bestFeatures <- matrix(res$bestFeatures, nrow = 1, dimnames = list(c(), features))
    res
  }

  attr(tabuSearch,'shortName') <- "tabu"
  attr(tabuSearch,'name') <- "Tabu Search"

  return(tabuSearch)
}
