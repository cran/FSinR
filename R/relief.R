#' relief
#' classification and regression
#' continous and discrete data
#'
#' @author Alfonso Jiménez-Vílchez
#' @title Relief
#' @description Generates an evaluation function that calculates a measure of the set of features with relief (individual measure). The relief algorithm \insertCite{Kira1992}{FSinR} finds weights of continous and discrete attributes basing on a distance between instances. Adapted from Piotr Romanski's Fselector package \insertCite{FSelectorPkg}{FSinR}. This function is called internally within the \code{\link{filterEvaluator}} function.
#'
#' @param neighbours.count - number of neighbours to find for every sampled instance
#' @param sample.size - number of instances to sample
#'
#' @references
#'    \insertAllCited{}
#' @importFrom Rdpack reprompt
#' @return Returns a function that is used to generate an individual evaluation measure using relief
#' 
#' @importFrom stats as.formula
#' @export
#'
#' @examples
#'\donttest{ 
#'
#' ## The direct application of this function is an advanced use that consists of using this 
#' # function directly to individually evaluate a set of features
#' ## Classification problem
#' 
#' # Generate the evaluation function with Cramer
#' relief_evaluator <- relief()
#' # Evaluate the features (parameters: dataset, target variable and features)
#' relief_evaluator(iris,'Species',c('Sepal.Length'))
#' }
relief <- function(neighbours.count = 5, sample.size = 10) {
  
  reliefEvaluator <- function(data, class, features) {
    # Prepare data: the class is the first column, every numeric column is normalized to [0, 1]
    formula <- as.simple.formula(features, class)
    new_data <- normalize.min.max(get.data.frame.from.formula(formula, data))
    instances_count <- nrow(new_data)
    attributes_count <- ncol(new_data) - 1
    attributes <- new_data[-1]
    class_vector <- new_data[[1]]
    classification <- is.factor(class_vector)

    if (classification) {
      class_prob <- table(class_vector) / length(class_vector)
      class_count <- length(class_prob)
      class_codes <- as.integer(class_vector)
    } else {
      class_count <- 1
    }

    # Information needed to compare the values of each attribute (also when there are missing values)
    attribute_info <- lapply(attributes, function(vec) {
      if (is.factor(vec)) {
        info <- list(factor = TRUE, values = as.integer(vec))
        if (anyNA(vec)) {
          if (classification) {
            # P(value | class), one column per class
            info$p_val_in_class <- apply(table(vec, class_vector), 2, function(x) if (sum(x) == 0) x else x / sum(x))
          } else {
            tab <- table(vec)
            info$p_val <- if (sum(tab) != 0) tab / sum(tab) else tab
            info$p_same_val <- sum(info$p_val^2)
          }
        }
        info
      } else if (is.numeric(vec)) {
        list(factor = FALSE, values = vec)
      } else {
        stop("Unsupported value type")
      }
    })

    # Distance between the instance i and each one of the instances js for the attribute a
    attribute_distance <- function(a, i, js) {
      info <- attribute_info[[a]]
      vi <- info$values[i]
      vj <- info$values[js]
      if (info$factor) {
        result <- as.numeric(vi != vj)
        na_j <- is.na(vj)
        if (is.na(vi) || any(na_j)) {
          if (is.na(vi)) {
            both_na <- na_j
            known <- !na_j
            if (classification) {
              p <- info$p_val_in_class
              result[both_na] <- 1 - colSums(p[, class_codes[js[both_na]], drop = FALSE] * p[, class_codes[i]])
              result[known] <- 1 - p[cbind(vj[known], class_codes[i])]
            } else {
              result[both_na] <- 1 - info$p_same_val
              result[known] <- 1 - as.vector(info$p_val[vj[known]])
            }
          } else {
            if (classification) {
              result[na_j] <- 1 - info$p_val_in_class[cbind(vi, class_codes[js[na_j]])]
            } else {
              result[na_j] <- 1 - as.vector(info$p_val[vi])
            }
          }
        }
        result
      } else {
        result <- abs(vi - vj)
        na_j <- is.na(vj)
        if (is.na(vi)) {
          result <- ifelse(na_j, 1, pmax(vj, 1 - vj))
        } else if (any(na_j)) {
          result[na_j] <- max(vi, 1 - vi)
        }
        result
      }
    }

    # Squared distance between the instance i and every instance
    all_instances <- seq_len(instances_count)
    instance_distances <- function(i) {
      squares <- vapply(seq_len(attributes_count), function(a) attribute_distance(a, i, all_instances)^2, numeric(instances_count))
      distances <- rowSums(matrix(squares, nrow = instances_count))
      if (anyNA(distances[!is.na(class_vector)])) stop("Internal error. Distance NA.")
      distances
    }

    # The k nearest instances among the candidates. If the k-th distance is tied, the instances are
    # chosen as if the candidates were visited in order, replacing the first of the farthest ones
    nearest_neighbours <- function(distances, candidates) {
      if (length(candidates) <= neighbours.count) return(candidates)
      d <- distances[candidates]
      kth <- sort(d, partial = neighbours.count)[neighbours.count]
      closer <- candidates[d < kth]
      tied <- candidates[d == kth]
      if (length(closer) + length(tied) == neighbours.count) return(c(closer, tied))
      stored <- candidates[seq_len(neighbours.count)]
      stored_distance <- d[seq_len(neighbours.count)]
      for (t in (neighbours.count + 1):length(candidates)) {
        farthest <- which.max(stored_distance)
        if (d[t] < stored_distance[farthest]) {
          stored[farthest] <- candidates[t]
          stored_distance[farthest] <- d[t]
        }
      }
      stored
    }

    # Sample instances
    if (sample.size < 1) {
      sample.size <- 1
      sample_instances_idx <- sample(1:instances_count, 1)
    } else if (sample.size > instances_count) {
      sample.size <- instances_count
      sample_instances_idx <- 1:instances_count
    } else {
      sample_instances_idx <- sort(sample(1:instances_count, sample.size, replace = TRUE))
    }

    results <- rep(0, attributes_count)
    # Regression: accumulators of the probabilities of different class (ndc), different attribute (nda) and both (ndcda)
    ndc <- 0
    nda <- numeric(attributes_count)
    ndcda <- numeric(attributes_count)

    for (i in sample_instances_idx) {
      distances <- instance_distances(i)
      candidates <- setdiff(which(!is.na(class_vector)), i)

      if (classification) {
        neighbours <- lapply(seq_len(class_count), function(cl) nearest_neighbours(distances, candidates[class_codes[candidates] == cl]))
        own <- class_codes[i]
        for (a in seq_len(attributes_count)) {
          # Nearest hits
          hits_sum <- 0
          if (length(neighbours[[own]]) > 0) {
            hits_sum <- mean(attribute_distance(a, i, neighbours[[own]]))
          }
          # Nearest misses
          misses_sum <- 0
          if (class_count > 1) {
            misses_sum <- sum(vapply((1:class_count)[-own], function(cl) {
              if (length(neighbours[[cl]]) == 0) return(0)
              mean(attribute_distance(a, i, neighbours[[cl]])) * class_prob[[cl]]
            }, numeric(1)))
            misses_sum <- misses_sum / (1 - class_prob[[own]])
          }
          results[a] <- results[a] - hits_sum + misses_sum
        }
      } else {
        neighbours <- nearest_neighbours(distances, candidates)
        k <- length(neighbours)
        if (k > 0) {
          class_diff <- abs(class_vector[i] - class_vector[neighbours])
          ndc <- ndc + sum(class_diff) / k
          for (a in seq_len(attributes_count)) {
            attribute_diff <- attribute_distance(a, i, neighbours) / k
            nda[a] <- nda[a] + sum(attribute_diff)
            ndcda[a] <- ndcda[a] + sum(class_diff * attribute_diff)
          }
        }
      }
    }

    # Return results
    if (classification) {
      results <- results / sample.size
    } else {
      results <- ndcda / ndc - ((nda - ndcda) / (sample.size - ndc))
    }
    names(results) <- features
    if (length(features) == 1) return(results[[1]])
    return(results)
  }
  attr(reliefEvaluator,'shortName') <- "relief"
  attr(reliefEvaluator,'name') <- "Relief"
  attr(reliefEvaluator,'target') <- "maximize"
  attr(reliefEvaluator,'kind') <- "Individual measure"
  attr(reliefEvaluator,'needsDataToBeDiscrete') <- FALSE
  attr(reliefEvaluator,'needsDataToBeContinuous') <- FALSE
  
  return(reliefEvaluator)
}



as.simple.formula <- function(attributes, class) {
  return(as.formula(paste(class, paste(attributes, sep = "", collapse = " + "), sep = " ~ ")))
}

#' @importFrom stats model.frame
get.data.frame.from.formula <- function(formula, data) {
  d = model.frame(formula, data, na.action = NULL)
  for(i in 1:dim(d)[2]) {
    if(is.factor(d[[i]]) || is.logical(d[[i]]) || is.character(d[[i]]))
      d[[i]] = factor(d[[i]])
  }
  return(d)
}


#' @importFrom stats complete.cases
normalize.min.max <- function(data) {
  attr_count = dim(data)[2]
  if(attr_count == 0)
    return(data)
  for(i in 1:attr_count) {
    if(!is.numeric(data[, i]))
      next()
    if(!any(complete.cases(data[, i])))
      next()
    mm = range(data[, i], na.rm = TRUE)
    minimum = mm[1]
    maximum = mm[2]
    if(minimum == maximum)
      data[, i] = data[, i] / minimum
    else
      data[, i] = (data[, i] - minimum) / (maximum - minimum)
  }
  
  return(data)
}

#' relief
#' classification and regression
#' continous and discrete data
#'
#' @author Alfonso Jiménez-Vílchez
#' @title Normalized Relief
#' @description Generates an evaluation function that calculates a measure of the set of features between 0 and 1 with relief (individual measure). The relief algorithm \insertCite{Kira1992}{FSinR} finds weights of continous and discrete attributes basing on a distance between instances. Adapted from Piotr Romanski's Fselector package \insertCite{FSelectorPkg}{FSinR}. This function is called internally within the \code{\link{filterEvaluator}} function.
#'
#' @param neighbours.count - number of neighbours to find for every sampled instance
#' @param sample.size - number of instances to sample
#'
#' @references
#'    \insertAllCited{}
#' @importFrom Rdpack reprompt
#' @return Returns a function that is used to generate an individual evaluation measure using relief
#' 
#' @importFrom stats as.formula
#' @export
#'
#' @examples
#'\donttest{ 
#'
#' ## The direct application of this function is an advanced use that consists of using this 
#' # function directly to individually evaluate a set of features
#' ## Classification problem
#' 
#' # Generate the evaluation function with Cramer
#' relief_evaluator <- normalizedRelief()
#' # Evaluate the features (parameters: dataset, target variable and features)
#' relief_evaluator(iris,'Species',c('Sepal.Length'))
#' }
normalizedRelief <- function(neighbours.count = 5, sample.size = 10) {
  originalRelief <- relief(neighbours.count, sample.size)
  normalizedReliefEvaluator <- function(data, class, features) {
    originalValue <- originalRelief(data, class, features)
    return(originalValue / 2 + 0.5)
  }
  
  attr(normalizedReliefEvaluator,'shortName') <- "normalizedRelief"
  attr(normalizedReliefEvaluator,'name') <- "Normalized Relief"
  attr(normalizedReliefEvaluator,'target') <- "maximize"
  attr(normalizedReliefEvaluator,'kind') <- "Individual measure"
  attr(normalizedReliefEvaluator,'needsDataToBeDiscrete') <- FALSE
  attr(normalizedReliefEvaluator,'needsDataToBeContinuous') <- FALSE
  
  return(normalizedReliefEvaluator)
}
