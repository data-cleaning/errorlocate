#' Add (a small amount of) noise
#'
#' Utility function to add some small positive noise to weights.
#' This is mainly done to randomly choose between solutions
#' of equal weight. Without adding noise to weights, LP solvers may return
#' an identical solution over and over while there are multiple solutions of equal weight.
#' The generated noise is positive to prevent weights from becoming zero or negative.
#'
#' When no `max_delta` is supplied, the noise is so small that it only decides between solutions of
#' equal weight: a solution with a lower total weight stays the best one. For this `add_noise`
#' determines the largest number of which all weights are a multiple (e.g. 1 for the weights 1, 2
#' and 3 and 0.1 for 2 and 4.9) and divides it by `length(x)`. `Inf` and `NA` weights are not
#' changed.
#' @param x `numeric` vector or matrix. When `x` is a matrix, the function
#' will be applied to each row of the matrix.
#' @param max_delta when supplied noise will be drawn from `[0,max_delta]`
#' otherwise see details
#' @param ... currently not used
#' @return `numeric` vector/matrix with noise applied.
#' @example examples/add_noise.R
#' @export
add_noise <- function(x, max_delta = NULL, ...){
  if (is.matrix(x)){
    return(t(apply(x, 1, add_noise, max_delta=max_delta, ...)))
  }

  N <- length(x)
  if (is.null(max_delta)){
    max_delta <- weight_unit(x) / N
  }
  x + runif(N, max = max_delta)
}

# The largest number of which all weights are a multiple: their greatest common divisor.
# The total weights of two solutions are equal, or differ at least this much.
weight_unit <- function(x){
  x <- unique(x[is.finite(x) & x > 0])
  if (length(x) == 0){
    return(1)
  }
  # rounding errors in decimal weights, e.g. 4.9 %% 0.1, should be seen as zero
  tol <- 1e-6 * max(x)
  Reduce(function(a, b){
    while (b > tol){ # Euclid's algorithm
      remainder <- a %% b
      if (b - remainder < tol){
        remainder <- 0
      }
      a <- b
      b <- remainder
    }
    a
  }, x)
}
