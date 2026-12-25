#' Add a little noise to weights
#'
#' `add_noise()` adds a small random number to each weight. This makes a random choice between
#' solutions that are equally good.
#'
#' Most users do not need this function, because [locate_errors()] already uses it. Call it yourself
#' when you want to store the weights including the noise. Each record then keeps the same choice,
#' also when you change the order of the records or remove some of them.
#'
#' @section Why is noise needed?:
#'
#' Suppose that either `age` or `married` is wrong, and both have weight 1. Without noise a solver
#' may always choose the same variable, e.g. `age`. In a large data set all these errors would then
#' be found in `age`, which gives a wrong impression of its quality. With noise the errors are
#' divided over both variables.
#'
#' @section How large is the noise?:
#'
#' By default the noise is so small that it only decides between solutions with the same total
#' weight. A solution with a lower total weight always stays better.
#'
#' To do so `add_noise()` finds the largest number that divides all weights, e.g. 1 for the weights
#' 1, 2 and 3, and 0.1 for 2 and 4.9. The noise is at most this number divided by the number of
#' weights. With `max_delta` you choose the maximum yourself.
#'
#' The noise is never negative, so weights can not become zero or negative. `Inf` and `NA` are not
#' changed.
#'
#' @param x `numeric` vector or matrix with weights. In a matrix each row is a record.
#' @param max_delta optional, the maximum of the noise. By default it is derived from the weights.
#' @param ... not used
#' @return `x` with noise added.
#' @seealso [base::set.seed()] to get the same noise each time, [expand_weights()] to create
#' weights.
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
