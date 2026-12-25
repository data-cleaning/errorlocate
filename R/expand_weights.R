#' Tell which variables you trust
#'
#' A weight says how much you trust a value. When a record is invalid, values with a low weight are
#' marked as an error before values with a high weight. `expand_weights()` turns a short
#' description, such as `c(age = 2)`, into a table with a weight for each value in the data.
#'
#' You often do not need this function: [locate_errors()] and [replace_errors()] accept the same
#' `weight` and call `expand_weights()` for you. It is useful to check your weights, or as a start
#' for weights that differ per record: create the table, adjust it, and use it as `weight`.
#'
#' @section Choosing weights:
#'
#' [locate_errors()] searches for the errors with the lowest *total* weight, so weights are added:
#'
#' - With `c(age = 3, income = 1, job = 1)` it rather changes both `income` and `job` (total 2) than
#'   `age` (3).
#' - With `c(age = 1.5, income = 1, job = 1)` it rather changes `age` (1.5) than both others (2).
#'   But if changing either `age` or `income` is enough, it chooses `income`.
#'
#' If you have no reason to trust one variable more than another, do not use weights. Otherwise
#' start with small differences, e.g. between 1 and 2, and look at the result. Weights should be
#' positive.
#'
#' @section Ways to specify weights:
#'
#' - `NULL` (default): all values have weight 1.
#' - a vector with names, e.g. `c(age = 2)`: the same weights for each record. Variables that are
#'   not mentioned have weight 1.
#' - a vector without names: one weight for each column of the data, in the same order.
#' - a `data.frame` or `matrix` with a row for each record: different weights per record. Columns
#'   that are not mentioned have weight 1.
#'
#' @section Values that must not change:
#'
#' Use weight `Inf` for a value that is certainly correct, e.g. an identification number or a value
#' from an official register. It is never marked as an error. `NA` has the same meaning.
#'
#' `Inf` is better than a very large number: it makes the problem smaller, so it is faster and more
#' accurate. If too many values are fixed there may be no solution left, see "outcome" in
#' [errorlocation-class()].
#'
#' @param dat `data.frame` with the data to be checked.
#' @param weight the weights, see section "Ways to specify weights".
#' @param as.data.frame if `TRUE` the result is a `data.frame`, otherwise a `matrix`.
#' @param ... not used
#' @return `matrix` or `data.frame` with a weight for each value of `dat`.
#' @family error finding
#' @example ./examples/expand_weights.R
#' @export
expand_weights <- function(dat, weight = NULL, as.data.frame = FALSE, ...){
  nr_rows <- nrow(dat)
  nr_cols <- ncol(dat)

  nms <- names(dat)

  if (length(weight) == 0){
    W <- matrix(1, nrow=nr_rows, ncol=nr_cols, dimnames = list(NULL, nms))
  } else if (is.null(dim(weight))){
    # this is a numeric
    if (!is.null(names(weight))){
      nms_invalid <- !(names(weight) %in% nms)
      if (any(nms_invalid)){
        nms_i <- paste0("'",names(weight)[nms_invalid],"'", collapse = ", ")
        warning("Ignoring weights ", nms_i," (not in the data)", call. = FALSE)
      }
      # columns that are not mentioned have weight 1, an explicit NA stays NA
      w <- setNames(rep(1, nr_cols), nms)
      w[names(weight)[!nms_invalid]] <- weight[!nms_invalid]
      weight <- w
    } else if (length(weight) == nr_cols){
      names(weight) <- nms
    } else {
      stop("Invalid weight length. See `?expand_weights`", call. = FALSE)
    }
    W <- t(matrix(weight, nrow=nr_cols, ncol=nr_rows, dimnames = list(nms,NULL)))
  } else {
      if (nrow(weight) != nr_rows){
        stop(
          "A weight matrix has to have the same number rows as the data.
             \nSee `?expand_weights`",
          call.=FALSE
        )
      }
      W <- as.matrix(weight)
      if (is.null(colnames(W))){
        if (ncol(weight) != nr_cols){
          stop(
            "A weight matrix has to have the same number columns as the data.
               \nSee `?expand_weights`",
            call.=FALSE
          )
        }
        colnames(W) <- nms
      } else {
        nms_invalid <- !(colnames(weight) %in% nms)
        if (any(nms_invalid)){
          nms_i <- paste0("'",colnames(weight)[nms_invalid],"'", collapse = ", ")
          warning("Ignoring weights ", nms_i," (not in the data)", call. = FALSE)
        }
        nms_missing <- !(nms %in% colnames(weight))
        if (any(nms_missing)){
          l <- rep(1, sum(nms_missing))
          names(l) <- nms[nms_missing]
          W <- do.call(cbind, c(list(W), l))
        }
        W <- W[, nms, drop=FALSE]
      }
  }

  if (isTRUE(as.data.frame)){
    return(as.data.frame(W))
  }
  W
}
