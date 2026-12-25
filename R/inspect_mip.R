#' Inspect the MIP problem formulation
#'
#' Utility function to inspect the MIP problem for one record.
#' `inspect_mip` can be used as a drop-in replacement for [locate_errors()], but
#' it only uses the first record when multiple rows are supplied.
#'
#' This is useful for debugging how one record is translated into a mixed integer
#' problem, including the generated rules, objective, and LP representation.
#' See `vignette("inspect_mip")` for more details.
#' @example ./examples/inspect_mip.R
#' @family Mixed Integer Problem
#' @export
#' @inheritParams locate_errors
inspect_mip <- function(data, x, weight, ...){
  rules <- x
  stopifnot(inherits(rules, "validator"))
  w <- vapply(data, function(n) 1, 1)
  if (!missing(weight)){
    if (!is.null(names(weight))){
      w[names(weight)] <- weight
    } else if (length(weight) == length(w)){
      w[] <- weight
    } else {
      stop("invalid weight specification")
    }
  }
  weight <- w

  if (is.data.frame(data) && nrow(data) > 1){
    warning(
      "Taking record 1, ignoring rest of the records...",
      call. = FALSE
    )
    data <- data[1,,drop=FALSE]
  }
  data <- as.list(data)

  mip <- miprules(rules)

  constants <- find_constants(setdiff(mip$._vars, names(data)))
  if (length(constants$missing)){
    stop_missing_vars(constants$missing)
  }
  mip$._vars <- setdiff(mip$._vars, constants$other)
  data <- c(data, constants$values)
  weight <- c(weight, vapply(constants$values, function(v) Inf, 1))

  mip$set_values(data, weight)
  mip$update_log_constraints(data, ...)
  mip
}
