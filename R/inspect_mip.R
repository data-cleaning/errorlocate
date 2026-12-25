#' Look inside the problem for one record
#'
#' `inspect_mip()` shows how your rules and one record are translated into the problem that is given
#' to the solver. It is meant for advanced users who want to find out why a result is not what they
#' expected, or why a record takes much time.
#'
#' Use it in the same way as [locate_errors()]: replace the name of the function, and supply the
#' record that you want to inspect, e.g. `inspect_mip(data[5, ], rules)`. If `data` has more than
#' one record, only the first is used and you get a warning.
#'
#' @section What is a MIP?:
#'
#' MIP stands for mixed integer problem: find the values with the lowest cost that satisfy a list of
#' (in)equalities, in which some variables can only be 0 or 1. In `errorlocate` each variable, e.g.
#' `x`, has a companion `.delta_x`. It is 1 if `x` is wrong and 0 if it is correct. The cost is the
#' total weight of the variables that are wrong.
#'
#' @section What can you do with the result?:
#'
#' With `mip <- inspect_mip(data, rules)`:
#'
#' - `print(mip)` shows the problem.
#' - `mip$mip_rules()` gives the (in)equalities, made from the rules and the values.
#' - `mip$objective` gives the weights, including a little noise (see [add_noise()]).
#' - `mip$execute()` solves the problem. In the result `$errors` tells which variables are wrong,
#'   `$outcome` how the search ended, and `$values` is an example of values that satisfy the rules.
#' - `mip$is_infeasible()` is `TRUE` if there is no solution.
#'
#' `vignette("inspect_mip", package = "errorlocate")` explains step by step how rules are
#' translated.
#'
#' @inheritParams locate_errors
#' @param data `data.frame` or `list` with the record to inspect.
#' @param weight optional, a `numeric` with the weight of each variable, e.g. `c(age = 2)`.
#' @param ... advanced: `n` is the number of points used to approximate a logarithm, default 10.
#' @return a [MipRules-class] object.
#' @example ./examples/inspect_mip.R
#' @family Mixed Integer Problem
#' @export
inspect_mip <- function(data, x, weight, ..., solver = "lpsolve"){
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

  mip <- miprules(rules, solver = solver)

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
