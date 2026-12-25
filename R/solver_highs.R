# Interface to HiGHS, see "Interface of a solver" in solver.R

# The meaning of the HiGHS model status codes, other codes are errors
HIGHS_OUTCOME <- c(
  "7"  = "optimal",
  "8"  = "infeasible",
  "9"  = "infeasible", # "unbounded or infeasible": the weights are positive, so not unbounded
  "13" = "timeout"
)

# HiGHS accepts a binary variable of 1e-9 as 0. With a big M of 1e7 a constraint that should be active
# can then be violated by 0.01. That is larger than `STRICT_EPS`, so such a solution can be wrong. Smaller
# tolerances (the minimum is 1e-10) do not prevent this and are less stable. The switches are the binary variables that relax a constraint with a
# big M: `.delta_<variable>` and `<rule>._lin<i>`. When a solution is not valid:
#
# 1. Solve again with the switches that were (almost) 0 fixed at exactly 0. If this has a solution, it is
#    the best one: its weight is not higher than that of the invalid solution, which is a lower bound.
# 2. Otherwise at least one of these switches must be 1. Add this as a constraint and start again.
#
# This is exact, in contrast to using a smaller M, which can exclude valid solutions.

#' @export
solve_mip.solver_highs <- function(solver, problem, timeout = Inf){
  start <- Sys.time()
  timeout <- check_timeout(timeout)
  scaling <- problem_scaling(problem)
  model <- highs_problem(problem, scaling)
  switches <- grep("^\\.delta_|\\._lin\\d+$", colnames(problem$A))

  solve <- function(model){
    time_left <- timeout - seconds_since(start)
    if (time_left <= 0){
      return(list(outcome = "timeout", status = 13L))
    }
    run_highs(model, solver$options, time_left)
  }
  # the values in the original units, without the extra variables of `highs_problem()`
  get_values <- function(res){
    utils::head(res$primal_solution, ncol(problem$A)) * scaling$column + scaling$center
  }
  result <- function(res){
    mip_result(problem, res$outcome, res$status, get_values(res), model = res)
  }

  repeat {
    res <- solve(model)
    if (!res$outcome %in% c("optimal", "feasible") || length(switches) == 0){
      return(result(res))
    }
    # stricter than `mip_result()`: correcting a solution is exact, so it does no harm
    if (is_valid_solution(problem, get_values(res), tol = 1e-6)){
      return(result(res))
    }

    is_zero <- switches[res$primal_solution[switches] < 0.5]
    fixed <- model
    fixed$upper[is_zero] <- 0
    res_fixed <- solve(fixed)
    if (res_fixed$outcome != "infeasible"){
      if (res$outcome == "feasible" && res_fixed$outcome == "optimal"){
        res_fixed$outcome <- "feasible" # the first solution was not proven to be the best
      }
      return(result(res_fixed))
    }
    if (length(is_zero) == 0){
      return(result(res)) # nothing left to try
    }

    row <- numeric(ncol(model$A))
    row[is_zero] <- 1
    model$A <- rbind(model$A, row, deparse.level = 0)
    model$lhs <- c(model$lhs, 1)
    model$rhs <- c(model$rhs, Inf)
  }
}

# Solve once, adds the `outcome` to the result of HiGHS.
run_highs <- function(model, options, timeout){
  options$time_limit <- timeout
  control <- do.call(highs::highs_control, options)
  res <- do.call(highs::highs_solve, c(model, list(control = control)))

  outcome <- unname(HIGHS_OUTCOME[as.character(res$status)])
  if (is.na(outcome)){
    outcome <- "error"
  }
  has_solution <- identical(as.character(res$info$primal_solution_status), "Feasible")
  gap <- res$info$mip_gap
  # HiGHS also reports "optimal" when the solution is within the option `mip_rel_gap`
  has_gap <- is.finite(gap) && gap > 1e-6
  if (has_solution && (outcome != "optimal" || has_gap)){
    outcome <- "feasible"
  }
  res$outcome <- outcome
  res
}

# Scaling of the problem.
#
# The numbers in a problem differ much: 1 next to a big M of 1e7 and values of 1e5. HiGHS then sometimes
# misses the best solution, while it reports "optimal". Therefore we use for each real variable the
# (relative) difference `y` with its observed value `v`:
#
#     x = v + s * y,  with s = max(1, |v|)     so   a * x <= b   ->   (a * s) * y <= b - a * v
#
# and divide each constraint by its largest coefficient of the real variables. This is the same problem
# in different units.
problem_scaling <- function(problem){
  is_real <- !problem$is_binary
  center <- ifelse(is_real, problem$observed, 0)
  column <- ifelse(is_real, pmax(1, abs(center)), 1)

  row <- rep(1, nrow(problem$A))
  if (any(is_real)){
    coefs <- abs(problem$A) * rep(column, each = nrow(problem$A))
    largest <- apply(coefs[, is_real, drop = FALSE], 1, max)
    row[largest > 0] <- largest[largest > 0]
  }
  list(center = unname(center), column = unname(column), row = row)
}

# The arguments for `highs::highs_model()`, in scaled units. The interface has no SOS constraints, so
# these are written as linear constraints.
highs_problem <- function(problem, scaling = problem_scaling(problem)){
  A <- unname(problem$A)
  b <- (problem$rhs - drop(A %*% scaling$center)) / scaling$row
  A <- A * rep(scaling$column, each = nrow(A)) / scaling$row
  op <- problem$operator
  lhs <- ifelse(op == "<=", -Inf, b)
  rhs <- ifelse(op == ">=", Inf, b)
  is_binary <- unname(problem$is_binary)
  cost <- unname(problem$cost)
  lower <- ifelse(is_binary, 0, -Inf)
  upper <- ifelse(is_binary, 1, Inf)

  # SOS1, at most one variable is 1:  x_1 + x_2 + ... <= 1
  for (columns in problem$sos1){
    row <- numeric(ncol(A))
    row[columns] <- 1
    A <- rbind(A, row, deparse.level = 0)
    lhs <- c(lhs, -Inf)
    rhs <- c(rhs, 1)
  }

  # SOS2, only two adjacent variables are not 0: a binary variable `s` for each segment between two
  # points says which segment is used,
  #    s_1 + s_2 + ... = 1   and   x_i <= s_(i-1) + s_i
  for (columns in problem$sos2){
    n_points <- length(columns)
    n_old <- ncol(A)
    segments <- n_old + seq_len(n_points - 1)
    A <- cbind(A, matrix(0, nrow = nrow(A), ncol = n_points - 1))

    rows <- matrix(0, nrow = n_points + 1, ncol = ncol(A))
    for (i in seq_len(n_points)){
      rows[i, columns[i]] <- 1
      rows[i, segments[intersect(c(i - 1, i), seq_along(segments))]] <- -1
    }
    rows[n_points + 1, segments] <- 1
    A <- rbind(A, rows)
    lhs <- c(lhs, rep(-Inf, n_points), 1)
    rhs <- c(rhs, rep(0, n_points), 1)

    lower[columns] <- 0
    upper[columns] <- 1
    lower <- c(lower, rep(0, n_points - 1))
    upper <- c(upper, rep(1, n_points - 1))
    cost <- c(cost, rep(0, n_points - 1))
    is_binary <- c(is_binary, rep(TRUE, n_points - 1))
  }

  list(
    L     = cost,
    lower = lower,
    upper = upper,
    A     = A,
    lhs   = lhs,
    rhs   = rhs,
    types = ifelse(is_binary, "I", "C")
  )
}
