# Interface to lpSolveAPI, see "Interface of a solver" in solver.R

# The meaning of the status codes of `lpSolveAPI::solve.lpExtPtr()`
LP_OUTCOME <- c(
  "0"  = "optimal",
  "1"  = "feasible",   # sub optimal, e.g. the best one within the time limit
  "2"  = "infeasible",
  "3"  = "feasible",   # unbounded
  "4"  = "optimal",    # degenerate
  "5"  = "error",      # numerical failure
  "6"  = "error",      # process aborted
  "7"  = "timeout",
  "9"  = "optimal",    # presolved
  "10" = "error",      # branch and bound failed
  "11" = "error",      # branch and bound stopped
  "12" = "feasible",   # a feasible branch and bound found
  "13" = "infeasible"  # no feasible branch and bound found
)

#' @export
solve_mip.solver_lpsolve <- function(solver, problem, timeout = Inf){
  options <- solver$options
  options$timeout <- lp_timeout(timeout)

  lp <- lpsolve_model(problem, options)
  status <- lpSolveAPI::solve.lpExtPtr(lp)

  if (ncol(lp) == 0){
    # Presolve removed all variables. lpSolve then always reports "optimal", even when the
    # problem is infeasible, so solve it without presolve.
    options$presolve <- "none"
    lp <- lpsolve_model(problem, options)
    status <- lpSolveAPI::solve.lpExtPtr(lp)
  }

  outcome <- unname(LP_OUTCOME[as.character(status)])
  if (is.na(outcome)){
    outcome <- "error"
  }
  values <- if (outcome %in% c("optimal", "feasible")){
    # presolve removes variables and may change names, so ask for the original problem. This
    # contains the objective, the constraints and the variables: we need the last ones
    utils::tail(lpSolveAPI::get.primal.solution(lp, orig = TRUE), ncol(problem$A))
  }
  mip_result(problem, outcome, status, values, model = lp)
}

#' @export
alternative_solver.solver_lpsolve <- function(solver, row){
  # could be a scaling issue
  warning(
    "Dropping geometric `scaling` for record ", row,
    " (?lpSolveAPI::lp.control.options)",
    call. = FALSE
  )
  solver$options$scaling <- c("range", "equilibrate", "integers")
  solver
}

# lpSolve only accepts whole seconds and uses 0 for "no limit"
lp_timeout <- function(timeout){
  timeout <- check_timeout(timeout)
  if (is.finite(timeout)) ceiling(timeout) else 0
}

#' Translate mip rules into an lpSolve problem
#'
#' @param rules `list` of [mip_rule()] objects.
#' @param objective named `numeric` with the weights of the `.delta_` variables, these are
#' minimized.
#' @param eps a mixed integer problem has no strict inequalities: `x < b` is solved as
#' `x <= b - eps`.
#' @param ... options for lpSolve, see [solver_lpsolve()].
#' @return an `lpSolveAPI` object.
#' @keywords internal
translate_mip_lp <- function(rules, objective = NULL, eps = STRICT_EPS, ...){
  options <- solver_lpsolve(...)$options
  lpsolve_model(mip_problem(rules, objective, eps), options)
}

#' @importFrom lpSolveAPI dimnames<-.lpExtPtr
lpsolve_model <- function(problem, options = list()){
  A <- problem$A
  lp <- lpSolveAPI::make.lp(nrow = nrow(A), ncol = ncol(A))
  lpSolveAPI::name.lp(lp, "errorlocate")
  do.call(lpSolveAPI::lp.control, c(list(lp), options))
  dimnames(lp) <- dimnames(A)

  for (v in seq_len(ncol(A))){
    lpSolveAPI::set.column(lp, v, A[,v])
  }

  binary <- which(problem$is_binary)
  if (length(binary)){
    lpSolveAPI::set.type(lp, binary, "binary")
  }
  real <- which(!problem$is_binary)
  if (length(real)){
    lpSolveAPI::set.type(lp, real, "real")
    lpSolveAPI::set.bounds(lp, lower = rep(-Inf, length(real)), columns = real)
  }

  for (name in names(problem$sos1)){
    add_sos(lp, name, type = 1, columns = problem$sos1[[name]])
  }
  for (name in names(problem$sos2)){
    columns <- problem$sos2[[name]]
    n <- length(columns)
    lpSolveAPI::set.bounds(lp, lower = rep(0, n), upper = rep(1, n), columns = columns)
    add_sos(lp, name, type = 2, columns = columns)
  }

  has_cost <- which(problem$cost != 0)
  if (length(has_cost)){
    lpSolveAPI::set.objfn(lp, unname(problem$cost[has_cost]), has_cost)
  }

  lpSolveAPI::set.constr.type(lp, types = sub("==", "=", problem$operator, fixed = TRUE))
  lpSolveAPI::set.constr.value(lp, problem$rhs)
  lp
}

# the weights define the order of the variables
add_sos <- function(lp, name, type, columns){
  lpSolveAPI::add.SOS(
    lp, name,
    type = type,
    priority = 1,
    columns = columns,
    weights = seq_along(columns)
  )
}
