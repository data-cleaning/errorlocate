#' Choose and tune a solver
#'
#' A solver is the software that searches for the best set of errors in a record. `errorlocate` can
#' use two of them: lpSolve and HiGHS. The default (lpSolve) is fine for most data. Read on if
#' [locate_errors()] is slow, or if it reports that it could not find the best solution.
#'
#' @section Which solver should I use?:
#'
#' - **lpSolve** (default) is fast when a record has few variables or few errors. It is installed
#'   together with `errorlocate`.
#' - **HiGHS** is a good choice when lpSolve reaches the time limit: with many connected variables
#'   and several errors in a record. You need to install it once with `install.packages("highs")`.
#'
#' `vignette("solvers", package = "errorlocate")` compares both, and shows how to test them on your
#' own data.
#'
#' @section How to choose a solver:
#'
#' In most cases the name is sufficient:
#'
#' ```
#' locate_errors(data, rules, solver = "highs")
#' ```
#'
#' Use `solver_lpsolve()` or `solver_highs()` if you want to change an option:
#'
#' ```
#' locate_errors(data, rules, solver = solver_highs(mip_rel_gap = 0.05))
#' ```
#'
#' This works the same for [replace_errors()] and [inspect_mip()]. The time limit is not an option
#' of the solver: use the argument `timeout` of [locate_errors()].
#'
#' @section Useful options for lpSolve:
#'
#' - `break.at.value`: stop as soon as a solution with a lower total weight than this value is
#'   found. This saves time if you are satisfied with such a solution.
#' - `presolve`: lpSolve first simplifies the problem, the default is `"rows"`. Try `"none"` if all
#'   variables of a record are marked as an error.
#'
#' @section Useful options for HiGHS:
#'
#' - `mip_rel_gap`: stop when the solution is almost the best one. For example, `0.05` accepts a
#'   total weight that is at most 5% too high. This can save much time.
#' - `threads`: number of processors for one record, default 1. It is more efficient to process
#'   several records at the same time, with `Ncpus` in [locate_errors()].
#' - `mip_feasibility_tolerance`: the accuracy, default `1e-9`. A larger value is not advised: it
#'   makes the solver slower and less reliable.
#'
#' @param ... options for the solver, by name. For all options see
#' [lpSolveAPI::lp.control.options()] for lpSolve and `highs::highs_available_solver_options()` for
#' HiGHS.
#' @return a `solver` object, to be used as the argument `solver`. Print it to see its options.
#' @references
#' HiGHS: Q. Huangfu and J.A.J. Hall (2018) Parallelizing the dual revised simplex method. Mathematical
#' Programming Computation, 10(1), 119-142. \doi{10.1007/s12532-017-0130-5}
#'
#' F. Schwendinger, B. Narasimhan and D. Schumacher (2026) highs: 'HiGHS' Optimization Solver. R
#' package. \doi{10.32614/CRAN.package.highs}
#' @example examples/solver.R
#' @family error finding
#' @export
solver_lpsolve <- function(...){
  # `epspivot` is a compromise. A smaller value than 1e-9 accepts pivots that are rounding errors:
  # lpSolve then may report "optimal" for a solution with too many errors. The default of lpSolve
  # (2e-7) ignores real coefficients, because these are small compared to the big M of 1e7.
  defaults <- list(
    presolve = "rows",
    epsint   = 1e-11,
    epspivot = 1e-9,
    epsd     = 1e-12
  )
  new_solver("lpsolve", defaults, list(...))
}

#' @rdname solver_lpsolve
#' @export
solver_highs <- function(...){
  if (!requireNamespace("highs", quietly = TRUE)){
    stop("Package 'highs' is needed for this solver: `install.packages(\"highs\")`.", call. = FALSE)
  }
  # The default tolerances of 1e-6 give wrong solutions in combination with a big M of 1e7, see
  # `is_valid_solution()`. Smaller values than 1e-9 make the solver less stable.
  defaults <- list(
    mip_feasibility_tolerance    = 1e-9,
    primal_feasibility_tolerance = 1e-9,
    mip_rel_gap = 1e-9,
    mip_abs_gap = 1e-9,
    threads     = 1L
  )
  new_solver("highs", defaults, list(...))
}

new_solver <- function(name, defaults, options){
  if (length(options) && (is.null(names(options)) || any(names(options) == ""))){
    stop("Solver options must be named.", call. = FALSE)
  }
  if (any(c("timeout", "time_limit") %in% names(options))){
    stop("Use the argument `timeout` of `locate_errors()` for the time limit.", call. = FALSE)
  }
  structure(
    list(name = name, options = utils::modifyList(defaults, options)),
    class = c(paste0("solver_", name), "solver")
  )
}

# `solver` is a name or a solver object
as_solver <- function(solver){
  if (inherits(solver, "solver")){
    return(solver)
  }
  if (!is.character(solver) || length(solver) != 1 || !solver %in% c("lpsolve", "highs")){
    stop(
      "`solver` should be \"lpsolve\", \"highs\" or the result of `solver_lpsolve()` ",
      "or `solver_highs()`.",
      call. = FALSE
    )
  }
  switch(
    solver,
    lpsolve = solver_lpsolve(),
    highs   = solver_highs()
  )
}

# Before version 1.3.0 lpSolve options were given directly to `locate_errors()`.
add_old_options <- function(solver, options){
  if (length(options) == 0){
    return(solver)
  }
  nms <- paste0("`", names(options), "`", collapse = ", ")
  if (!inherits(solver, "solver_lpsolve")){
    stop("Unknown arguments: ", nms, ". Solver options are set in `solver`.", call. = FALSE)
  }
  warning(
    "Solver options (", nms, ") should be set with `solver = solver_lpsolve(...)`. ",
    "Setting them directly is deprecated.",
    call. = FALSE
  )
  solver$options <- utils::modifyList(solver$options, options)
  solver
}

#' @export
print.solver <- function(x, ...){
  cat("errorlocate solver: ", x$name, "\n", sep = "")
  cat(paste0("  ", names(x$options), " = ", vapply(x$options, deparse_all, ""), "\n"), sep = "")
  invisible(x)
}

# Interface of a solver --------------------------------------------------------
#
# A solver has a method for each of these generics. To add a solver: write a function that calls
# `new_solver()`, add these methods and add its name to `as_solver()`.

# Solve a mip problem within `timeout` seconds. Returns the result of `mip_result()`.
solve_mip <- function(solver, problem, timeout = Inf){
  UseMethod("solve_mip")
}

# The solver to use when there is no solution, because of numerical problems. NULL if there is none.
alternative_solver <- function(solver, row){
  UseMethod("alternative_solver")
}

#' @export
alternative_solver.default <- function(solver, row){
  NULL
}

# The outcome of a solver. `outcome` is one of:
#
# - "optimal"   : the best solution
# - "feasible"  : a solution, but there may be a better one, e.g. because of the time limit
# - "infeasible": there is no solution
# - "timeout"   : no solution found within the time limit
# - "error"     : no solution because of another problem, e.g. numerical instability
#
# `status` is the code of the solver itself and `model` the solver specific problem.
mip_result <- function(problem, outcome, status, values = NULL, model = NULL){
  has_solution <- outcome %in% c("optimal", "feasible")
  if (has_solution && !is_valid_solution(problem, values)){
    outcome <- "error"
    has_solution <- FALSE
  }
  if (!has_solution){
    values <- rep(1, ncol(problem$A))
  }
  list(
    outcome  = outcome,
    solution = has_solution,
    status   = as.integer(status),
    values   = setNames(values, colnames(problem$A)),
    model    = model
  )
}
