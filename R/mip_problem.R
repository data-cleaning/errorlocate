# A mixed integer problem, independent of the solver that is used.

# There are no strict inequalities in a mip: `a*x < b` is solved as `a*x <= b - STRICT_EPS`
STRICT_EPS <- 1e-3

# Translate a list of mip rules into a mip problem:
#
#     minimize cost * x   such that   A * x (operator) rhs
#
# in which `x` is a vector with binary (0 or 1) and real variables.
#
# - `sos1`: groups of binary variables (column numbers) of which at most one can be 1. A categorical
#   variable has one value. This is needed for correctness when the rules do not specify the domain
#   of the variable.
# - `sos2`: groups of variables of which only two adjacent ones can be non-zero: the points of a log
#   approximation, see `log_constraint_rules()`.
# - `observed`: the observed values of the variables, 0 if there is none. Used for scaling.
mip_problem <- function(rules, objective = NULL, eps = STRICT_EPS, observed = list()){
  m <- get_mr_matrix(rules)
  variables <- colnames(m$A)

  # variables with an infinite weight are fixed by a constraint, those with a missing value are not
  # part of the problem
  cost <- setNames(numeric(length(variables)), variables)
  used <- objective[is.finite(objective) & objective > 0]
  used <- used[names(used) %in% variables]
  cost[names(used)] <- used

  is_usable <- vapply(observed, function(v) is.numeric(v) && !is.na(v), TRUE)
  known <- intersect(names(observed)[is_usable], variables)
  observed_values <- setNames(numeric(length(variables)), variables)
  observed_values[known] <- as.numeric(unlist(observed[known]))

  is_strict <- m$operator == "<"
  structure(
    list(
      A         = m$A,
      operator  = ifelse(is_strict, "<=", m$operator),
      rhs       = ifelse(is_strict, m$b - eps, m$b),
      cost      = cost,
      observed  = observed_values,
      is_binary = get_mr_type(rules)[variables] == "binary",
      sos1      = sos_groups(variables, "^(.+?):.+$"),
      sos2      = sos_groups(variables, "^(.+\\._x)\\d+$")
    ),
    class = "mip_problem"
  )
}

# Columns that belong to the same group, `pattern` extracts the name of the group.
sos_groups <- function(variables, pattern){
  columns <- grep(pattern, variables, perl = TRUE)
  split(columns, sub(pattern, "\\1", variables[columns], perl = TRUE))
}

# Is a solution really a solution? Solvers use tolerances: with a big M of 1e7 a binary variable of
# 1e-6 counts as 0, but it still allows a value to change by 10. So round the binary variables and
# check all constraints.
#
# `tol` is the deviation that is allowed: more than the accuracy of lpSolve (about 1e-5) and less than
# `STRICT_EPS`.
is_valid_solution <- function(problem, values, tol = STRICT_EPS / 10){
  x <- values
  x[problem$is_binary] <- round(x[problem$is_binary])
  terms <- problem$A * rep(x, each = nrow(problem$A))
  excess <- rowSums(terms) - problem$rhs

  # allow for rounding errors, relative to the numbers in the constraint
  tol <- tol + 1e-5 * tol * (rowSums(abs(terms)) + abs(problem$rhs))
  is_eq <- problem$operator == "=="
  is_ge <- problem$operator == ">="
  excess[is_eq] <- abs(excess[is_eq])
  excess[is_ge] <- -excess[is_ge]

  is_exclusive <- vapply(problem$sos1, function(columns) sum(x[columns]) <= 1, TRUE)
  all(excess <= tol) && all(is_exclusive)
}
