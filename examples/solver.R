rules <- validator(
  profit + cost == turnover,
  cost >= 0.6 * turnover,
  turnover >= 0
)
data <- data.frame(profit = 755, cost = 125, turnover = 200)

# By default lpSolve is used. This changes one of its options
locate_errors(data, rules, solver = solver_lpsolve(presolve = "none"))$errors

# The options that are used
solver_lpsolve()

# HiGHS is optional: install it with `install.packages("highs")`
if (requireNamespace("highs", quietly = TRUE)){
  print(locate_errors(data, rules, solver = "highs")$errors)

  # Accept a solution that is at most 5% worse than the best one, and
  # use at most 10 seconds for a record
  le <- locate_errors(
    data, rules,
    solver  = solver_highs(mip_rel_gap = 0.05),
    timeout = 10
  )
  print(le$outcome)
}
