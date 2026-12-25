rules <- validator(
  profit + cost == turnover,
  cost >= 0.6 * turnover,
  turnover >= 0
)
data <- data.frame(profit = 755, cost = 125, turnover = 200)

# Find and remove the errors in one step: `profit` becomes NA
replace_errors(data, rules)

# Or in two steps, so you can look at the errors before you remove them
le <- locate_errors(data, rules)
le$errors
replace_errors(data, le)
