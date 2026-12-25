rules <- validator(
  profit + cost == turnover,
  cost >= 0.6 * turnover,
  turnover >= 0
)
data <- data.frame(profit = 755, cost = 125, turnover = 200)
cleaned <- replace_errors(data, rules)

# Which values were removed?
removed <- errors_removed(cleaned)
removed$errors
summary(removed)
