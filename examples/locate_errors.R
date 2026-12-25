# 1. Write down the rules
rules <- validator(
  profit + cost == turnover,
  cost >= 0.6 * turnover, # cost should be at least 60% of turnover
  turnover >= 0           # cannot be negative
)

# This record is invalid: 755 + 125 is not 200
data <- data.frame(
  profit   = 755,
  cost     = 125,
  turnover = 200
)

# 2. Find the errors. `set.seed()` makes the result reproducible
set.seed(42)
le <- locate_errors(data, rules)

# `profit` is wrong: it is the only variable that can repair the record on its own. (75 was
# probably typed as 755)
le$errors
summary(le)

# 3. Remove the errors
replace_errors(data, le)


# Rules can also be about categories ...
rules <- validator(
  branch %in% c("government", "industry"),
  tax %in% c("none", "VAT"),
  if (tax == "VAT") branch == "industry"
)
data <- data.frame(
  branch = c("government", "industry"),
  tax    = c("VAT", "VAT")
)
# the first record is invalid: `branch` or `tax` is wrong. One of them is chosen at random
set.seed(42)
locate_errors(data, rules)$errors


# ... or combine categories and numbers
rules <- validator(
  married %in% c(TRUE, FALSE),
  if (married == TRUE) age >= 17
)
data <- data.frame(
  married = c(TRUE, TRUE),
  age     = c(16, 14)
)

# Weights: we trust `age` more than `married`, so `married` is marked as an error
locate_errors(data, rules, weight = c(married = 1, age = 2))$errors

# `age` is certainly correct: it is never marked
locate_errors(data, rules, weight = c(age = Inf))$errors

# Weights can differ per record: use one row for each record
weight <- data.frame(
  married = c(1, 2),
  age     = c(2, 1)
)
locate_errors(data, rules, weight = weight)$errors
