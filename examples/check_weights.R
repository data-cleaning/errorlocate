rules <- validator(
  r1 = if (income > 0) age >= 16,
  r2 = if (job == "none") income == 0
)

# `incme` is a typing error, so `income` has the default weight
check_weights(c(age = 3, incme = 2, job = 1), rules)
