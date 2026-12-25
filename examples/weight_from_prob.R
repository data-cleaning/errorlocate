# `income` is wrong in 10% of the records, `age` in 1%
weight <- weight_from_prob(c(age = 0.01, income = 0.10))
weight

rules <- validator(if (income > 0) age >= 16)
data <- data.frame(age = 12, income = 2000)
locate_errors(data, rules, weight = weight)$errors
