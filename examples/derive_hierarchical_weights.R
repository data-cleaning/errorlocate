rules <- validator(
  if (status == "employer") occupation == "manager",
  if (status == "employer") sector != "none",
  if (status == "employer") remote == "yes"
)
# This record breaks all three rules
data <- data.frame(
  status = "employer", occupation = "clerk", sector = "none", remote = "no"
)

# Without weights `status` is marked: that is only one error
locate_errors(data, rules)$errors

# But `status` is more reliable than the other variables
weight <- derive_hierarchical_weights(rules, c(status = 2))
weight
locate_errors(data, rules, weight = weight)$errors

# `status` is certainly correct
derive_hierarchical_weights(rules, c(status = Inf))

# this could also have been done directly :-)
locate_errors(data, rules, weight = c(status=Inf))$errors
