rules <- validator(x > 1)
mip <- miprules(rules)

# add a record: x = 0 breaks the rule
mip$set_values(c(x = 0), weights = c(x = 1))
mip$mip_rules()

# find the errors
result <- mip$execute()
result$errors
result$outcome
