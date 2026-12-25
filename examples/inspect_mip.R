rules <- validator(x > 1)
data <- data.frame(x = 0) # breaks the rule

mip <- inspect_mip(data, rules)

# The problem that is given to the solver
print(mip)

# The rules and the values as (in)equalities. "V1" is the rule, "x_ub" and "x_lb" say that `x` is 0,
# unless `.delta_x` is 1
mip$mip_rules()

# The weights, including a little noise
mip$objective

# Solve the problem
result <- mip$execute()

# `x` is wrong
result$errors
result$outcome

# Values that satisfy the rules: this is an example, not a good imputation
result$values

# For a large problem it is easier to write it to a file
\dontrun{
mip$write_lp("my_problem.lp")
}
