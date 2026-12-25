rules <- validator(
  job %in% c("none", "student", "employed"),
  remote %in% c("yes", "no"),
  if (age < 16) job != "employed",
  if (job != "employed") remote == "no"
)
data <- data.frame(
  age    = c(  12,        35,         50,         40,         14,        70),
  job    = c("student", "employed", "employed", "employed", "employed", "none"),
  remote = c("no",      "yes",      "no",       "no",       "no",       "yes"),
  region = c("north",   "north",    "south",    "north",    "north",    "south")
)

# 1. Find the errors and remove them. `age` was checked before, so it is fixed
weight <- derive_hierarchical_weights(rules, c(age = Inf))
set.seed(1)
cleaned <- replace_errors(data, rules, weight = weight)
cleaned

# 2. Fill in the missing values
result <- impute_donor(cleaned, rules)
result

# Which step was used for each record?
attr(result, "imputation")

# The result satisfies all rules
summary(confront(result, rules))[c("name", "passes", "fails")]
