dat <- data.frame(
  age     = c(49, 23),
  country = c("NL", "DE")
)

# `age` is more reliable than `country`
expand_weights(dat, c(age = 2, country = 1))

# The same without names: use the order of the columns
expand_weights(dat, c(2, 1))

# Variables that are not mentioned have weight 1
expand_weights(dat, c(country = 5))

# `country` must not be changed
expand_weights(dat, c(country = Inf))

# A different weight for `country` in each record
expand_weights(dat, data.frame(country = c(1, 5)))

# Create a table, adjust it and use it in `locate_errors()`:
# the age of the second person is less reliable
weight <- expand_weights(dat, c(age = 2), as.data.frame = TRUE)
weight$age[2] <- 0.5
weight

rules <- validator(if (country == "DE") age >= 25)
locate_errors(dat, rules, weight = weight)$errors
