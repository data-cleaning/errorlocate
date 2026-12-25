# The second and third variable have the same weight. After adding noise one of
# them has a slightly lower weight, so there is always one best solution
weight <- c(age = 2, income = 1, job = 1)
set.seed(123)
add_noise(weight)

# In a matrix each row (record) gets its own noise. The maximum is set to 0.05
weights <- rbind(weight, weight)
set.seed(123)
add_noise(weights, max_delta = 0.05)

# Store the weights including the noise, to get the same choices each time
data <- data.frame(age = c(16, 14), married = TRUE)
rules <- validator(if (married == TRUE) age >= 17)

set.seed(123)
weights <- add_noise(expand_weights(data))
locate_errors(data, rules, weight = weights, add_noise = FALSE)$errors
