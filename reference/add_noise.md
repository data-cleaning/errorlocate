# Add a little noise to weights

`add_noise()` adds a small random number to each weight. This makes a
random choice between solutions that are equally good.

## Usage

``` r
add_noise(x, max_delta = NULL, ...)
```

## Arguments

- x:

  `numeric` vector or matrix with weights. In a matrix each row is a
  record.

- max_delta:

  optional, the maximum of the noise. By default it is derived from the
  weights.

- ...:

  not used

## Value

`x` with noise added.

## Details

Most users do not need this function, because
[`locate_errors()`](locate_errors.md) already uses it. Call it yourself
when you want to store the weights including the noise. Each record then
keeps the same choice, also when you change the order of the records or
remove some of them.

## Why is noise needed?

Suppose that either `age` or `married` is wrong, and both have weight 1.
Without noise a solver may always choose the same variable, e.g. `age`.
In a large data set all these errors would then be found in `age`, which
gives a wrong impression of its quality. With noise the errors are
divided over both variables.

## How large is the noise?

By default the noise is so small that it only decides between solutions
with the same total weight. A solution with a lower total weight always
stays better.

To do so `add_noise()` finds the largest number that divides all
weights, e.g. 1 for the weights 1, 2 and 3, and 0.1 for 2 and 4.9. The
noise is at most this number divided by the number of weights. With
`max_delta` you choose the maximum yourself.

The noise is never negative, so weights can not become zero or negative.
`Inf` and `NA` are not changed.

## See also

[`base::set.seed()`](https://rdrr.io/r/base/Random.html) to get the same
noise each time, [`expand_weights()`](expand_weights.md) to create
weights.

## Examples

``` r
# The second and third variable have the same weight. After adding noise one of
# them has a slightly lower weight, so there is always one best solution
weight <- c(age = 2, income = 1, job = 1)
set.seed(123)
add_noise(weight)
#>      age   income      job 
#> 2.095859 1.262768 1.136326 

# In a matrix each row (record) gets its own noise. The maximum is set to 0.05
weights <- rbind(weight, weight)
set.seed(123)
add_noise(weights, max_delta = 0.05)
#>             age   income      job
#> weight 2.014379 1.039415 1.020449
#> weight 2.044151 1.047023 1.002278

# Store the weights including the noise, to get the same choices each time
data <- data.frame(age = c(16, 14), married = TRUE)
rules <- validator(if (married == TRUE) age >= 17)

set.seed(123)
weights <- add_noise(expand_weights(data))
locate_errors(data, rules, weight = weights, add_noise = FALSE)$errors
#>       age married
#> [1,] TRUE   FALSE
#> [2,] TRUE   FALSE
```
