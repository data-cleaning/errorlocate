# Derive weights from the probability of an error

If you know how often each variable is wrong, e.g. from an earlier check
of the data, this function turns these probabilities into weights.

## Usage

``` r
weight_from_prob(p)
```

## Arguments

- p:

  named `numeric` with the probability of an error for each variable,
  e.g. `c(age = 0.01, income = 0.1)`. A `matrix` with a probability for
  each value is also possible.

## Value

the weights, with the same names and dimensions as `p`. Use it as
`weight` in [`locate_errors()`](locate_errors.md) or
[`replace_errors()`](replace_errors.md). Variables that you do not
mention get weight 1 there, which is a probability of 0.27. So it is
better to mention all variables of the rules.

## Details

The weight is `log((1 - p) / p)`. With these weights
[`locate_errors()`](locate_errors.md) finds the errors that are most
likely, assuming that errors in different variables are independent of
each other.

A probability of 0 gives weight `Inf`: the variable is never wrong.
Probabilities of 0.5 and higher can not be used: the variable is then
more often wrong than right.

## See also

Other weights: [`check_weights()`](check_weights.md),
[`derive_hierarchical_weights()`](derive_hierarchical_weights.md)

## Examples

``` r
# `income` is wrong in 10% of the records, `age` in 1%
weight <- weight_from_prob(c(age = 0.01, income = 0.10))
weight
#>      age   income 
#> 4.595120 2.197225 

rules <- validator(if (income > 0) age >= 16)
data <- data.frame(age = 12, income = 2000)
locate_errors(data, rules, weight = weight)$errors
#>        age income
#> [1,] FALSE   TRUE
```
