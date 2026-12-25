# Tell which variables you trust

A weight says how much you trust a value. When a record is invalid,
values with a low weight are marked as an error before values with a
high weight. `expand_weights()` turns a short description, such as
`c(age = 2)`, into a table with a weight for each value in the data.

## Usage

``` r
expand_weights(dat, weight = NULL, as.data.frame = FALSE, ...)
```

## Arguments

- dat:

  `data.frame` with the data to be checked.

- weight:

  the weights, see section "Ways to specify weights".

- as.data.frame:

  if `TRUE` the result is a `data.frame`, otherwise a `matrix`.

- ...:

  not used

## Value

`matrix` or `data.frame` with a weight for each value of `dat`.

## Details

You often do not need this function:
[`locate_errors()`](locate_errors.md) and
[`replace_errors()`](replace_errors.md) accept the same `weight` and
call `expand_weights()` for you. It is useful to check your weights, or
as a start for weights that differ per record: create the table, adjust
it, and use it as `weight`.

## Choosing weights

[`locate_errors()`](locate_errors.md) searches for the errors with the
lowest *total* weight, so weights are added:

- With `c(age = 3, income = 1, job = 1)` it rather changes both `income`
  and `job` (total 2) than `age` (3).

- With `c(age = 1.5, income = 1, job = 1)` it rather changes `age` (1.5)
  than both others (2). But if changing either `age` or `income` is
  enough, it chooses `income`.

If you have no reason to trust one variable more than another, do not
use weights. Otherwise start with small differences, e.g. between 1 and
2, and look at the result. Weights should be positive.

## Ways to specify weights

- `NULL` (default): all values have weight 1.

- a vector with names, e.g. `c(age = 2)`: the same weights for each
  record. Variables that are not mentioned have weight 1.

- a vector without names: one weight for each column of the data, in the
  same order.

- a `data.frame` or `matrix` with a row for each record: different
  weights per record. Columns that are not mentioned have weight 1.

## Values that must not change

Use weight `Inf` for a value that is certainly correct, e.g. an
identification number or a value from an official register. It is never
marked as an error. `NA` has the same meaning.

`Inf` is better than a very large number: it makes the problem smaller,
so it is faster and more accurate. If too many values are fixed there
may be no solution left, see "outcome" in
[`errorlocation-class()`](errorlocation.md).

## See also

Other error finding: [`errorlocation-class`](errorlocation.md),
[`errors_removed()`](errors_removed.md),
[`locate_errors()`](locate_errors.md),
[`replace_errors()`](replace_errors.md),
[`solver_lpsolve()`](solver_lpsolve.md)

## Examples

``` r
dat <- data.frame(
  age     = c(49, 23),
  country = c("NL", "DE")
)

# `age` is more reliable than `country`
expand_weights(dat, c(age = 2, country = 1))
#>      age country
#> [1,]   2       1
#> [2,]   2       1

# The same without names: use the order of the columns
expand_weights(dat, c(2, 1))
#>      age country
#> [1,]   2       1
#> [2,]   2       1

# Variables that are not mentioned have weight 1
expand_weights(dat, c(country = 5))
#>      age country
#> [1,]   1       5
#> [2,]   1       5

# `country` must not be changed
expand_weights(dat, c(country = Inf))
#>      age country
#> [1,]   1     Inf
#> [2,]   1     Inf

# A different weight for `country` in each record
expand_weights(dat, data.frame(country = c(1, 5)))
#>      age country
#> [1,]   1       1
#> [2,]   1       5

# Create a table, adjust it and use it in `locate_errors()`:
# the age of the second person is less reliable
weight <- expand_weights(dat, c(age = 2), as.data.frame = TRUE)
weight$age[2] <- 0.5
weight
#>   age country
#> 1 2.0       1
#> 2 0.5       1

rules <- validator(if (country == "DE") age >= 25)
locate_errors(dat, rules, weight = weight)$errors
#>        age country
#> [1,] FALSE   FALSE
#> [2,]  TRUE   FALSE
```
