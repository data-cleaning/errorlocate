# Replace errors with NA

`replace_errors()` returns a copy of your data in which the errors are
replaced with `NA`. All other values stay the same.

## Usage

``` r
replace_errors(
  data,
  x,
  ref = NULL,
  ...,
  cl = NULL,
  Ncpus = getOption("errorlocate.ncpus"),
  value = c("NA", "suggestion")
)

# S4 method for class 'data.frame,validator'
replace_errors(
  data,
  x,
  ref = NULL,
  ...,
  cl = NULL,
  Ncpus = getOption("errorlocate.ncpus"),
  value = c("NA", "suggestion")
)

# S4 method for class 'data.frame,ErrorLocalizer'
replace_errors(
  data,
  x,
  ref = NULL,
  ...,
  cl = NULL,
  Ncpus = getOption("errorlocate.ncpus"),
  value = c("NA", "suggestion")
)

# S4 method for class 'data.frame,errorlocation'
replace_errors(
  data,
  x,
  ref = NULL,
  ...,
  cl = NULL,
  Ncpus = NULL,
  value = c("NA", "suggestion")
)
```

## Arguments

- data:

  `data.frame` with the data to be checked.

- x:

  rules made with
  [`validate::validator()`](https://rdrr.io/pkg/validate/man/validator.html),
  or the result of [`locate_errors()`](locate_errors.md).

- ref:

  not supported yet: gives an error when it is used.

- ...:

  passed on to [`locate_errors()`](locate_errors.md), e.g. `weight`,
  `timeout` or `solver`. Not used when `x` is the result of
  [`locate_errors()`](locate_errors.md).

- cl:

  deprecated, use `Ncpus`, see [`locate_errors()`](locate_errors.md).

- Ncpus:

  number of processors to use, see
  [`locate_errors()`](locate_errors.md).

- value:

  only `"NA"` can be used: errors are replaced with `NA`. `"suggestion"`
  is not supported yet.

## Value

`data` in which the errors are replaced with `NA`.

## Two ways to use it

1.  `replace_errors(data, rules)` finds the errors and removes them in
    one step.

2.  `replace_errors(data, le)` removes the errors that you found earlier
    with `le <- locate_errors(data, rules)`.

The second way lets you look at the errors before you remove them. It is
also faster if you already have the result, because finding the errors
is the slow part.

## What was removed?

Use [`errors_removed()`](errors_removed.md) on the result to see which
values were removed.

If no solution was found for a record, *all* variables used in the rules
can be marked as an error, and these are replaced too. You will get a
warning. In that case use the second way and look at `le$outcome` first.

## What to do next

The new `NA` values can be filled in (imputed). For categorical data use
[`impute_donor()`](impute_donor.md): it takes your rules into account.
For numbers you can use the packages `deductive` and `simputation`.
Check the data again afterwards with
[`validate::confront()`](https://rdrr.io/pkg/validate/man/confront.html),
because an imputed value can also break a rule.

## See also

[`errorlocation-class()`](errorlocation.md) for the description of the
errors.

Other error finding: [`errorlocation-class`](errorlocation.md),
[`errors_removed()`](errors_removed.md),
[`expand_weights()`](expand_weights.md),
[`locate_errors()`](locate_errors.md),
[`solver_lpsolve()`](solver_lpsolve.md)

## Examples

``` r
rules <- validator(
  profit + cost == turnover,
  cost >= 0.6 * turnover,
  turnover >= 0
)
data <- data.frame(profit = 755, cost = 125, turnover = 200)

# Find and remove the errors in one step: `profit` becomes NA
replace_errors(data, rules)
#>   profit cost turnover
#> 1     NA  125      200

# Or in two steps, so you can look at the errors before you remove them
le <- locate_errors(data, rules)
le$errors
#>      profit  cost turnover
#> [1,]   TRUE FALSE    FALSE
replace_errors(data, le)
#>   profit cost turnover
#> 1     NA  125      200
```
