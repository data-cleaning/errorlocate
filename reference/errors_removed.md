# See which errors were removed

[`replace_errors()`](replace_errors.md) stores the errors that it
removed together with the data. `errors_removed()` retrieves them.

## Usage

``` r
errors_removed(x, ...)
```

## Arguments

- x:

  `data.frame`, the result of [`replace_errors()`](replace_errors.md).

- ...:

  not used

## Value

an [`errorlocation-class()`](errorlocation.md) object, or `NULL` if `x`
is not the result of [`replace_errors()`](replace_errors.md).

## Details

Use it directly on the result of
[`replace_errors()`](replace_errors.md). The information can be lost
when you change the data afterwards, for example when you select rows.

## See also

Other error finding: [`errorlocation-class`](errorlocation.md),
[`expand_weights()`](expand_weights.md),
[`locate_errors()`](locate_errors.md),
[`replace_errors()`](replace_errors.md),
[`solver_lpsolve()`](solver_lpsolve.md)

## Examples

``` r
rules <- validator(
  profit + cost == turnover,
  cost >= 0.6 * turnover,
  turnover >= 0
)
data <- data.frame(profit = 755, cost = 125, turnover = 200)
cleaned <- replace_errors(data, rules)

# Which values were removed?
removed <- errors_removed(cleaned)
removed$errors
#>      profit  cost turnover
#> [1,]   TRUE FALSE    FALSE
summary(removed)
#> Variable:
#>       name errors missing
#> 1   profit      1       0
#> 2     cost      0       0
#> 3 turnover      0       0
#> Errors per record:
#>   errors records
#> 1      1       1
```
