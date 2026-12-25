# Rules as a mixed integer problem

`miprules()` translates rules made with
[`validate::validator()`](https://rdrr.io/pkg/validate/man/validator.html)
into a mixed integer problem (MIP). This is the internal engine of the
package.

## Details

Most users do not need it: use [`locate_errors()`](locate_errors.md) to
find errors, and [`inspect_mip()`](inspect_mip.md) to see how a record
is translated. Use `miprules()` if you want to do these steps yourself,
for example to solve many variations of a record.

## Steps

1.  `mip <- miprules(rules)` translates the rules.

2.  `mip$set_values(values, weights)` adds the values of a record, and
    their weights.

3.  `mip$execute()` solves the problem.

## Methods

- `$set_values(values, weights)` sets the values of a record and their
  weights. Both have the names of the variables. Without weights all
  variables have weight 1. Without values the record is removed.

- `$execute(timeout = 60, ...)` solves the problem within `timeout`
  seconds. Other arguments are options for the solver, see
  [`solver_lpsolve()`](solver_lpsolve.md). The result is a list with,
  among others:

  - `$errors`: which variables are wrong.

  - `$outcome`: how the search ended, see
    [`errorlocation-class()`](errorlocation.md).

  - `$values`: values of all variables in the problem, that satisfy the
    rules.

- `$is_infeasible()` is `TRUE` if there is no solution, `FALSE` if there
  is one and `NA` if this is not known. Before `$set_values()` it checks
  the rules only: `TRUE` means that they contradict each other.

- `$mip_rules()` gives the list of (in)equalities.

- `$to_lp()` gives the problem as an `lpSolveAPI` object.

- `$write_lp(filename, ...)` writes the problem to a file, see
  [`lpSolveAPI::write.lp()`](https://rdrr.io/pkg/lpSolveAPI/man/write.lp.html).

## See also

Other Mixed Integer Problem: [`inspect_mip()`](inspect_mip.md)

## Examples

``` r
rules <- validator(x > 1)
mip <- miprules(rules)

# add a record: x = 0 breaks the rule
mip$set_values(c(x = 0), weights = c(x = 1))
mip$mip_rules()
#> [[1]]
#> V1: -x < -1
#> [[2]]
#> x_ub: x - 1e+07*.delta_x <= 0
#> [[3]]
#> x_lb: -x - 1e+07*.delta_x <= 0

# find the errors
result <- mip$execute()
result$errors
#>    x 
#> TRUE 
result$outcome
#> [1] "optimal"
```
