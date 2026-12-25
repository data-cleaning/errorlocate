# Choose and tune a solver

A solver is the software that searches for the best set of errors in a
record. `errorlocate` can use two of them: lpSolve and HiGHS. The
default (lpSolve) is fine for most data. Read on if
[`locate_errors()`](locate_errors.md) is slow, or if it reports that it
could not find the best solution.

## Usage

``` r
solver_lpsolve(...)

solver_highs(...)
```

## Arguments

- ...:

  options for the solver, by name. For all options see
  [`lpSolveAPI::lp.control.options()`](https://rdrr.io/pkg/lpSolveAPI/man/lp.control.options.html)
  for lpSolve and
  [`highs::highs_available_solver_options()`](https://rdrr.io/pkg/highs/man/highs_available_solver_options.html)
  for HiGHS.

## Value

a `solver` object, to be used as the argument `solver`. Print it to see
its options.

## Which solver should I use?

- **lpSolve** (default) is fast when a record has few variables or few
  errors. It is installed together with `errorlocate`.

- **HiGHS** is a good choice when lpSolve reaches the time limit: with
  many connected variables and several errors in a record. You need to
  install it once with `install.packages("highs")`.

[`vignette("solvers", package = "errorlocate")`](../articles/solvers.md)
compares both, and shows how to test them on your own data.

## How to choose a solver

In most cases the name is sufficient:

    locate_errors(data, rules, solver = "highs")

Use `solver_lpsolve()` or `solver_highs()` if you want to change an
option:

    locate_errors(data, rules, solver = solver_highs(mip_rel_gap = 0.05))

This works the same for [`replace_errors()`](replace_errors.md) and
[`inspect_mip()`](inspect_mip.md). The time limit is not an option of
the solver: use the argument `timeout` of
[`locate_errors()`](locate_errors.md).

## Useful options for lpSolve

- `break.at.value`: stop as soon as a solution with a lower total weight
  than this value is found. This saves time if you are satisfied with
  such a solution.

- `presolve`: lpSolve first simplifies the problem, the default is
  `"rows"`. Try `"none"` if all variables of a record are marked as an
  error.

## Useful options for HiGHS

- `mip_rel_gap`: stop when the solution is almost the best one. For
  example, `0.05` accepts a total weight that is at most 5% too high.
  This can save much time.

- `threads`: number of processors for one record, default 1. It is more
  efficient to process several records at the same time, with `Ncpus` in
  [`locate_errors()`](locate_errors.md).

- `mip_feasibility_tolerance`: the accuracy, default `1e-9`. A larger
  value is not advised: it makes the solver slower and less reliable.

## References

HiGHS: Q. Huangfu and J.A.J. Hall (2018) Parallelizing the dual revised
simplex method. Mathematical Programming Computation, 10(1), 119-142.
[doi:10.1007/s12532-017-0130-5](https://doi.org/10.1007/s12532-017-0130-5)

F. Schwendinger, B. Narasimhan and D. Schumacher (2026) highs: 'HiGHS'
Optimization Solver. R package.
[doi:10.32614/CRAN.package.highs](https://doi.org/10.32614/CRAN.package.highs)

## See also

Other error finding: [`errorlocation-class`](errorlocation.md),
[`errors_removed()`](errors_removed.md),
[`expand_weights()`](expand_weights.md),
[`locate_errors()`](locate_errors.md),
[`replace_errors()`](replace_errors.md)

## Examples

``` r
rules <- validator(
  profit + cost == turnover,
  cost >= 0.6 * turnover,
  turnover >= 0
)
data <- data.frame(profit = 755, cost = 125, turnover = 200)

# By default lpSolve is used. This changes one of its options
locate_errors(data, rules, solver = solver_lpsolve(presolve = "none"))$errors
#>      profit  cost turnover
#> [1,]   TRUE FALSE    FALSE

# The options that are used
solver_lpsolve()
#> errorlocate solver: lpsolve
#>   presolve = "rows"
#>   epsint = 1e-11
#>   epspivot = 1e-09
#>   epsd = 1e-12

# HiGHS is optional: install it with `install.packages("highs")`
if (requireNamespace("highs", quietly = TRUE)){
  print(locate_errors(data, rules, solver = "highs")$errors)

  # Accept a solution that is at most 5% worse than the best one, and
  # use at most 10 seconds for a record
  le <- locate_errors(
    data, rules,
    solver  = solver_highs(mip_rel_gap = 0.05),
    timeout = 10
  )
  print(le$outcome)
}
#>      profit  cost turnover
#> [1,]   TRUE FALSE    FALSE
#> [1] "optimal"
```
