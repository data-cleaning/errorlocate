# Choosing a solver: lpSolve or HiGHS

`errorlocate` translates each invalid record into a mixed integer
problem, which is solved by a solver. You can choose between two:

- **lpSolve**, from package `lpSolveAPI`. This is the default and is
  always installed.
- **HiGHS** (Huangfu and Hall 2018), from package `highs` (Schwendinger
  et al. 2026). This is optional: `install.packages("highs")`.

In short:

| Your data                                                      | Solver  |
|:---------------------------------------------------------------|:--------|
| Few variables, or few errors per record                        | lpSolve |
| Records that reach the time limit (`$outcome` is `"feasible"`) | HiGHS   |
| Many connected variables and several errors per record         | HiGHS   |
| Package `highs` can not be installed                           | lpSolve |

## Use

Only the argument `solver` differs:

``` r

library(errorlocate)
#> Loading required package: validate

rules <- validator(
  profit + cost == turnover,
  cost >= 0.6 * turnover,
  turnover >= 0
)
data <- data.frame(profit = 755, cost = 125, turnover = 200)

le <- locate_errors(data, rules) # lpSolve
le$errors
#>      profit  cost turnover
#> [1,]   TRUE FALSE    FALSE
```

``` r

le <- locate_errors(data, rules, solver = "highs")
le$errors
#>      profit  cost turnover
#> [1,]   TRUE FALSE    FALSE
```

Weights, `timeout`, `Ncpus` and
[`set.seed()`](https://rdrr.io/r/base/Random.html) work the same for
both solvers. [`replace_errors()`](../reference/replace_errors.md) and
[`inspect_mip()`](../reference/inspect_mip.md) accept `solver` too.

### Did the solver find the best solution?

`$outcome` has the same meaning for both solvers:

``` r

le$outcome
#> [1] "optimal"
```

| `$outcome` | Meaning |
|:---|:---|
| `"valid"` | The record has no errors |
| `"optimal"` | According to the solver this is the solution with the lowest total weight |
| `"feasible"` | A correct solution, but there may be a better one: time ran out, or the solver was allowed to stop early |
| `"infeasible"` | There is no solution |
| `"timeout"` | No solution was found within the time limit |
| `"error"` | No solution for another reason, e.g. numerical problems |

`$status` contains the code of the solver itself, so its meaning depends
on the solver.

### Options

Each solver has its own options, that are set with
[`solver_lpsolve()`](../reference/solver_lpsolve.md) and
[`solver_highs()`](../reference/solver_lpsolve.md):

``` r

locate_errors(data, rules, solver = solver_lpsolve(presolve = "none"))
locate_errors(data, rules, solver = solver_highs(mip_rel_gap = 0.05))
```

| Purpose | lpSolve | HiGHS |
|:---|:---|:---|
| Maximum time per record | argument `timeout` | argument `timeout` |
| Accept a solution close to the best | `mip.gap` | `mip_rel_gap`, `mip_abs_gap` |
| Stop at a certain total weight | `break.at.value` | `objective_target` |
| Simplify the problem first | `presolve` | `presolve` |
| Tolerance for binary variables | `epsint` | `mip_feasibility_tolerance` |

`mip_rel_gap = 0.05` accepts a total weight that is at most 5% too high.
The outcome of such a record can be `"feasible"`. The tolerances have
been chosen with care: change these only when there is a problem.

## Speed

The benchmark uses synthetic data of a company with a number of
departments. For each department
`turnover == wages + materials + profit`, plus a ratio and a conditional
rule, and the turnovers add up to a total. So all variables are
connected. The records have either two errors (“few”), or one error per
department (“many”). There are 8 records for each combination and the
time limit is 10 seconds per record.

![Two panels with the time per record on a log scale against the number
of variables. With few errors both solvers need less than 0.1 seconds
for most records. With many errors lpSolve reaches the limit of 10
seconds from 66 variables, HiGHS stays below 0.4
seconds.](solvers_files/figure-html/speed-1.png)

*Time per record: each small dot is a record, the lines connect the
medians. The time axis is logarithmic.*

| Errors | Variables | Solver | Median time (s) | Max. time (s) | Reported as optimal | Mean total weight |
|:---|---:|:---|---:|---:|:---|---:|
| few | 6 | lpSolve | 0.0024 | 0.0045 | 8 of 8 | 1.9 |
| few | 6 | HiGHS | 0.0098 | 0.0160 | 8 of 8 | 1.9 |
| few | 10 | lpSolve | 0.0015 | 0.0045 | 8 of 8 | 1.9 |
| few | 10 | HiGHS | 0.0130 | 0.0180 | 8 of 8 | 1.9 |
| few | 18 | lpSolve | 0.0037 | 0.0150 | 8 of 8 | 1.9 |
| few | 18 | HiGHS | 0.0140 | 0.0250 | 8 of 8 | 1.9 |
| few | 34 | lpSolve | 0.0060 | 0.0120 | 8 of 8 | 2.0 |
| few | 34 | HiGHS | 0.0120 | 0.0270 | 8 of 8 | 2.0 |
| few | 66 | lpSolve | 0.0150 | 0.1200 | 8 of 8 | 2.0 |
| few | 66 | HiGHS | 0.0190 | 0.0380 | 8 of 8 | 2.0 |
| few | 98 | lpSolve | 0.1000 | 11.0000 | 6 of 8 | 2.4 |
| few | 98 | HiGHS | 0.0230 | 0.0380 | 8 of 8 | 2.0 |
| many | 6 | lpSolve | 0.0026 | 0.0071 | 8 of 8 | 1.9 |
| many | 6 | HiGHS | 0.0160 | 0.0380 | 8 of 8 | 1.9 |
| many | 10 | lpSolve | 0.0042 | 0.0065 | 8 of 8 | 1.9 |
| many | 10 | HiGHS | 0.0120 | 0.0310 | 8 of 8 | 1.9 |
| many | 18 | lpSolve | 0.0085 | 0.0370 | 8 of 8 | 3.9 |
| many | 18 | HiGHS | 0.0110 | 0.0190 | 8 of 8 | 3.9 |
| many | 34 | lpSolve | 0.5000 | 2.1000 | 8 of 8 | 6.8 |
| many | 34 | HiGHS | 0.0180 | 0.0510 | 8 of 8 | 6.8 |
| many | 66 | lpSolve | 11.0000 | 11.0000 | 2 of 8 | 15.8 |
| many | 66 | HiGHS | 0.0760 | 0.2700 | 8 of 8 | 13.5 |
| many | 98 | lpSolve | 11.0000 | 11.0000 | 0 of 8 | 27.0 |
| many | 98 | HiGHS | 0.1500 | 0.3300 | 8 of 8 | 19.4 |

- **Small problems**: lpSolve is faster, but both take only
  milliseconds. HiGHS needs about 10 ms for even the smallest record.
  This only matters when there are many invalid records: 10 ms for 100
  000 records is about 17 minutes on one processor.
- **Few errors**: lpSolve remains fast up to 66 variables. With 98
  variables some records reach the time limit.
- **Many errors**: the time for lpSolve increases sharply. With 66 or
  more variables most records reach the limit, while HiGHS solves all of
  them within half a second.

lpSolve only accepts whole seconds and checks the time now and then, so
a record can take slightly longer than `timeout`.

## Quality of the solutions

All solutions are correct: changing the located fields can make the
record valid. But they are not always the best. The *mean total weight*
in the table is, apart from a small amount of noise, the number of
fields that is marked as an error: lower is better.

- When lpSolve reached the time limit (16 of the 96 records), it marked
  on average 5.1 fields more than HiGHS, and at most 16.
- In the other 80 records both solvers found a solution with the same
  total weight.

HiGHS is sensitive to numbers of very different size. `errorlocate`
therefore scales each record around its observed values before it calls
HiGHS, and checks each solution of both solvers.

When there are several solutions with the same weight, a small random
noise decides which one is chosen. With the same
[`set.seed()`](https://rdrr.io/r/base/Random.html) both solvers normally
choose the same fields.

## Try it on your own data

The benchmark is synthetic, and the time depends strongly on your rules.
So compare the solvers on a sample of your own data:

``` r

compare_solvers <- function(data, rules, ..., timeout = 10){
  results <- lapply(c("lpsolve", "highs"), function(solver){
    set.seed(1)
    le <- locate_errors(data, rules, ..., solver = solver, timeout = timeout)
    invalid <- le$outcome != "valid"
    data.frame(
      solver       = solver,
      records      = sum(invalid),
      optimal      = sum(le$outcome == "optimal"),
      total_weight = sum(le$weight[invalid]),
      median_time  = median(le$duration[invalid]),
      total_time   = sum(le$duration)
    )
  })
  do.call(rbind, results)
}

compare_solvers(my_data[sample(nrow(my_data), 100), ], my_rules)
```

If `optimal` is equal to `records` for both solvers and the total
weights are equal, choose the fastest one. Otherwise choose the solver
with the lowest total weight.

Another strategy is to use lpSolve for all records, and HiGHS only for
the difficult ones:

``` r

le <- locate_errors(my_data, my_rules, timeout = 2)
difficult <- !le$outcome %in% c("valid", "optimal")
le_difficult <- locate_errors(my_data[difficult, ], my_rules, solver = "highs")

errors <- le$errors
errors[difficult, ] <- le_difficult$errors
```

## About the benchmark

The times were measured on a Mac mini (M1, 8 cores), with several
processes at the same time, using `lpSolveAPI` 5.5.2.0.17.15 and `highs`
1.15.1.2, each solving with one thread. The script is
[`examples/solver_benchmark.R`](https://github.com/data-cleaning/errorlocate/blob/master/examples/solver_benchmark.R).

## References

Huangfu, Qi, and J. A. Julian Hall. 2018. “Parallelizing the Dual
Revised Simplex Method.” *Mathematical Programming Computation* 10 (1):
119–42. <https://doi.org/10.1007/s12532-017-0130-5>.

Schwendinger, Florian, Balasubramanian Narasimhan, and Dirk Schumacher.
2026. *Highs: HiGHS Optimization Solver*.
<https://doi.org/10.32614/CRAN.package.highs>.
