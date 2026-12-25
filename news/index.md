# Changelog

## errorlocate 1.5.0

- [`derive_hierarchical_weights()`](../reference/derive_hierarchical_weights.md)
  turns the reliability of variables (levels 1, 2, …) into weights. A
  reliable variable is only marked as an error when changing less
  reliable variables does not help. The reliability levels are those of
  ARTIC, a procedure of Istat (Filippini and Toti, 2026).

- [`impute_donor()`](../reference/impute_donor.md) fills in missing
  values with the values of a similar record without errors, such that
  the result satisfies the rules. It follows the imputation phase of
  ARTIC and is meant for categorical data.

- [`weight_from_prob()`](../reference/weight_from_prob.md) turns the
  probability of an error into a weight.

- [`check_weights()`](../reference/check_weights.md) shows what your
  weights mean for a set of rules.

- New vignettes:
  [`vignette("weights", package = "errorlocate")`](../articles/weights.md)
  on choosing weights and
  [`vignette("artic", package = "errorlocate")`](../articles/artic.md)
  on the steps of ARTIC.

## errorlocate 1.4.0

- Parallel processing uses package `mirai` (optional). `Ncpus = 4`
  starts 4 workers for one call. Workers that are started with
  [`mirai::daemons()`](https://mirai.r-lib.org/reference/daemons.html)
  are used automatically and can be reused for several calls, also on
  other computers. Without `mirai`, `Ncpus` still works by using package
  `parallel`.

- The default of `Ncpus` is no longer taken from `getOption("Ncpus")`,
  which is meant for
  [`install.packages()`](https://rdrr.io/r/utils/install.packages.html).
  If you have set that option
  [`locate_errors()`](../reference/locate_errors.md) now uses one
  processor. Use `options(errorlocate.ncpus = 4)` instead.

- Argument `cl` is deprecated. It still works, but gives a warning.

- A record that fails, or a worker that stops, no longer stops the
  processing of the other records. The failed record has the outcome
  `"error"`.

- Warnings for a record, and the files of problems that could not be
  solved, are no longer lost in parallel processing.

- [`set.seed()`](https://rdrr.io/r/base/Random.html) followed by several
  calls gives the same results for sequential and parallel processing.

## errorlocate 1.3.0

- A second solver: `locate_errors(data, rules, solver = "highs")` uses
  HiGHS (package `highs`, optional). It is a good choice for large
  problems, for which `lpSolveAPI` reaches the time limit. `lpSolveAPI`
  is still the default and is faster for small problems.

- [`solver_lpsolve()`](../reference/solver_lpsolve.md) and
  [`solver_highs()`](../reference/solver_lpsolve.md) set the options of
  a solver, e.g. `solver = solver_highs(mip_rel_gap = 0.05)`.

- Setting lpSolve options directly in
  [`locate_errors()`](../reference/locate_errors.md),
  e.g. `presolve = "none"`, still works but is deprecated. Use
  `solver = solver_lpsolve(presolve = "none")`.

- `errorlocation` has a new field `$outcome`, which has the same meaning
  for all solvers. It shows for which records the solution may not be
  the best one (`"feasible"`), e.g. because of the time limit.

- Each solution is checked against the constraints of the mixed integer
  problem. A solution that is wrong because of the tolerance of the
  solver is no longer accepted.

- Better default tolerances for lpSolve: `epsint = 1e-11` and
  `epspivot = 1e-9` (both were `1e-15`). With the old values lpSolve
  sometimes reported a solution as the best one, while it contained one
  or two errors too many. In a test with 2910 generated records this
  happened in 104 records, with the new values in none. So
  [`locate_errors()`](../reference/locate_errors.md) can find fewer
  errors than before. The old values can be set with
  `solver = solver_lpsolve(epsint = 1e-15, epspivot = 1e-15)`.

- Rules with `log2` (experimental, see
  [`?is_linear`](../reference/is_linear.md)) were approximated with the
  wrong function, so errors were missed.

- [`locate_errors()`](../reference/locate_errors.md) and
  [`inspect_mip()`](../reference/inspect_mip.md) give a clear error when
  none of the rules can be used. Previously they stopped with an
  internal error.

- New vignette
  [`vignette("solvers", package = "errorlocate")`](../articles/solvers.md)
  compares both solvers on use, speed and quality of the solution.

- The documentation is rewritten for new users: it explains the terms
  that are used, how errors are chosen, how to read the result and what
  to do when no solution is found. The examples are explained step by
  step.

## errorlocate 1.2.0

### Bug fixes: errors that were missed

These bugs accepted invalid records, so results can differ from earlier
versions.

- Rules with three or more `&` clauses used only two of them, e.g.
  `if (x > 0) y > 0 & z > 0 & w > 0`.

- Rules with an “or” in the condition, e.g. `if (x > 0 | y > 0) z > 0`,
  or with an “and” on the left side of an “or”,
  e.g. `(x > 0 & y > 0) | z > 0`, were not translated correctly.

- Rules with `||` or `&&` were ignored for data with more than one
  record (since R 4.3).

- When a rule can not be evaluated by `validate`, all records are now
  checked. Previously such a rule was ignored when selecting the invalid
  records.

- A record could be reported as solved when all its variables were fixed
  with `Inf` weights, even if no solution exists.

- A constant in a rule, e.g. `x <= max_x`, was treated as a variable
  that can have any value.

- A missing column was not reported when a function with the same name
  exists, e.g. `c` or `t`.

### Other bug fixes

- `timeout` (default 60 seconds) is now the total time for a record.
  Previously a record without a solution was tried again with a new time
  limit.

- `$duration` is always in seconds, it was in minutes for records that
  took more than 60 seconds.

- [`set.seed()`](https://rdrr.io/r/base/Random.html) now gives the same
  result for sequential and parallel processing.

- [`add_noise()`](../reference/add_noise.md) could make a solution with
  a higher weight the best one, when weights are not whole numbers. It
  also failed for weights that are all `Inf`, and added no noise when a
  weight was zero.

- `NA` in a named `weight` vector now fixes a variable, as documented in
  [`expand_weights()`](../reference/expand_weights.md). It was changed
  into 1.

- [`replace_errors()`](../reference/replace_errors.md) used `ref` as
  `weight`.

- Variable names that contain `_delta_` gave an error.

- [`in_range()`](https://rdrr.io/pkg/validate/man/in_range.html) within
  a conditional rule is now supported.

- [`as.data.frame()`](https://rdrr.io/pkg/validate/man/as.data.frame.html)
  on an `errorlocation` ignored `row.names`.

- [`as.character()`](https://rdrr.io/r/base/character.html) on a mip
  rule removed digits from coefficients, e.g. `1.1*y` became `1.y`.

- A localizer made with
  [`fh_localizer()`](../reference/FHLocalizer-class.md) was changed by
  `$locate()` when a rule contains a constant, which affected its later
  use.

### Changes

- `ref` and `value = "suggestion"` now give an error. They were
  accepted, but did not work. As a consequence weights must be named in
  [`replace_errors()`](../reference/replace_errors.md): use
  `replace_errors(data, rules, weight = w)`.

- `inspect_mip()$execute()` has a default time limit of 60 seconds.

- On a cluster, a slow record no longer holds up other records.

- The translation of rules into a mixed integer problem is described in
  [`vignette("inspect_mip")`](../articles/inspect_mip.md).

## errorlocate 1.1.1

CRAN release: 2023-09-30

- Fix for R 4.3.2: `is.atomic(NULL)` was `TRUE`, but now it is `FALSE`.

## errorlocate 1.1

CRAN release: 2022-06-29

- For values `> 1e7` in combination with another value `NA`
  `locate_errors` generated an error. Reported and fixed by Ramon
  Reinders (issue
  [\#36](https://github.com/data-cleaning/errorlocate/issues/36))

- support for `in_range` (issue
  [\#33](https://github.com/data-cleaning/errorlocate/issues/33))

## errorlocate 1.0.0

CRAN release: 2022-03-31

- Fixed a nasty bug in which variable names are mangled by lpsolveAPI,
  depending on the seed / added random noise. Thanks to Patrick
  Driessens

- Added `expand_weights`, which helps in specifying detailed weights for
  records

- Removed a bug: `Ncpus` was ignored in `replace_errors`

## errorlocate 0.9.9

CRAN release: 2021-05-03

- Added support for Inf weights, thanks to Guido van den Heuvel.

- Improved default setting of solver `epsd = 1e-12` provides better
  numerical stability.

- Too aggressive presolve default for lpSolveAPI (c(“rows”, “cols”))
  (issue [\#34](https://github.com/data-cleaning/errorlocate/issues/34))
  , switching back to presolve=“rows”. Thanks to Sander Scholtus.

## errorlocate 0.9.8

CRAN release: 2021-02-01

- Added parallel processing options, resulting in speed and memory
  consumption improvements. (also for `Ncpus=1`).

- simple ratio’s are taken into account and rewritten into linear rules:
  `cost/turnover > 0.6` will be rewritten into `cost > 0.6 * turnover`.

- bug fix issue
  [\#31](https://github.com/data-cleaning/errorlocate/issues/31): when a
  record was invalid, but all rules involving the invalidation contained
  missing variables, the record was skipped by errorlocate.

- Bug fix for issue
  [\#30](https://github.com/data-cleaning/errorlocate/issues/30): when a
  value \>= 1e7 was encountered, all fields were flagged erroneous.
  Thanks to Garðar Páll Gíslason.

- Bug fix for log1p, log10 function approximation.

- In long running `locate_error` sessions, the mip solver returned for
  some records a numerical instability error code. Seems to be an
  instability in lpSolve. Resubmitting same record does return a
  solution. When a numerical instability in lpSolve is reported a record
  is try again. When this fails, it is saved in mps format to the
  temporary directory (with a warning).

## errorlocate 0.5.1

CRAN release: 2020-11-27

- Better name generation for soft linear equality constraints
- Only values of the data.frame that are used in the constraints are
  added to the matrix.
- Fix for issue
  [\#25](https://github.com/data-cleaning/errorlocate/issues/25), when a
  variable contains only one category. Thanks to
  [@nickforr](https://github.com/nickforr).
- Fix/warning for issue
  [\#27](https://github.com/data-cleaning/errorlocate/issues/27), using
  an integer variable for categories. Thanks to Jeffrey Hoogland for
  reporting.
- Fix for handling NA logical values (issue
  [\#29](https://github.com/data-cleaning/errorlocate/issues/29)).
- Added status and duration info to `errorlocation`. Thanks to Sander
  Scholtus
- Improved progress bar, showing percentage and taking into account
  records without errors
- added `inspect_mip` function, allowing for an in depth examination of
  the mip translation and execution. Making it easier to debug/find what
  is wrong with a record / rule set
- experimental functionality for log transformed variables, can be
  switched on with `options(errorlocate.allow_log = TRUE)`. This makes
  it possible to formulate constraints
  `total_salary >= min_salary * n_employees` as
  `log(total_salary) >= log(min_salary) + log(n_employees)`.

## errorlocate 0.4

CRAN release: 2020-09-29

- Implemented optimization, only invalid records are now treated. Can
  greatly enhance processing time! Thanks to Jos de Waard.
- Fixed issue
  [\#21](https://github.com/data-cleaning/errorlocate/issues/21), thanks
  to Sander Scholtus: strict equalities
- Fixed issue
  [\#22](https://github.com/data-cleaning/errorlocate/issues/22), thanks
  to Sander Scholtus: missing columns in data.
- Fixed issue
  [\#23](https://github.com/data-cleaning/errorlocate/issues/23),
  “` ==”” FALSE in if clause was handled incorrectly.`

## errorlocate 0.3.0

CRAN release: 2020-02-06

- Fixed issue
  [\#19](https://github.com/data-cleaning/errorlocate/issues/19) and
  [\#20](https://github.com/data-cleaning/errorlocate/issues/20): rules
  now may contain var_group and assignments
- Fixed an issue with soft constraints: type of variables was sometimes
  incorrect
- Parsing of if statements with more than 2 expressions in the condition
  is now improved

## errorlocate 0.2.0

CRAN release: 2019-07-01

- Fixed issue
  [\#17](https://github.com/data-cleaning/errorlocate/issues/17):
  if-rules may contain a linear equality.
