# Find errors in data given a set of validation rules

Your data breaks a rule, but which value is wrong? `errorlocate` points
out the values that are most likely wrong, so that you can remove and
repair them.

## What problem does it solve?

Suppose that `profit + cost` should be equal to `turnover`, and in one
record it is not. Package `validate` tells you *that* the record is
invalid. It does not tell you *which* of the three values is wrong.

This is harder than it seems, because rules often share variables.
Changing `cost` may repair one rule and break another. `errorlocate`
looks at all rules at the same time.

## How does it choose?

`errorlocate` uses the principle of Fellegi and Holt: change as few
values as possible, such that the record can satisfy all rules. The idea
is that most values are correct, so an explanation with one error is
more likely than an explanation with three errors.

If you trust some variables more than others, you can give them a higher
*weight*. Then `errorlocate` looks for the errors with the lowest total
weight. See [`expand_weights()`](expand_weights.md).

## Getting started

1.  Write down the rules for your data with
    [`validate::validator()`](https://rdrr.io/pkg/validate/man/validator.html).

2.  Find the errors with [`locate_errors()`](locate_errors.md).

3.  Replace the errors by `NA` with
    [`replace_errors()`](replace_errors.md).

4.  Fill in the missing values, for example with
    [`impute_donor()`](impute_donor.md) for categorical data, or with
    package `simputation`.

[`vignette("errorlocate", package = "errorlocate")`](../articles/errorlocate.md)
shows these steps with an example.

## Words used in this documentation

- **record**: a row of the data, e.g. one person or one company.

- **variable**: a column of the data.

- **value**: one cell, i.e. a variable of one record. It is also called
  a field.

- **rule**: a condition that each record should satisfy, e.g.
  `age >= 0`.

- **weight**: how much you trust a value. A value with a low weight is
  sooner marked as an error.

- **solver**: the software that searches for the best solution. You only
  need to choose one when the search takes too long, see
  [`solver_lpsolve()`](solver_lpsolve.md).

## How does it work internally?

For each invalid record the rules and the values are translated into a
mixed integer problem (MIP): an optimization problem in which some
variables can only be 0 or 1. Here a 1 means "this value is wrong". A
solver then finds the solution with the lowest total weight. You do not
need to know this to use the package. If you are interested, see
[`vignette("inspect_mip", package = "errorlocate")`](../articles/inspect_mip.md).

## References

T. De Waal (2003) Processing of Erroneous and Unsafe Data. PhD thesis,
University of Rotterdam.

M. van der Loo and E. de Jonge (2018) Statistical Data Cleaning with
Applications in R, chapter 7. Wiley.
[doi:10.1002/9781118897126](https://doi.org/10.1002/9781118897126)

E. De Jonge and Van der Loo, M. (2012) Error localization as a
mixed-integer program in editrules.

lp_solve and Kjell Konis. (2011). lpSolveAPI: R Interface for lp_solve
version 5.5.2.0. R package version 5.5.2.0-5.
http://CRAN.R-project.org/package=lpSolveAPI

Q. Huangfu and J.A.J. Hall (2018) Parallelizing the dual revised simplex
method. Mathematical Programming Computation, 10(1), 119-142.
[doi:10.1007/s12532-017-0130-5](https://doi.org/10.1007/s12532-017-0130-5)

F. Schwendinger, B. Narasimhan and D. Schumacher (2026) highs: 'HiGHS'
Optimization Solver. R package.
[doi:10.32614/CRAN.package.highs](https://doi.org/10.32614/CRAN.package.highs)

## See also

Useful links:

- <https://github.com/data-cleaning/errorlocate>

- Report bugs at <https://github.com/data-cleaning/errorlocate/issues>

## Author

**Maintainer**: Edwin de Jonge <edwindjonge@gmail.com>
([ORCID](https://orcid.org/0000-0002-6580-4718))

Authors:

- Edwin de Jonge <edwindjonge@gmail.com>
  ([ORCID](https://orcid.org/0000-0002-6580-4718))

- Mark van der Loo <mark.vanderloo@gmail.com>
