# Find errors in data

`locate_errors()` checks each record (row) of your data with a set of
rules. If a record breaks a rule, it searches for the values that are
most likely wrong. Your data is not changed: use
[`replace_errors()`](replace_errors.md) to remove the errors.

## Usage

``` r
locate_errors(
  data,
  x,
  ...,
  cl = NULL,
  Ncpus = getOption("errorlocate.ncpus"),
  timeout = 60,
  solver = "lpsolve"
)

# S4 method for class 'data.frame,validator'
locate_errors(
  data,
  x,
  weight = NULL,
  ref = NULL,
  ...,
  cl = NULL,
  Ncpus = getOption("errorlocate.ncpus"),
  timeout = 60,
  solver = "lpsolve"
)

# S4 method for class 'data.frame,ErrorLocalizer'
locate_errors(
  data,
  x,
  weight = NULL,
  ref = NULL,
  ...,
  cl = NULL,
  Ncpus = getOption("errorlocate.ncpus"),
  timeout = 60,
  solver = "lpsolve"
)
```

## Arguments

- data:

  `data.frame` with the data to be checked.

- x:

  rules made with
  [`validate::validator()`](https://rdrr.io/pkg/validate/man/validator.html).
  Linear, categorical and conditional rules can be used, see
  [`is_linear()`](is_linear.md) for an explanation. Advanced: an
  `ErrorLocalizer` object.

- ...:

  advanced settings: `add_noise = FALSE` switches off the random choice
  between equally good solutions. Setting lpSolve options here is
  deprecated, use `solver = solver_lpsolve(...)`.

- cl:

  deprecated, use `Ncpus` or
  [`mirai::daemons()`](https://mirai.r-lib.org/reference/daemons.html).
  A cluster made with
  [`parallel::makeCluster()`](https://rdrr.io/r/parallel/makeCluster.html),
  or a number of processes for
  [`parallel::mclapply()`](https://rdrr.io/r/parallel/mclapply.html).

- Ncpus:

  number of processors to use. By default the workers that you started
  with
  [`mirai::daemons()`](https://mirai.r-lib.org/reference/daemons.html)
  are used, and otherwise one processor. Use
  `options(errorlocate.ncpus = 4)` to change the default. See section
  "Using several processors".

- timeout:

  maximum number of seconds for one record, default 60. Use `Inf` for no
  limit. lpSolve checks the time only now and then, so it can take
  slightly longer.

- solver:

  the solver to use: `"lpsolve"` (default), `"highs"`, or a solver with
  options, see [`solver_lpsolve()`](solver_lpsolve.md). For most data
  the default is fine.

- weight:

  optional, how much you trust each variable, e.g.
  `c(age = 2, income = 1)`. See section "Which variables do you trust?"
  and [`expand_weights()`](expand_weights.md).

- ref:

  not supported yet: gives an error when it is used.

## Value

an [`errorlocation-class()`](errorlocation.md) object that describes the
errors.

## How are the errors chosen?

For each invalid record `locate_errors()` searches for the smallest set
of values that has to change to satisfy all rules. If you supply
weights, it searches for the set with the lowest total weight.

An error is therefore a *suggestion*: the most likely explanation given
your rules and weights. More and better rules give better suggestions.
Variables that are not used in any rule are never marked as an error.

## Reading the result

The result is an [`errorlocation-class()`](errorlocation.md) object, say
`le`:

- `summary(le)` counts the errors per variable and per record.

- `le$errors` has a row for each record and a column for each variable.
  `TRUE` is an error, `FALSE` is no error and `NA` means that the value
  was already missing.

- `le$outcome` tells how the search ended for each record. Check this
  when you get a warning: if no solution was found, *all* variables used
  in the rules can be marked as an error.

## Which variables do you trust?

By default all variables are equally likely to be wrong. With `weight`
you can change that:

- `weight = c(age = 2, income = 1)`: `age` is more reliable, so `income`
  is marked first.

- `weight = c(age = Inf)`: `age` is certainly correct and is never
  marked.

- `weight = derive_hierarchical_weights(rules, c(age = 2))`: `age` is
  only marked if there is no other solution, see
  [`derive_hierarchical_weights()`](derive_hierarchical_weights.md).

Variables that you do not mention have weight 1. See
[`expand_weights()`](expand_weights.md) for other possibilities, such as
different weights per record.

## Getting the same result each time

Sometimes there are several solutions that are equally good. For
example, if `profit + cost` is not equal to `turnover` and there are no
other rules, each of the three can be wrong. `locate_errors()` then
chooses one at random.

Use [`base::set.seed()`](https://rdrr.io/r/base/Random.html) before
calling `locate_errors()` to get the same choice each time. The result
does not depend on the number of processors.

## When it takes too long

The time needed increases with the number of connected rules and with
the number of errors in a record. You can:

- use several processors, e.g. `Ncpus = 4`, see the next section.

- try another solver: `solver = "highs"`, see
  [`solver_lpsolve()`](solver_lpsolve.md).

- set a lower `timeout`. The best solution found so far is then used,
  but there may be a better one.

`le$duration` contains the number of seconds for each record.

## Using several processors

The records can be divided over several R processes, called workers.
This needs package `mirai`: `install.packages("mirai")`. There are two
ways:

- `locate_errors(data, rules, Ncpus = 4)` starts 4 workers and stops
  them afterwards. This is the easiest way.

- `mirai::daemons(4)` starts workers that you can use for several calls.
  `locate_errors()` uses them automatically. Stop them with
  `mirai::daemons(0)`. The workers can also be on other computers, see
  [`?mirai::daemons`](https://mirai.r-lib.org/reference/daemons.html).

Starting workers takes about a second, so it only pays off when one
processor needs more than a few seconds. The workers need the same
version of `errorlocate` as your session.

The result is the same for each number of workers. If a worker fails for
a record, the other records are still processed. The failed record gets
the outcome `"error"`, with a warning.

## See also

[`vignette("errorlocate", package = "errorlocate")`](../articles/errorlocate.md)
for an introduction,
[`parallel::detectCores()`](https://rdrr.io/r/parallel/detectCores.html)
for the number of processors of your computer.

Other error finding: [`errorlocation-class`](errorlocation.md),
[`errors_removed()`](errors_removed.md),
[`expand_weights()`](expand_weights.md),
[`replace_errors()`](replace_errors.md),
[`solver_lpsolve()`](solver_lpsolve.md)

## Examples

``` r
# 1. Write down the rules
rules <- validator(
  profit + cost == turnover,
  cost >= 0.6 * turnover, # cost should be at least 60% of turnover
  turnover >= 0           # cannot be negative
)

# This record is invalid: 755 + 125 is not 200
data <- data.frame(
  profit   = 755,
  cost     = 125,
  turnover = 200
)

# 2. Find the errors. `set.seed()` makes the result reproducible
set.seed(42)
le <- locate_errors(data, rules)

# `profit` is wrong: it is the only variable that can repair the record on its own. (75 was
# probably typed as 755)
le$errors
#>      profit  cost turnover
#> [1,]   TRUE FALSE    FALSE
summary(le)
#> Variable:
#>       name errors missing
#> 1   profit      1       0
#> 2     cost      0       0
#> 3 turnover      0       0
#> Errors per record:
#>   errors records
#> 1      1       1

# 3. Remove the errors
replace_errors(data, le)
#>   profit cost turnover
#> 1     NA  125      200


# Rules can also be about categories ...
rules <- validator(
  branch %in% c("government", "industry"),
  tax %in% c("none", "VAT"),
  if (tax == "VAT") branch == "industry"
)
data <- data.frame(
  branch = c("government", "industry"),
  tax    = c("VAT", "VAT")
)
# the first record is invalid: `branch` or `tax` is wrong. One of them is chosen at random
set.seed(42)
locate_errors(data, rules)$errors
#>      branch   tax
#> [1,]   TRUE FALSE
#> [2,]  FALSE FALSE


# ... or combine categories and numbers
rules <- validator(
  married %in% c(TRUE, FALSE),
  if (married == TRUE) age >= 17
)
data <- data.frame(
  married = c(TRUE, TRUE),
  age     = c(16, 14)
)

# Weights: we trust `age` more than `married`, so `married` is marked as an error
locate_errors(data, rules, weight = c(married = 1, age = 2))$errors
#>      married   age
#> [1,]    TRUE FALSE
#> [2,]    TRUE FALSE

# `age` is certainly correct: it is never marked
locate_errors(data, rules, weight = c(age = Inf))$errors
#>      married   age
#> [1,]    TRUE FALSE
#> [2,]    TRUE FALSE

# Weights can differ per record: use one row for each record
weight <- data.frame(
  married = c(1, 2),
  age     = c(2, 1)
)
locate_errors(data, rules, weight = weight)$errors
#>      married   age
#> [1,]    TRUE FALSE
#> [2,]   FALSE  TRUE
```
