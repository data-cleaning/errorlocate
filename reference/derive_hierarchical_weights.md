# Derive weights from the reliability of variables

Sometimes you know that some variables are more reliable than others,
but not how much. This function turns such an order into weights: a more
reliable variable is only marked as an error when changing all less
reliable variables does not help.

## Usage

``` r
derive_hierarchical_weights(rules, hier_levels, strategy = c("all", "rule"))
```

## Arguments

- rules:

  rules made with
  [`validate::validator()`](https://rdrr.io/pkg/validate/man/validator.html).

- hier_levels:

  the levels, e.g. `c(age = 3, job = 2)`, or a `data.frame` with the
  columns `var` and `level`. Levels are whole numbers from 1, or `Inf`.

- strategy:

  `"all"` or `"rule"`, see section "Strategies".

## Value

named `numeric` with a weight for each variable in the rules. Use it as
`weight` in [`locate_errors()`](locate_errors.md) or
[`replace_errors()`](replace_errors.md).

## Levels

Give each variable a level. A higher level means more reliable, for
example:

- level 1: answers that are often wrong. This is the default for
  variables that you do not mention.

- level 2: variables that are more reliable.

- level 3: variables that are even more reliable, etcetera.

- `Inf`: certainly correct, never marked as an error.

Only the order counts: levels 1, 2 and 5 give the same weights as 1, 2
and 3.

## Why not use the levels as weights?

Weights are added. With weights 1 and 2, changing three variables of
level 1 (total 3) is worse than changing one variable of level 2. So the
reliable variable is marked as an error.

To prevent this the weight of a level is 1 more than the total weight of
all variables of lower levels.

## Strategies

- `"all"` (default) adds the weights of all less reliable variables.
  This guarantees that a reliable variable is only changed when there is
  no other solution.

- `"rule"` adds the weights of the less reliable variables within a
  rule, and uses the rule with the largest total. This gives smaller
  weights, but no guarantee: when a record breaks several rules, it may
  choose one reliable variable instead of several less reliable ones.

The weights increase fast with the number of levels. Two or three levels
are usually enough. A solver can not handle very large weights
accurately, so you get a warning if this happens.

## ARTIC

Reliability levels are used in ARTIC, a procedure of Istat (the Italian
National Institute of Statistics) for categorical data that uses
`errorlocate` to find errors. As in ARTIC, a higher level is more
reliable. See [`impute_donor()`](impute_donor.md) for its last step:
filling in the errors.

## References

R. Filippini and S. Toti (2026). ARTIC: Automatic random error treatment
and imputation for categorical variables. In: *4th Workshop on
Methodologies for Official Statistics, Proceedings*, pp. 201-211. Istat,
Rome. ISBN 978-88-458-2211-7.

## See also

Other weights: [`check_weights()`](check_weights.md),
[`weight_from_prob()`](weight_from_prob.md)

## Examples

``` r
rules <- validator(
  if (status == "employer") occupation == "manager",
  if (status == "employer") sector != "none",
  if (status == "employer") remote == "yes"
)
# This record breaks all three rules
data <- data.frame(
  status = "employer", occupation = "clerk", sector = "none", remote = "no"
)

# Without weights `status` is marked: that is only one error
locate_errors(data, rules)$errors
#>      status occupation sector remote
#> [1,]   TRUE      FALSE  FALSE  FALSE

# But `status` is more reliable than the other variables
weight <- derive_hierarchical_weights(rules, c(status = 2))
weight
#>     status occupation     sector     remote 
#>          4          1          1          1 
locate_errors(data, rules, weight = weight)$errors
#>      status occupation sector remote
#> [1,]  FALSE       TRUE   TRUE   TRUE

# `status` is certainly correct
derive_hierarchical_weights(rules, c(status = Inf))
#>     status occupation     sector     remote 
#>        Inf          1          1          1 
```
