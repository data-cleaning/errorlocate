# Check weights before you use them

`check_weights()` shows what your weights mean for a set of rules. It
helps to find typing errors in names, weights that can not be used, and
rules that can never be repaired.

## Usage

``` r
check_weights(weight, rules)
```

## Arguments

- weight:

  named `numeric` with the weight of each variable.

- rules:

  rules made with
  [`validate::validator()`](https://rdrr.io/pkg/validate/man/validator.html).

## Value

`data.frame` with a row for each variable:

- `variable`: its name.

- `weight`: its weight. This is 1 if you did not mention it.

- `rules`: the number of rules that use the variable.

- `ties`: variables with the same weight that are used in the same rule.
  If one of them is wrong, the choice between them is random.

- `note`: `"default weight"`, `"fixed"` (never changed),
  `"not in rules"` (has no effect) or `"not positive"` (use a larger
  weight).

You get a warning if all variables of a rule are fixed: a record that
breaks this rule has no solution.

## See also

Other weights:
[`derive_hierarchical_weights()`](derive_hierarchical_weights.md),
[`weight_from_prob()`](weight_from_prob.md)

## Examples

``` r
rules <- validator(
  r1 = if (income > 0) age >= 16,
  r2 = if (job == "none") income == 0
)

# `incme` is a typing error, so `income` has the default weight
check_weights(c(age = 3, incme = 2, job = 1), rules)
#>   variable weight rules   ties           note
#> 1   income      1     2    job default weight
#> 2      age      3     1                      
#> 3      job      1     1 income               
#> 4    incme      2     0          not in rules
```
