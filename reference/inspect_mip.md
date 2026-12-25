# Look inside the problem for one record

`inspect_mip()` shows how your rules and one record are translated into
the problem that is given to the solver. It is meant for advanced users
who want to find out why a result is not what they expected, or why a
record takes much time.

## Usage

``` r
inspect_mip(data, x, weight, ..., solver = "lpsolve")
```

## Arguments

- data:

  `data.frame` or `list` with the record to inspect.

- x:

  rules made with
  [`validate::validator()`](https://rdrr.io/pkg/validate/man/validator.html).
  Linear, categorical and conditional rules can be used, see
  [`is_linear()`](is_linear.md) for an explanation. Advanced: an
  `ErrorLocalizer` object.

- weight:

  optional, a `numeric` with the weight of each variable, e.g.
  `c(age = 2)`.

- ...:

  advanced: `n` is the number of points used to approximate a logarithm,
  default 10.

- solver:

  the solver to use: `"lpsolve"` (default), `"highs"`, or a solver with
  options, see [`solver_lpsolve()`](solver_lpsolve.md). For most data
  the default is fine.

## Value

a [MipRules](MipRules-class.md) object.

## Details

Use it in the same way as [`locate_errors()`](locate_errors.md): replace
the name of the function, and supply the record that you want to
inspect, e.g. `inspect_mip(data[5, ], rules)`. If `data` has more than
one record, only the first is used and you get a warning.

## What is a MIP?

MIP stands for mixed integer problem: find the values with the lowest
cost that satisfy a list of (in)equalities, in which some variables can
only be 0 or 1. In `errorlocate` each variable, e.g. `x`, has a
companion `.delta_x`. It is 1 if `x` is wrong and 0 if it is correct.
The cost is the total weight of the variables that are wrong.

## What can you do with the result?

With `mip <- inspect_mip(data, rules)`:

- `print(mip)` shows the problem.

- `mip$mip_rules()` gives the (in)equalities, made from the rules and
  the values.

- `mip$objective` gives the weights, including a little noise (see
  [`add_noise()`](add_noise.md)).

- `mip$execute()` solves the problem. In the result `$errors` tells
  which variables are wrong, `$outcome` how the search ended, and
  `$values` is an example of values that satisfy the rules.

- `mip$is_infeasible()` is `TRUE` if there is no solution.

[`vignette("inspect_mip", package = "errorlocate")`](../articles/inspect_mip.md)
explains step by step how rules are translated.

## See also

Other Mixed Integer Problem: [`MipRules-class`](MipRules-class.md)

## Examples

``` r
rules <- validator(x > 1)
data <- data.frame(x = 0) # breaks the rule

mip <- inspect_mip(data, rules)

# The problem that is given to the solver
print(mip)
#> Mip rules object:
#>    methods: '$to_lp()', '$execute', '$set_values()'
#>    properties: '$mip_rules', '$objective', '$is_infeasible', '$rules'
#> 
#> Generates the lp program (see ?inspect_mip) 
#> 
#> Model name: errorlocate
#>                        x        .delta_x            
#> Minimize               0  1.456614735304            
#> V1                    -1               0  <=  -1.001
#> x_ub                   1          -1e+07  <=       0
#> x_lb                  -1          -1e+07  <=       0
#> Kind                 Std             Std            
#> Type                Real             Int            
#> Upper                Inf               1            
#> Lower               -Inf               0            

# The rules and the values as (in)equalities. "V1" is the rule, "x_ub" and "x_lb" say that `x` is 0,
# unless `.delta_x` is 1
mip$mip_rules()
#> [[1]]
#> V1: -x < -1
#> [[2]]
#> x_ub: x - 1e+07*.delta_x <= 0
#> [[3]]
#> x_lb: -x - 1e+07*.delta_x <= 0

# The weights, including a little noise
mip$objective
#> .delta_x 
#> 1.456615 

# Solve the problem
result <- mip$execute()

# `x` is wrong
result$errors
#>    x 
#> TRUE 
result$outcome
#> [1] "optimal"

# Values that satisfy the rules: this is an example, not a good imputation
result$values
#>        x .delta_x 
#>    1.001    1.000 

# For a large problem it is easier to write it to a file
if (FALSE) { # \dontrun{
mip$write_lp("my_problem.lp")
} # }
```
