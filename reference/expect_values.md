# Translate the values of a record into mip rules

For each variable, e.g. `x` with value 10, this creates the rule "`x` is
10, unless `.delta_x` is 1". The solver sets `.delta_x` to 1 if the
value has to change. A variable with an infinite weight gets the rule
`x == 10`.

## Usage

``` r
expect_values(values, weights, delta_names = NULL, ...)
```

## Arguments

- values:

  named `list` with the values.

- weights:

  named `numeric` with the weights, default 1 for each value.

- delta_names:

  alternative names for the `.delta_` variables, used for logarithms.

- ...:

  not used

## Value

`list` of [`mip_rule()`](mip_rule.md) objects.
