# Create one (in)equality of a mixed integer problem

A `mip_rule` stores `a[1]*x1 + a[2]*x2 + ... <op> b`, e.g.
`x - 2*y <= 3`.

## Usage

``` r
mip_rule(a, op, b, rule, type, weight = Inf, ...)
```

## Arguments

- a:

  `numeric` with the coefficients, its names are the variables.

- op:

  operator: `"<="`, `"=="`, `">="`, `">"` or `"<"`.

- b:

  `numeric`, the right hand side.

- rule:

  name of the rule.

- type:

  `character` with the type of each variable: `"double"` (default) or
  `"binary"` (0 or 1).

- weight:

  weight of the rule. `Inf` (default) means that the rule must be
  satisfied.

- ...:

  not used

## Value

a `mip_rule` object.
