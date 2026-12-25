# Translate mip rules into an lpSolve problem

Translate mip rules into an lpSolve problem

## Usage

``` r
translate_mip_lp(rules, objective = NULL, eps = STRICT_EPS, ...)
```

## Arguments

- rules:

  `list` of [`mip_rule()`](mip_rule.md) objects.

- objective:

  named `numeric` with the weights of the `.delta_` variables, these are
  minimized.

- eps:

  a mixed integer problem has no strict inequalities: `x < b` is solved
  as `x <= b - eps`.

- ...:

  options for lpSolve, see [`solver_lpsolve()`](solver_lpsolve.md).

## Value

an `lpSolveAPI` object.
