# Which rules are linear?

`is_linear()` checks for each rule if it is linear: a sum of variables,
each multiplied by a number, that is compared with another sum or
number.

## Usage

``` r
is_linear(x, ...)
```

## Arguments

- x:

  rules made with
  [`validate::validator()`](https://rdrr.io/pkg/validate/man/validator.html),
  or an `expression`.

- ...:

  not used

## Value

`logical` with a value for each rule: `TRUE` if the rule is linear.

## Details

Examples of linear rules are `age >= 0`, `profit + cost == turnover` and
`cost >= 0.6 * turnover`. Not linear are for example `x * y > 1` and
`x^2 > 1`.

## Which rules can errorlocate use?

[`locate_errors()`](locate_errors.md) can use three types of rules:

- **linear** rules are about numbers, e.g. `profit + cost == turnover`.
  See `is_linear()`.

- **categorical** rules are about categories or `TRUE`/`FALSE`, e.g.
  `if (pregnant == TRUE) sex == "female"`. See
  [`is_categorical()`](is_categorical.md).

- **conditional** rules combine the other types with `if`, "or" (`|`) or
  "and" (`&`), e.g. `if (income > 0) age >= 16`. See
  [`is_conditional()`](is_conditional.md).

At least one rule of these types is needed. Other rules are ignored with
a warning. Errors that only break such a rule are not found. Examples
are rules with `!=` for numbers, products of variables, and functions of
a variable such as `mean(x)`, `abs(x)` or `nchar(x)`.

Some of these can be rewritten. A ratio such as `cost / turnover >= 0.6`
is rewritten for you into `cost >= 0.6 * turnover`, which assumes that
`turnover` is positive.

Logarithms (`log`, `log2`, `log10` and `log1p`) of a variable are
experimental: they are used after
`options(errorlocate.allow_log = TRUE)`, and are approximated.

## See also

Other rule type: [`is_categorical()`](is_categorical.md),
[`is_conditional()`](is_conditional.md)

## Examples

``` r
rules <- validator(
  y > x,                        # linear
  z + 1 < 2 * x + 3 * y,        # linear
  A %in% c("a1", "a2"),         # categorical
  if (A == "a1") B == "b1",     # categorical
  if (A == "a1") x > 1,         # conditional
  x^2 > 1                       # not supported
)
is_linear(rules)
#> [1]  TRUE  TRUE FALSE FALSE FALSE FALSE

# Which rules can not be used by `locate_errors()`?
can_be_used <- is_linear(rules) | is_categorical(rules) | is_conditional(rules)
rules[!can_be_used]
#> Object of class 'validator' with 1 elements:
#>  V6: x^2 > 1
#> Rules are evaluated using locally defined options
```
