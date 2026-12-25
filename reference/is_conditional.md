# Which rules are conditional?

`is_conditional()` checks for each rule if it is a combination of
conditions, of which at least one is about numbers.

## Usage

``` r
is_conditional(rules, ...)
```

## Arguments

- rules:

  rules made with
  [`validate::validator()`](https://rdrr.io/pkg/validate/man/validator.html),
  or an `expression`.

- ...:

  not used

## Value

`logical` with a value for each rule: `TRUE` if the rule is conditional.

## Details

Examples are `if (income > 0) age >= 16` and
`if (job == "manager") income >= 1000`. A rule with "or" is also
conditional: `income == 0 | age >= 16`.

A rule with only categories, e.g.
`if (pregnant == TRUE) sex == "female"`, is not called conditional but
categorical: see [`is_categorical()`](is_categorical.md).

## Which rules can errorlocate use?

[`locate_errors()`](locate_errors.md) can use three types of rules:

- **linear** rules are about numbers, e.g. `profit + cost == turnover`.
  See [`is_linear()`](is_linear.md).

- **categorical** rules are about categories or `TRUE`/`FALSE`, e.g.
  `if (pregnant == TRUE) sex == "female"`. See
  [`is_categorical()`](is_categorical.md).

- **conditional** rules combine the other types with `if`, "or" (`|`) or
  "and" (`&`), e.g. `if (income > 0) age >= 16`. See `is_conditional()`.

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
[`is_linear()`](is_linear.md)

## Examples

``` r
rules <- validator(
  if (A == "a1") x > 1,         # conditional
  if (y > 0) x >= 0,            # conditional
  y == 0 | x >= 0,              # conditional: "or"
  if (A == "a1") B == "b1",     # categorical: there are no numbers
  y > x                         # linear
)
is_conditional(rules)
#> [1]  TRUE  TRUE  TRUE FALSE FALSE
```
