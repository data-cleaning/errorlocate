# Which rules are categorical?

`is_categorical()` checks for each rule if it is purely about categories
or `TRUE`/`FALSE` values, and not about numbers.

## Usage

``` r
is_categorical(x, ...)
```

## Arguments

- x:

  rules made with
  [`validate::validator()`](https://rdrr.io/pkg/validate/man/validator.html),
  or an `expression`.

- ...:

  not used

## Value

`logical` with a value for each rule: `TRUE` if the rule is categorical.

## Details

Examples are `sex %in% c("male", "female")` and
`if (pregnant == TRUE) sex == "female"`. The last one contains an `if`,
but it is categorical because all its parts are categorical.

Store categories in your data as `character` or `factor`. Categories
that are stored as numbers, e.g. 1 and 2, give an error in
[`locate_errors()`](locate_errors.md).

## Which rules can errorlocate use?

[`locate_errors()`](locate_errors.md) can use three types of rules:

- **linear** rules are about numbers, e.g. `profit + cost == turnover`.
  See [`is_linear()`](is_linear.md).

- **categorical** rules are about categories or `TRUE`/`FALSE`, e.g.
  `if (pregnant == TRUE) sex == "female"`. See `is_categorical()`.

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

Other rule type: [`is_conditional()`](is_conditional.md),
[`is_linear()`](is_linear.md)

## Examples

``` r
rules <- validator(
  A %in% c("a1", "a2"),         # categorical
  B %in% c("b1", "b2"),         # categorical
  if (A == "a1") B == "b1",     # categorical
  if (A == "a1") x > 1,         # conditional: `x` is a number
  y > x                         # linear
)
is_categorical(rules)
#> [1]  TRUE  TRUE  TRUE FALSE FALSE
```
