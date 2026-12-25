# Coefficients of categorical rules

Creates a matrix with a row for each categorical rule and a column for
each category `<variable>:<category>`.

## Usage

``` r
cat_coefficients(x, ...)
```

## Arguments

- x:

  validator object

- ...:

  not used

## Value

`list` with the matrix `A`, the `operator` and the right hand side `b`
of each rule.
