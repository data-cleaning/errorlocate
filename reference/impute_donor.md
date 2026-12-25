# Fill in missing values with values of a similar record

After [`replace_errors()`](replace_errors.md) the errors in your data
are `NA`. `impute_donor()` fills in these values with the values of
another record, the *donor*, such that the result satisfies the rules.
The donor is chosen at random from records without errors that are
similar.

## Usage

``` r
impute_donor(data, rules, strata = NULL, min_donors = 1)
```

## Arguments

- data:

  `data.frame` in which the errors are replaced with `NA`, the result of
  [`replace_errors()`](replace_errors.md).

- rules:

  rules made with
  [`validate::validator()`](https://rdrr.io/pkg/validate/man/validator.html),
  the same as used for finding the errors.

- strata:

  optional, names of variables for which the donor must have the same
  value, e.g. `c("region", "age_class")`. They do not have to be part of
  the rules.

- min_donors:

  the minimum number of possible donors in steps 1 and 2, default 1. If
  there are less, the next step is tried. A higher value prevents that
  one record is used very often.

## Value

`data` in which the missing values are filled in, with attribute
`"imputation"`.

## Details

It follows the imputation phase of ARTIC (Filippini and Toti, 2026), a
procedure of Istat for categorical data.

## How is a donor chosen?

A donor is a record that satisfies all rules and has no missing values
in the variables of the rules. For each record the steps below are
tried, until a donor is found. Each step is less strict than the
previous one:

- **1**: the donor has the same values for all other variables in the
  rules.

- **2a**: these values may differ, as long as it makes no difference for
  the rules. For example, if the only rule about age is
  `if (age < 16) job == "none"`, the ages 30 and 50 are equivalent.

- **2b**: the same, but only for variables that share a rule with the
  missing values.

- **3**: the missing values are drawn from the values of all donors, as
  long as the result satisfies the rules. Missing values that do not
  share a rule can have a different donor.

- **4**: the same as step 3, but `strata` are ignored. If no donor has
  suitable values, a random combination of existing values that
  satisfies the rules is used.

In steps 1 and 2 all missing values of a record come from the same
donor, so the relation between these variables is preserved. Steps 3 and
4 should be exceptions: when they are used often, use fewer `strata`.

## Checking the result

`attr(result, "imputation")` is a `data.frame` with a row for each
record that had missing values: the `record` (row number), the
`variables` that were missing, and the `step` that was used. The step is
`NA` when no suitable values were found. The missing values are then not
filled in, and you get a warning.

## For which data?

The method is meant for categorical variables. Numbers can be used in
the rules, e.g. `age >= 16`, but filling in numbers often fails for
rules such as `profit + cost == turnover`: it is unlikely that a donor
has exactly the right amount.

Only variables that are used in the rules are filled in.

## Differences with ARTIC

ARTIC is a complete procedure with a user interface and reports. This
function only does the imputation. It does not limit the number of times
that a donor is used. In step 4 it first uses the values of donors,
before it combines values at random.

## References

R. Filippini and S. Toti (2026). ARTIC: Automatic random error treatment
and imputation for categorical variables. In: *4th Workshop on
Methodologies for Official Statistics, Proceedings*, pp. 201-211. Istat,
Rome. ISBN 978-88-458-2211-7.

I.P. Fellegi and D. Holt (1976). A systematic approach to automatic edit
and imputation. *Journal of the American Statistical Association*,
71(353), 17-35.
[doi:10.1080/01621459.1976.10481472](https://doi.org/10.1080/01621459.1976.10481472)

## See also

[`derive_hierarchical_weights()`](derive_hierarchical_weights.md) for
the reliability levels of ARTIC,
[`base::set.seed()`](https://rdrr.io/r/base/Random.html) to get the same
donors each time.

## Examples

``` r
rules <- validator(
  job %in% c("none", "student", "employed"),
  remote %in% c("yes", "no"),
  if (age < 16) job != "employed",
  if (job != "employed") remote == "no"
)
data <- data.frame(
  age    = c(  12,        35,         50,         40,         14,        70),
  job    = c("student", "employed", "employed", "employed", "employed", "none"),
  remote = c("no",      "yes",      "no",       "no",       "no",       "yes"),
  region = c("north",   "north",    "south",    "north",    "north",    "south")
)

# 1. Find the errors and remove them. `age` was checked before, so it is fixed
weight <- derive_hierarchical_weights(rules, c(age = Inf))
set.seed(1)
cleaned <- replace_errors(data, rules, weight = weight)
cleaned
#>   age      job remote region
#> 1  12  student     no  north
#> 2  35 employed    yes  north
#> 3  50 employed     no  south
#> 4  40 employed     no  north
#> 5  14     <NA>     no  north
#> 6  70     none   <NA>  south

# 2. Fill in the missing values
result <- impute_donor(cleaned, rules)
result
#>   age      job remote region
#> 1  12  student     no  north
#> 2  35 employed    yes  north
#> 3  50 employed     no  south
#> 4  40 employed     no  north
#> 5  14  student     no  north
#> 6  70     none     no  south

# Which step was used for each record?
attr(result, "imputation")
#>   record variables step
#> 1      5       job   2a
#> 2      6    remote   2b

# The result satisfies all rules
summary(confront(result, rules))[c("name", "passes", "fails")]
#>   name passes fails
#> 1   V1      6     0
#> 2   V2      6     0
#> 3   V3      6     0
#> 4   V4      6     0
```
