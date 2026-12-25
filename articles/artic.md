# From errors to clean data: the steps of ARTIC

ARTIC (Automatic Random error Treatment and Imputation for Categorical
variables) is a procedure of Istat, the Italian National Institute of
Statistics (Filippini and Toti 2026). It finds and corrects random
errors in categorical survey data with the method of Fellegi and Holt
(Fellegi and Holt 1976). This vignette shows how to do its steps with
`errorlocate`.

| Phase of ARTIC | In R |
|:---|:---|
| 1\. Check the rules and the data | packages `validatetools` and `validate` |
| 2\. Find the errors, with weights or reliability levels | [`replace_errors()`](../reference/replace_errors.md) and [`derive_hierarchical_weights()`](../reference/derive_hierarchical_weights.md) |
| 3\. Fill in the errors with values of a donor | [`impute_donor()`](../reference/impute_donor.md) |

ARTIC itself also has a user interface and extensive reports, which are
not part of `errorlocate`. The authors use `errorlocate` for phase 2.
[`impute_donor()`](../reference/impute_donor.md) is our own
implementation, based on their description.

## Example data

A small artificial survey about work. `age` and `region` come from a
register and are correct.

``` r

library(errorlocate)
#> Loading required package: validate

rules <- validator(
  status %in% c("employee", "self-employed", "none"),
  occupation %in% c("manager", "professional", "worker", "none"),
  remote %in% c("yes", "no"),
  if (age < 15) status == "none",
  if (status == "none") occupation == "none",
  if (status != "none") occupation != "none",
  if (occupation == "none") remote == "no",
  if (occupation == "worker") remote == "no"
)

set.seed(1)
n <- 1000
data <- data.frame(
  age        = sample(10:70, n, replace = TRUE),
  region     = sample(c("north", "south"), n, replace = TRUE),
  status     = "none",
  occupation = "none",
  remote     = "no"
)
works <- which(data$age >= 15 & runif(n) < 0.7)
data$status[works] <- sample(c("employee", "self-employed"), length(works), TRUE, prob = c(0.8, 0.2))
data$occupation[works] <- sample(c("manager", "professional", "worker"), length(works), TRUE)
at_office <- works[data$occupation[works] != "worker"]
data$remote[at_office] <- sample(c("yes", "no"), length(at_office), TRUE)
truth <- data

# make errors
wrong <- sample(n, 60)
data$status[wrong[1:10]] <- "none"
data$occupation[wrong[11:40]] <- sample(c("manager", "worker", "none"), 30, TRUE)
data$remote[wrong[41:60]] <- "yes"
```

## Phase 1: check the data

``` r

summary(confront(data, rules))[c("name", "items", "passes", "fails")]
#>   name items passes fails
#> 1   V1  1000   1000     0
#> 2   V2  1000   1000     0
#> 3   V3  1000   1000     0
#> 4   V4  1000   1000     0
#> 5   V5  1000    988    12
#> 6   V6  1000    994     6
#> 7   V7  1000    992     8
#> 8   V8  1000    992     8
```

ARTIC also checks if the rules contradict each other. That can be done
with `validatetools::is_infeasible(rules)`.

## Phase 2: find the errors

`age` is certainly correct (`Inf`) and `status` is more reliable (level
2) than the other variables (level 1):

``` r

weight <- derive_hierarchical_weights(rules, c(age = Inf, status = 2))
weight
#>     status occupation     remote        age 
#>          3          1          1        Inf

cleaned <- replace_errors(data, rules, weight = weight)
summary(errors_removed(cleaned))
#> Variable:
#>         name errors missing
#> 4 occupation     22       0
#> 5     remote     14       0
#> 1        age      0       0
#> 2     region      0       0
#> 3     status      0       0
#> Errors per record:
#>   errors records
#> 1      0     968
#> 2      1      28
#> 3      2       4
```

## Phase 3: fill in the errors

The errors are now `NA`.
[`impute_donor()`](../reference/impute_donor.md) fills them in with the
values of a similar record without errors, from the same region:

``` r

result <- impute_donor(cleaned, rules, strata = "region")
table(attr(result, "imputation")$step)
#> 
#>  1 2a 
#> 28  4
```

In step 1 the donor has the same values for the other variables in the
rules, including `age`. In step 2a the donor may have a different value
if this makes no difference for the rules: here all ages from 15 are
equivalent. The later steps are less strict, see
[`?impute_donor`](../reference/impute_donor.md). They should be used for
a small part of the records only.

All records now satisfy the rules:

``` r

summary(confront(result, rules))[c("name", "items", "passes", "fails")]
#>   name items passes fails
#> 1   V1  1000   1000     0
#> 2   V2  1000   1000     0
#> 3   V3  1000   1000     0
#> 4   V4  1000   1000     0
#> 5   V5  1000   1000     0
#> 6   V6  1000   1000     0
#> 7   V7  1000   1000     0
#> 8   V8  1000   1000     0
```

## What can you expect?

The purpose is a data set that is consistent and gives good totals. It
does not recover the true value of each record. In this example we know
the truth. There were 42 wrong values. Of these, 18 were found. The
others did not break a rule or another variable was marked, so better
rules would help. The distribution of `occupation` (in %) hardly
changes:

    #>             manager none professional worker
    #> truth          22.0 34.8         23.4   19.8
    #> with errors    22.1 35.0         22.8   20.1
    #> result         22.3 35.6         22.4   19.7

## References

Fellegi, Ivan P., and David Holt. 1976. “A Systematic Approach to
Automatic Edit and Imputation.” *Journal of the American Statistical
Association* 71 (353): 17–35.
<https://doi.org/10.1080/01621459.1976.10481472>.

Filippini, Romina, and Simona Toti. 2026. “ARTIC: Automatic Random Error
Treatment and Imputation for Categorical Variables.” *4th Workshop on
Methodologies for Official Statistics, Proceedings* (Rome), 201–11.
