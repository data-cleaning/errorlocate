# Choosing weights

A weight tells [`locate_errors()`](../reference/locate_errors.md) how
much you trust a variable. It searches for the errors with the lowest
total weight, so variables with a low weight are marked first. This
vignette shows how to choose weights.

| What do you know? | Use |
|:---|:---|
| Nothing: all variables are equally reliable | no weights |
| Some variables are certainly correct | `c(age = Inf)` |
| Which variables are more reliable, but not how much | [`derive_hierarchical_weights()`](../reference/derive_hierarchical_weights.md) |
| How often each variable is wrong | [`weight_from_prob()`](../reference/weight_from_prob.md) |
| The reliability differs per record | a table with a weight for each value, see [`?expand_weights`](../reference/expand_weights.md) |

## Example

``` r

library(errorlocate)
#> Loading required package: validate

rules <- validator(
  r1 = if (status == "employer") occupation == "manager",
  r2 = if (status == "employer") sector != "none",
  r3 = if (status == "employer") remote == "yes"
)
data <- data.frame(
  status     = "employer",
  occupation = "clerk",
  sector     = "none",
  remote     = "no"
)
```

This record breaks all three rules. Without weights `status` is marked
as an error, because that is the smallest number of changes:

``` r

locate_errors(data, rules)$errors
#>      status occupation sector remote
#> [1,]   TRUE      FALSE  FALSE  FALSE
```

## Some variables are more reliable

Suppose that `status` was checked before. It seems logical to give it a
higher weight, for example 2:

``` r

locate_errors(data, rules, weight = c(status = 2))$errors
#>      status occupation sector remote
#> [1,]   TRUE      FALSE  FALSE  FALSE
```

But `status` is still marked. The weights of the three other variables
add up to 3, and that is more than 2.
[`derive_hierarchical_weights()`](../reference/derive_hierarchical_weights.md)
chooses weights for which this can not happen. Give each variable a
level: a higher level is more reliable, and variables that you do not
mention have level 1.

``` r

weight <- derive_hierarchical_weights(rules, c(status = 2))
weight
#>     status occupation     sector     remote 
#>          4          1          1          1
locate_errors(data, rules, weight = weight)$errors
#>      status occupation sector remote
#> [1,]  FALSE       TRUE   TRUE   TRUE
```

Now `status` is only marked when changing the other variables does not
help.

## You know how often a variable is wrong

If you have checked a sample of the data, you know roughly how often
each variable is wrong. Use these probabilities:

``` r

weight <- weight_from_prob(c(status = 0.01, occupation = 0.10, sector = 0.20, remote = 0.10))
weight
#>     status occupation     sector     remote 
#>   4.595120   2.197225   1.386294   2.197225
locate_errors(data, rules, weight = weight)$errors
#>      status occupation sector remote
#> [1,]   TRUE      FALSE  FALSE  FALSE
```

An error in `status` has a probability of 0.01. Errors in all three
other variables together have a probability of 0.10 × 0.20 × 0.10 =
0.002. So an error in `status` is more likely, although that variable is
very reliable. This is the difference with levels: a level is a strict
order, while probabilities are weighed against each other.

This assumes that the errors are independent. That is not true if, for
example, a respondent misunderstood several related questions.

### Why these weights?

You can skip this part if you only want to use the weights.

[`locate_errors()`](../reference/locate_errors.md) minimises a *sum* of
weights, but probabilities of independent errors are *multiplied*. A
logarithm turns a product into a sum. Let $`p_i`$ be the probability
that variable $`i`$ is wrong. The probability that exactly the variables
in a set $`E`$ are wrong, and all others are correct, is

``` math
P(E) = \prod_{i \in E} p_i \prod_{i \notin E} (1 - p_i)
     = \prod_{\text{all } i} (1 - p_i) \times \prod_{i \in E} \frac{p_i}{1 - p_i}
```

The first product is the same for every set $`E`$, so only the second
one matters. Its logarithm, with a minus sign, is

``` math
\sum_{i \in E} \log \frac{1 - p_i}{p_i}
```

So with the weight $`\log((1 - p_i) / p_i)`$, the set with the lowest
total weight is the most likely set of errors. This weight is the *log
odds* that the variable is correct. It is 0 for a probability of 0.5,
and `Inf` for a probability of 0: that variable is never changed.

A simpler weight would be $`-\log(p_i)`$, but it forgets that the other
variables have to be correct. For small probabilities the difference is
small, for larger ones it can change the result:

``` r

job_rules <- validator(
  if (has_job == "yes") has_contract == "yes",
  if (has_job == "yes") has_salary == "yes"
)
job_data <- data.frame(has_job = "yes", has_contract = "no", has_salary = "no")
p <- c(has_job = 0.25, has_contract = 0.4, has_salary = 0.4)

locate_errors(job_data, job_rules, weight = weight_from_prob(p))$errors
#>      has_job has_contract has_salary
#> [1,]   FALSE         TRUE       TRUE
locate_errors(job_data, job_rules, weight = -log(p))$errors
#>      has_job has_contract has_salary
#> [1,]    TRUE        FALSE      FALSE
```

There are two ways to repair this record:

| Wrong variables | Probability | Sum of log odds | Sum of $`-\log(p)`$ |
|:---|:---|---:|---:|
| `has_contract` and `has_salary` | 0.4 × 0.4 × 0.75 = **0.12** | **0.81** | 1.83 |
| only `has_job` | 0.6 × 0.6 × 0.25 = 0.09 | 1.10 | **1.39** |

The first is more likely, and the log odds find it.

The weights only use *whether* a variable is wrong, not how strange its
value is: an age of 200 gets the same weight as an age of 17.

## Check your weights

[`check_weights()`](../reference/check_weights.md) shows what your
weights mean. Here `ocupation` is a typing error:

``` r

check_weights(c(status = 4, ocupation = 2), rules)
#>     variable weight rules ties           note
#> 1     status      4     3                    
#> 2 occupation      1     1      default weight
#> 3     sector      1     1      default weight
#> 4     remote      1     1      default weight
#> 5  ocupation      2     0        not in rules
```

The column `ties` shows variables with the same weight that are used in
the same rule. If one of these is wrong the choice is random, so use
[`set.seed()`](https://rdrr.io/r/base/Random.html) to get the same
result each time.
