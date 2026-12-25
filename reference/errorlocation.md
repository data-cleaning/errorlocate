# The result of locating errors

An `errorlocation` object describes which values are wrong according to
[`locate_errors()`](locate_errors.md). You do not create it yourself: it
is the result of [`locate_errors()`](locate_errors.md) and
[`errors_removed()`](errors_removed.md).

## What can you do with it?

With `le <- locate_errors(data, rules)`:

- `print(le)` shows the number of errors and missing values.

- `summary(le)` counts the errors per variable and the number of errors
  per record.

- `le$errors` or `values(le)` is a matrix with the errors.

- `values(le, na_as_error = TRUE)` is the same, but missing values are
  marked as errors.

- `as.data.frame(le)` gives the errors as a `data.frame`.

- `replace_errors(data, le)` removes the errors from the data.

## Fields

These all have one row or element for each record of the data:

- `$errors`: `matrix` with the same rows and columns as the data. `TRUE`
  is an error, `FALSE` is no error and `NA` means that the value was
  already missing in the data.

- `$weight`: the total weight of the errors. It is 0 for a valid record.
  For an invalid record it includes the weight of its missing values.

- `$outcome`: how the search for errors ended, see below.

- `$duration`: the number of seconds that was needed.

- `$status`: the code returned by the solver. Most users should look at
  `$outcome`, because the meaning of this code depends on the solver.
  For lpSolve see
  [`lpSolveAPI::solve.lpExtPtr()`](https://rdrr.io/pkg/lpSolveAPI/man/solve.lpExtPtr.html).

## What does the outcome mean?

Errors were found, or there are none:

- `"valid"`: the record satisfies all rules.

- `"optimal"`: the best solution was found.

- `"feasible"`: a solution was found, but there may be a better one.
  Usually the time limit was reached: try a higher `timeout` or another
  solver.

No solution was found. Do not use `$errors` for these records, because
all variables used in the rules can be marked:

- `"infeasible"`: no change of the values can satisfy all rules. The
  rules may contradict each other, or too many variables have weight
  `Inf`.

- `"timeout"`: the time limit was reached: try a higher `timeout` or
  another solver.

- `"error"`: the solver failed, for example because of very large and
  very small numbers in one record. Try another solver, or change the
  unit of some variables, e.g. from euros to thousands of euros.

## See also

Other error finding: [`errors_removed()`](errors_removed.md),
[`expand_weights()`](expand_weights.md),
[`locate_errors()`](locate_errors.md),
[`replace_errors()`](replace_errors.md),
[`solver_lpsolve()`](solver_lpsolve.md)
