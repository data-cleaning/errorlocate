# Base class to add your own method

`ErrorLocalizer` is meant for developers who want to add another method
for finding errors. To find errors in your data use
[`locate_errors()`](locate_errors.md).

## Details

Create a class that inherits from `ErrorLocalizer`, see
[`methods::setRefClass()`](https://rdrr.io/r/methods/refClass.html),
with two methods:

- `initialize(rules, ...)` prepares the rules. It is called once.

- `locate(data, weight, ..., cl, Ncpus, timeout, solver)` finds the
  errors in `data` and returns an
  [`errorlocation-class()`](errorlocation.md) object. Arguments for your
  own method can be added.

An object of your class can be used as argument `x` of
[`locate_errors()`](locate_errors.md) and
[`replace_errors()`](replace_errors.md). `FHLocalizer` is an example,
see [FHLocalizer](FHLocalizer-class.md).
