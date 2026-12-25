# Find errors with the method of Fellegi and Holt

`FHLocalizer` is the class that does the work for
[`locate_errors()`](locate_errors.md). Most users do not need it and can
use [`locate_errors()`](locate_errors.md).

## Details

For each invalid record it finds the set of variables with the lowest
total weight that has to change to satisfy all rules. It does this by
solving a mixed integer problem, see [`inspect_mip()`](inspect_mip.md).

## Very large and very small numbers

Solvers have a limited accuracy. If a record contains both very large
and very small numbers, the solver may fail. It helps to change the unit
of the large variables, e.g. from euros to thousands of euros. Remember
to change your rules as well.

Numbers above 1e7 (or below -1e7) can not be used: they are treated as
missing, with a warning.
