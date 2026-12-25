rules <- validator(
  y > x,                        # linear
  z + 1 < 2 * x + 3 * y,        # linear
  A %in% c("a1", "a2"),         # categorical
  if (A == "a1") B == "b1",     # categorical
  if (A == "a1") x > 1,         # conditional
  x^2 > 1                       # not supported
)
is_linear(rules)

# Which rules can not be used by `locate_errors()`?
can_be_used <- is_linear(rules) | is_categorical(rules) | is_conditional(rules)
rules[!can_be_used]
