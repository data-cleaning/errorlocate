rules <- validator(
  if (A == "a1") x > 1,         # conditional
  if (y > 0) x >= 0,            # conditional
  y == 0 | x >= 0,              # conditional: "or"
  if (A == "a1") B == "b1",     # categorical: there are no numbers
  y > x                         # linear
)
is_conditional(rules)
