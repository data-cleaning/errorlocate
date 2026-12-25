rules <- validator(
  A %in% c("a1", "a2"),         # categorical
  B %in% c("b1", "b2"),         # categorical
  if (A == "a1") B == "b1",     # categorical
  if (A == "a1") x > 1,         # conditional: `x` is a number
  y > x                         # linear
)
is_categorical(rules)
