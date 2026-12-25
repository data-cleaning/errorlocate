context("soft-rule")

describe("soft_lin_rule",{
  it("can transform a lin rule into a softrule",{
    e <- quote(x <= 2)
    mr <- lin_mip_rule_(e, name="x")
    sr <- soft_lin_rule(mr, M = 100)

    expect_equal(sr$a, c(x=1, .delta_x = -100))
    expect_equal(sr$op, "<=")
    expect_equal(sr$rule, "x")
    expect_equal(sr$b, 2)
    expect_equal(sr$type, c(x="double", .delta_x = "binary"))
  })

  it("can transform a cat rule into a softrule",{
    e <- quote(A == 'a')
    mr <- cat_mip_rule_(e, name="A")
    sr <- soft_cat_rule(mr)

    expect_equal(sr$a, c('A:a'=1, .delta_A = 1))
    expect_equal(sr$op, "==")
    expect_equal(sr$b, 1)
    expect_equal(sr$rule, "A")
    expect_equal(sr$type, c("A:a"="binary", .delta_A = "binary"))
  })

  it ("can transform a list of num values into softrules", {
    values <- list(x=42)

    sr <- expect_values(values)[[1]]
    expect_equal(sr$a, c(x=1, .delta_x = -1e7))
    expect_equal(sr$op, "<=")
    expect_equal(sr$rule, "x_ub")
    expect_equal(sr$b, 42)
    expect_equal(sr$type, c(x="double", .delta_x = "binary"))

    sr <- expect_values(values)[[2]]
    expect_equal(sr$a, c(x=-1, .delta_x = -1e7))
    expect_equal(sr$op, "<=")
    expect_equal(sr$rule, "x_lb")
    expect_equal(sr$b, -42)
  })

  it ("can transform a list of categorical values into softrules", {
    values <- list(A="a")

    sr <- expect_values(values)[[1]]
    expect_equal(sr$a, c('A:a'=1, .delta_A = 1))
    expect_equal(sr$op, "==")
    expect_equal(sr$b, 1)
    expect_equal(sr$rule, "A")
  })

  it ("handles NA logical values correctly",{
    values <- list(L = NA)
    sr <- expect_values(values)[[1]]
    # 0*L + .delta_L == 1: a missing value is always changed
    expect_equal(sr$a, c(L = 0, .delta_L = 1))
    expect_equal(sr$b, 1)
  })

  it ("handles NA real values correctly",{
    values <- list(L = NA_real_)
    sr <- expect_values(values)
    expect_equal(sr, list())
  })

  it ("ignores large positive and negative values", {
    expect_equal(expect_values(list(x = 2e7)), list())
    expect_equal(expect_values(list(x = -2e7)), list())
  })
})
