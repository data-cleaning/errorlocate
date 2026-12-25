# Compares located errors with an exhaustive search, see helper-reference.R

# A small comparison that is always done, also on CRAN
describe("locate_errors is optimal for a few records", {
  domain <- list(x = 0:4, y = 0:4, z = 0:4)
  rules <- c("x + y == z", "if (x > 0) y >= 2")
  weight <- c(x = 3, y = 2, z = 4)
  d <- data.frame(x = c(1, 4, 0, 2), y = c(1, 0, 3, 2), z = c(2, 4, 1, 4))

  it("with lpsolve", {
    expect_optimal(rules, d, weight, domain, solver = "lpsolve")
  })
  it("with highs", {
    skip_if_not_installed("highs")
    expect_optimal(rules, d, weight, domain, solver = "highs")
  })
})

# The complete comparison takes too long for CRAN
skip_on_cran()
describe_optimal("lpsolve")
