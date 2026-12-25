describe("derive_hierarchical_weights", {
  rules <- validator(
    if (A == "a") B == "b",
    if (A == "a") C == "c",
    if (A == "a") D == "d",
    x >= 0
  )

  it("gives a level more weight than all lower levels together", {
    w <- derive_hierarchical_weights(rules, c(A = 3, B = 2))
    expect_equal(w, c(A = 8, B = 4, C = 1, D = 1, x = 1))
  })
  it("uses the largest rule for strategy 'rule'", {
    w <- derive_hierarchical_weights(rules, c(A = 2), strategy = "rule")
    expect_equal(w, c(A = 2, B = 1, C = 1, D = 1, x = 1))
  })
  it("only uses the order of the levels", {
    expect_equal(
      derive_hierarchical_weights(rules, c(A = 9, B = 4)),
      derive_hierarchical_weights(rules, c(A = 3, B = 2))
    )
  })
  it("accepts a data.frame and fixed variables", {
    levels <- data.frame(var = c("A", "x"), level = c(2, Inf))
    expect_equal(derive_hierarchical_weights(rules, levels), c(A = 4, B = 1, C = 1, D = 1, x = Inf))
  })
  it("checks the levels", {
    expect_error(derive_hierarchical_weights(rules, 2), "one level for each variable")
    expect_error(derive_hierarchical_weights(rules, c(A = 1, A = 2)), "one level for each variable")
    expect_error(derive_hierarchical_weights(rules, c(A = 0)), "whole numbers from 1")
    expect_error(derive_hierarchical_weights(rules, c(A = 1.5)), "whole numbers from 1")
    expect_error(derive_hierarchical_weights(rules, data.frame(A = 1)), "columns 'var' and 'level'")
    expect_warning(derive_hierarchical_weights(rules, c(a = 2)), "Ignoring levels of 'a'")
  })
  it("warns for very large weights", {
    vars <- paste0("x", 1:40)
    many <- validator(.data = data.frame(rule = paste(vars, ">= 0"), name = vars))
    levels <- setNames(rep(1:10, 4), vars)
    expect_warning(derive_hierarchical_weights(many, levels), "larger than")
  })
  it("changes a reliable variable only if there is no other solution", {
    d <- data.frame(A = "a", B = "x", C = "x", D = "x", x = 1)
    w <- derive_hierarchical_weights(rules, c(A = 2))
    errors <- locate_errors(d, rules, weight = w)$errors
    expect_equal(errors[1, ], c(A = FALSE, B = TRUE, C = TRUE, D = TRUE, x = FALSE))
    # the levels themselves are not sufficient
    errors <- locate_errors(d, rules, weight = c(A = 2))$errors
    expect_true(errors[1, "A"])
  })
})

describe("weight_from_prob", {
  it("finds the most likely errors", {
    p <- c(x = 0.3, y = 0.05, z = 0.2)
    rules <- validator(x == y, x == z)
    d <- data.frame(x = 1, y = 2, z = 2)
    # `x`, or both `y` and `z`
    errors <- locate_errors(d, rules, weight = weight_from_prob(p))$errors
    expect_equal(errors[1, ], c(x = TRUE, y = FALSE, z = FALSE))

    # `y` and `z` are together more likely than `x`
    p <- c(x = 0.01, y = 0.3, z = 0.3)
    errors <- locate_errors(d, rules, weight = weight_from_prob(p))$errors
    expect_equal(errors[1, ], c(x = FALSE, y = TRUE, z = TRUE))
  })
  it("gives a fixed variable for probability 0", {
    expect_equal(weight_from_prob(c(a = 0, b = 0.2)), c(a = Inf, b = log(4)))
  })
  it("checks the probabilities", {
    expect_error(weight_from_prob(c(a = 0.5)), "probabilities")
    expect_error(weight_from_prob(c(a = -0.1)), "probabilities")
    expect_error(weight_from_prob(c(a = NA_real_)), "probabilities")
  })
})

describe("check_weights", {
  rules <- validator(r1 = x + y == z, r2 = x >= 0)
  it("describes the weights", {
    res <- check_weights(c(x = 1, z = 2, q = 1), rules)
    expect_equal(res$variable, c("x", "y", "z", "q"))
    expect_equal(res$weight, c(1, 1, 2, 1))
    expect_equal(res$rules, c(2, 1, 1, 0))
    expect_equal(res$ties, c("y", "x", "", ""))
    expect_equal(res$note, c("", "default weight", "", "not in rules"))
  })
  it("reports weights that can not be used", {
    expect_equal(check_weights(c(x = 0, y = 1, z = NA), rules)$note, c("not positive", "", "fixed"))
    expect_warning(check_weights(c(x = Inf), rules), "rule\\(s\\): r2")
    expect_error(check_weights(c(1, 2), rules), "vector with names")
  })
})
