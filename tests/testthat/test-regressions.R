# Bugs found in the review of version 1.1.2, see PLAN.md

describe("missing columns", {
  it("are reported when a function has the same name", {
    expect_error(locate_errors(data.frame(y = 1), validator(c > 0, y > 0)), "Missing column.*'c'")
    expect_error(inspect_mip(data.frame(y = 1), validator(c > 0, y > 0)), "Missing.*'c'")
  })
  it("may be a constant, which then has its value", {
    assign("max_x_el", 10, envir = globalenv())
    on.exit(rm("max_x_el", envir = globalenv()))
    rules <- validator(x <= max_x_el)
    le <- locate_errors(data.frame(x = c(5, 20)), rules)
    expect_equal(le$errors[, "x"], c(FALSE, TRUE))
    expect_true(inspect_mip(data.frame(x = 20), rules)$execute()$errors[["x"]])
  })
  it("do not change the localizer", {
    loc <- fh_localizer(validator(x > pi))
    locate_errors(data.frame(x = 1), loc)
    expect_equal(loc$._miprules$._vars, c("x", "pi"))
  })
})

describe("unsupported arguments", {
  d <- data.frame(a = 1, b = 0)
  rules <- validator(a < b)
  it("ref gives an error", {
    expect_error(locate_errors(d, rules, ref = d), "`ref` is not supported")
    expect_error(replace_errors(d, rules, ref = d), "`ref` is not supported")
  })
  it("suggestion gives an error", {
    expect_error(replace_errors(d, rules, value = "suggestion"), "\"suggestion\" is not supported")
    le <- locate_errors(d, rules)
    expect_error(replace_errors(d, le, value = "suggestion"), "\"suggestion\" is not supported")
  })
})

describe("add_noise", {
  it("does not change the order of solutions", {
    set.seed(1)
    flipped <- replicate(1000, {
      w <- add_noise(c(a = 2, b = 3, c = 4.9))
      w[["c"]] > w[["a"]] + w[["b"]]
    })
    expect_false(any(flipped))
  })
  it("handles weights that are zero, infinite or missing", {
    expect_true(all(add_noise(c(0, 1, 1)) > c(0, 1, 1)))
    expect_equal(add_noise(c(Inf, Inf)), c(Inf, Inf))
    expect_equal(add_noise(c(Inf, NA)), c(Inf, NA))
    expect_true(all(add_noise(c(0, 0)) > 0))
  })
})

describe("time limit", {
  it("is not extended by a retry", {
    expect_equal(remaining_time(60, elapsed = 60), 0)
    expect_equal(remaining_time(60, elapsed = 59.5), 0)
    expect_equal(remaining_time(60, elapsed = 10.2), 49)
    expect_equal(remaining_time(Inf, elapsed = 1000), Inf)
  })
  it("must be valid", {
    expect_error(locate_errors(data.frame(x = 0), validator(x > 1), timeout = -1), "`timeout`")
    expect_error(locate_errors(data.frame(x = 0), validator(x > 1), timeout = NA), "`timeout`")
  })
  it("has a duration in seconds", {
    expect_equal(seconds_since(Sys.time() - 90), 90, tolerance = 0.05)
  })
})

describe("infeasible records", {
  it("are not reported as solved when all variables are fixed", {
    rules <- validator(!(A %in% c("a", "b")))
    expect_warning(
      le <- locate_errors(data.frame(A = "a"), rules, weight = c(A = Inf)),
      "unsuccessful"
    )
    expect_false(le$._solution)
  })
})

describe("names and printing", {
  it("accepts a variable name that contains '_delta_'", {
    d <- data.frame(my_delta_x = 0, y = 1)
    le <- locate_errors(d, validator(my_delta_x > 1, y > 0))
    expect_equal(le$errors[1, ], c(my_delta_x = TRUE, y = FALSE))
  })
  it("writes coefficients correctly", {
    mr <- to_miprules(validator(x < 1.1 * y))[[1]]
    expect_equal(as.character(mr), "x - 1.1*y < 0")
  })
  it("keeps row names in as.data.frame", {
    le <- locate_errors(data.frame(x = c(0, 2)), validator(x > 1))
    expect_equal(rownames(as.data.frame(le, row.names = c("r1", "r2"))), c("r1", "r2"))
  })
})

describe("expand_weights", {
  it("keeps NA as 'do not change'", {
    W <- expand_weights(data.frame(a = 1, b = 1, c = 1), c(a = NA, b = 2))
    expect_equal(W[1, ], c(a = NA, b = 2, c = 1))
  })
})

describe("reproducibility", {
  d <- data.frame(a = rep(1, 20), b = 1, total = 1)
  rules <- validator(a + b == total)
  errors <- function(...){
    set.seed(1)
    suppressMessages(locate_errors(d, rules, ...)$errors)
  }
  it("gives the same result for forked workers", {
    skip_on_os("windows")
    expect_identical(errors(cl = 2), errors())
  })
  it("gives the same result on a cluster", {
    skip_on_cran()
    is_installed <- file.exists(system.file("Meta", "package.rds", package = "errorlocate"))
    skip_if_not(is_installed, "workers load the installed version")
    expect_identical(errors(Ncpus = 2), errors())
  })
})

describe("rules that can not be evaluated on a whole column", {
  it("vectorizes || and &&", {
    expect_equal(vectorize_logic(quote(if (x > 0 || y > 0) (a && b))), quote(if (x > 0 | y > 0) (a & b)))
  })
  it("checks all records when a rule gives an error", {
    d <- data.frame(x = c(0, 2, 3))
    rules <- validator(x > 1, x > stop("no value"))
    expect_equal(find_invalid(d, rules), 1:3)
  })
  it("does not change the rules", {
    rules <- validator(x > 0 || y > 0)
    find_invalid(data.frame(x = 1:2, y = 1:2), rules)
    expect_equal(rules$rules[[1]]@expr, quote(x > 0 || y > 0))
  })
})

describe("weight of a record", {
  it("includes missing values of invalid records", {
    d <- data.frame(x = c(0, 0, 2), y = c(1, NA, 1))
    le <- locate_errors(d, validator(x > 1, y > 0), weight = c(x = 2, y = 3))
    expect_equal(le$weight, c(2, 5, 0))
  })
})

describe("tolerances of lpSolve", {
  it("does not report too many errors as optimal", {
    skip_on_cran() # repeats the same record many times
    # with `epspivot = 1e-15` 3 errors were found for some seeds, depending on the noise
    rules <- validator(
      turnover1 == wages1 + materials1 + profit1,
      wages1 >= 0,
      materials1 >= 0,
      wages1 <= 0.7 * turnover1,
      if (materials1 > 0) turnover1 >= 10,
      turnover2 == wages2 + materials2 + profit2,
      wages2 >= 0,
      materials2 >= 0,
      wages2 <= 0.7 * turnover2,
      if (materials2 > 0) turnover2 >= 10,
      total == turnover1 + turnover2,
      size %in% c("small", "large"),
      if (size == "small") total <= 600
    )
    d <- data.frame(
      wages1 = 11, materials1 = 66, profit1 = 48, turnover1 = 125,
      wages2 = 37, materials2 = 72, profit2 = 78, turnover2 = -181,
      total = -309, size = "small"
    )
    weight <- vapply(1:20, function(seed){
      set.seed(seed)
      locate_errors(d, rules)$weight
    }, 1)
    expect_equal(weight, rep(2, 20)) # `turnover2` and `total`
  })
})

describe("rules with log2", {
  it("uses the inverse of log2", {
    withr::local_options(errorlocate.allow_log = TRUE)
    rules <- validator(y == log2(x), x >= 1)
    mip <- inspect_mip(data.frame(x = 8, y = 0), rules, weight = c(x = Inf, y = 1))
    # the approximation is exact in its points
    points <- log_constraint_rules("x", "x._log2", "log2", n = 5, r = c(1, 16))
    expect_equal(unname(points[[2]]$a[-1]), c(1, 2, 4, 8, 16))
    expect_equal(mip$execute()$values[["y"]], 3, tolerance = 0.05)
  })
  it("finds an error", {
    withr::local_options(errorlocate.allow_log = TRUE)
    d <- data.frame(x = c(2, 9, 50))
    expect_equal(locate_errors(d, validator(log2(x) <= 3))$errors[, "x"], c(FALSE, TRUE, TRUE))
  })
})

describe("rules that are not supported", {
  it("gives a clear error when no rule can be used", {
    d <- data.frame(x = 1)
    message <- "no rules that can be used"
    expect_error(suppressWarnings(locate_errors(d, validator(x^2 > 3))), message)
    expect_error(suppressWarnings(inspect_mip(d, validator(x^2 > 3))), message)
  })
  it("still uses the other rules", {
    d <- data.frame(x = 1)
    expect_warning(le <- locate_errors(d, validator(x^2 > 3, x > 2)), "Ignoring non linear rules")
    expect_true(le$errors[1, "x"])
  })
})
