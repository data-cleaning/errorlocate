d <- data.frame(profit = 755, cost = 125, turnover = 200)
rules <- validator(profit + cost == turnover, cost >= 0.6 * turnover, turnover >= 0)

# a solver that returns a fixed result
fake_solver <- function(status, values = NULL){
  registerS3method("solve_mip", "solver_fake", function(solver, problem, timeout){
    solver$options$calls$timeout <- c(solver$options$calls$timeout, timeout)
    mip_result(problem, solver$options$status, 0L, solver$options$values)
  }, envir = asNamespace("errorlocate"))
  calls <- new.env()
  new_solver("fake", list(), list(status = status, values = values, calls = calls))
}

describe("solver objects", {
  it("can be a name or an object", {
    expect_s3_class(as_solver("lpsolve"), "solver_lpsolve")
    s <- solver_lpsolve(presolve = "none")
    expect_identical(as_solver(s), s)
    expect_error(as_solver("cplex"), "`solver` should be")
    expect_error(locate_errors(d, rules, solver = 1), "`solver` should be")
  })
  it("overwrites default options", {
    s <- solver_lpsolve(presolve = "none", epsint = 1e-9)
    expect_equal(s$options$presolve, "none")
    expect_equal(s$options$epsint, 1e-9)
    expect_equal(s$options$epsd, 1e-12)
  })
  it("checks options", {
    expect_error(solver_lpsolve("none"), "must be named")
    expect_error(solver_lpsolve(timeout = 3), "argument `timeout`")
  })
  it("prints", {
    expect_output(print(solver_lpsolve()), "errorlocate solver: lpsolve")
  })
  it("still accepts lpSolve options, with a warning", {
    expect_warning(le <- locate_errors(d, rules, presolve = "none"), "deprecated")
    expect_equal(le$errors[1, ], c(profit = TRUE, cost = FALSE, turnover = FALSE))
  })
})

describe("outcome", {
  it("is given for each record", {
    d <- data.frame(x = c(2, 0))
    expect_equal(locate_errors(d, validator(x > 1))$outcome, c("valid", "optimal"))
    expect_warning(le <- locate_errors(d, validator(x > 1, x < 0)))
    expect_equal(le$outcome, c("infeasible", "infeasible"))
  })
  it("can be a solution that is not proven to be the best", {
    m <- inspect_mip(d, rules)
    le <- locate_errors(d, rules, solver = fake_solver("feasible", m$execute()$values))
    expect_equal(le$outcome, "feasible")
    expect_equal(le$errors[1, ], c(profit = TRUE, cost = FALSE, turnover = FALSE))
    expect_output(print(le), "there may be a better solution")
  })
  it("does not try again after a timeout", {
    s <- fake_solver("timeout")
    expect_warning(le <- locate_errors(d, rules, solver = s, timeout = 7))
    expect_equal(le$outcome, "timeout")
    expect_equal(s$options$calls$timeout, 7)
  })
  it("is an error when the solution violates the rules", {
    values <- inspect_mip(d, rules)$execute()$values
    values["cost"] <- values["cost"] + 10
    values[".delta_cost"] <- 1e-6
    expect_warning(le <- locate_errors(d, rules, solver = fake_solver("optimal", values)))
    expect_equal(le$outcome, "error")
    expect_false(le$._solution)
  })
})

describe("is_valid_solution", {
  p <- inspect_mip(d, rules)$problem()
  values <- inspect_mip(d, rules)$execute()$values
  it("accepts the inaccuracy of a solver", {
    expect_true(is_valid_solution(p, values))
    expect_true(is_valid_solution(p, values + c(0, 0, 1e-5, 0, 0, 0)))
  })
  it("rejects a violated constraint", {
    expect_false(is_valid_solution(p, values + c(0, 0, 0.01, 0, 0, 0)))
  })
  it("does not reject correct solutions of lpSolve", {
    d <- data.frame(x = rep(1, 200), y = 1, z = 1)
    set.seed(9)
    expect_silent(le <- locate_errors(d, validator(x + y == z, x < 1)))
    expect_true(all(le$outcome == "optimal"))
  })
})

describe("mip_problem", {
  it("groups categories and log points", {
    expect_equal(sos_groups(c("A:a", "A:b:c", "x", "B:a"), "^(.+?):.+$"), list(A = 1:2, B = 4L))
    expect_equal(
      sos_groups(c("x._x001", "x._x002", "x", "x._log"), "^(.+\\._x)\\d+$"),
      list("x._x" = 1:2)
    )
  })
  it("rewrites strict inequalities", {
    p <- mip_problem(to_miprules(validator(x < 3, y <= 4)))
    expect_equal(p$operator, c("<=", "<="))
    expect_equal(p$rhs, c(3 - STRICT_EPS, 4))
  })
})

describe("solver_highs", {
  skip_if_not_installed("highs")

  it("finds errors when values are large", {
    # with the default tolerance of HiGHS these errors are missed
    d <- data.frame(profit = 80009, cost = 120000, turnover = 200000)
    le <- locate_errors(d, rules, weight = c(profit = 1, cost = 2, turnover = 2), solver = "highs")
    expect_equal(le$errors[1, ], c(profit = TRUE, cost = FALSE, turnover = FALSE))
    expect_equal(le$outcome, "optimal")
  })
  it("reports a solution within the gap as feasible", {
    d <- data.frame(x = 0, y = 0)
    le <- locate_errors(d, validator(x + y > 1), solver = solver_highs(mip_rel_gap = 1))
    expect_true(le$outcome %in% c("optimal", "feasible"))
    expect_equal(sum(le$errors), 1)
  })
  it("corrects wrong solutions with a tolerance that is too large", {
    d <- data.frame(profit = 80009, cost = 120000, turnover = 200000)
    s <- solver_highs(mip_feasibility_tolerance = 1e-6, primal_feasibility_tolerance = 1e-6)
    le <- locate_errors(d, rules, solver = s)
    expect_equal(sum(le$errors), 1)
    expect_equal(le$outcome, "optimal")
  })
  it("finds the best solution when it differs little from others", {
    # without scaling HiGHS reports a more expensive solution as optimal for these records
    rules <- validator(
      profit + cost == turnover,
      cost >= 0.6 * turnover,
      turnover >= 0,
      if (cost > 0) staff >= 1
    )
    d <- data.frame(
      profit   = c(36489, 88890, 71337, 12034),
      cost     = c(95583, 320649, 256506, 60388),
      turnover = c(132069, 409536, 327833, 72419),
      staff    = 0
    )
    weight <- 1 + rbind(
      c(0.10674, 0.02326, 0.02883, 0.11001),
      c(0.22481, 0.01143, 0.02240, 0.11022),
      c(0.04571, 0.11215, 0.06429, 0.14853),
      c(0.20293, 0.03539, 0.00742, 0.05621)
    )
    lpsolve <- locate_errors(d, rules, weight = weight)
    highs <- locate_errors(d, rules, weight = weight, solver = "highs")
    expect_equal(highs$errors, lpsolve$errors)
    expect_equal(highs$weight, c(2.13327, 2.12165, 2.19424, 2.06363), tolerance = 1e-6)
  })
  it("reports infeasible records", {
    expect_warning(le <- locate_errors(data.frame(x = 0), validator(x > 1, x < -1), solver = "highs"))
    expect_equal(le$outcome, "infeasible")
    expect_true(miprules(validator(x > 1, x < 1), solver = "highs")$is_infeasible())
    expect_false(miprules(validator(x > 1), solver = "highs")$is_infeasible())
  })
  it("does not accept lpSolve options", {
    expect_error(locate_errors(d, rules, solver = "highs", presolve = "rows"), "Unknown arguments")
  })
  it("works with replace_errors", {
    res <- replace_errors(d, rules, solver = "highs", weight = c(1, 2, 2))
    expect_true(is.na(res$profit))
  })
  it("writes the problem", {
    f <- tempfile(fileext = ".mps")
    inspect_mip(d, rules, solver = "highs")$write_lp(f, type = "mps")
    expect_gt(file.size(f), 0)
  })
  it("gives the same result as lpSolve for log rules", {
    withr::local_options(errorlocate.allow_log = TRUE)
    d <- expand.grid(x = c(0.5, 2, 5, 20, 90), y = c(0.1, 1, 2, 4))
    rules <- validator(log(x) >= y, x <= 50)
    errors <- function(solver){
      set.seed(1)
      locate_errors(d, rules, weight = c(x = 1, y = 2), solver = solver)$errors
    }
    expect_equal(errors("highs"), errors("lpsolve"))
    set.seed(1)
    p <- inspect_mip(data.frame(x = 20, y = 4), rules, solver = "highs")
    points <- p$execute()$values
    points <- points[grepl("._x", names(points), fixed = TRUE)]
    used <- which(points > 1e-9)
    expect_true(length(used) <= 2 && all(diff(used) == 1))
  })
})
