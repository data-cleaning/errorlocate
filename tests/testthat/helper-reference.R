# Reference implementation of Fellegi-Holt, without a mip solver: try every
# combination of variables and every candidate value, and let R evaluate the rules.
# Slow, but independent of the translation into a mixed integer problem.

# `if`, `||` and `&&` made vectorized, so rules can be evaluated on a whole grid
VECTORIZED <- list(
  `if` = function(cond, cons) !cond | cons,
  `||` = `|`,
  `&&` = `&`
)

satisfies <- function(exprs, d){
  ok <- vapply(exprs, function(e){
    rep_len(as.logical(eval(e, c(as.list(d), VECTORIZED))), nrow(d))
  }, logical(nrow(d)))
  rowSums(!matrix(ok, nrow = nrow(d))) == 0
}

# rules : character vector with rules
# domain: named list with candidate values per variable. It must contain a value for
#         each situation the rules distinguish.
reference_weight <- function(rules, record, weight, domain){
  exprs <- lapply(rules, function(r) parse(text = r)[[1]])
  grid <- expand.grid(domain, stringsAsFactors = FALSE)
  grid <- grid[satisfies(exprs, grid), , drop = FALSE]

  changed <- mapply(function(col, value) col != value, grid, record[names(grid)])
  changed <- matrix(changed, nrow = nrow(grid))
  list(
    min_weight = min(changed %*% weight[names(grid)]),
    changed    = changed
  )
}

expect_optimal <- function(rules, data, weight, domain, solver = "lpsolve"){
  v <- validate::validator(.data = data.frame(rule = rules, name = paste0("V", seq_along(rules))))
  le <- locate_errors(data, v, weight = weight[names(domain)], solver = solver)
  for (r in seq_len(nrow(data))){
    ref <- reference_weight(rules, data[r, , drop = FALSE], weight, domain)
    errors <- le$errors[r, names(domain)]
    label <- paste0(
      paste(rules, collapse = "; "), " with ",
      paste(names(domain), unlist(data[r, names(domain)]), sep = "=", collapse = ", ")
    )
    # is there a valid record that only differs in the located fields?
    repairable <- any(rowSums(ref$changed[, !errors, drop = FALSE]) == 0)
    expect_true(repairable, label = paste("repairable:", label))
    expect_equal(sum(weight[names(domain)][errors]), ref$min_weight, label = label)
  }
}

# The comparisons with the reference, for a solver
describe_optimal <- function(solver){
  describe(paste("locate_errors is optimal with", solver), {
    domain <- list(
      x = c(-1, 1, 4), y = c(-1, 1), z = c(-1, 1),
      L = c(TRUE, FALSE), A = c("a", "b", "c")
    )
    records <- expand.grid(domain, stringsAsFactors = FALSE)
    weight <- c(x = 3, y = 2, z = 4, L = 5, A = 6)

    check <- function(rule){
      vars <- all.vars(parse(text = rule))
      d <- unique(records[vars])
      expect_optimal(rule, d, weight, domain[vars], solver = solver)
    }

    it("for conjunctions", {
      check("x > 0 & y > 0 & z > 0")
      check("if (x > 0) y > 0 & z > 0 & x < 3")
      check("if (x > 0 & y > 0) z > 0 & x < 3")
      check("(x > 0 | y > 0) & z > 0")
      check("L == TRUE & x > 0")
    })

    it("for disjunctions", {
      check("x > 0 | y > 0 | z > 0")
      check("x > 0 || y > 0 || z > 0")
      check("if (x > 0) y > 0 | z > 0")
      check("A == 'a' | A == 'b'")
    })

    it("for a disjunction in the condition", {
      check("if (x > 0 | y > 0) z > 0")
      check("if (x > 0 | y > 0) z > 0 & x < 3")
      check("if (x > 0 || y > 0 || z > 0) L == TRUE")
      check("if ((x > 0 | y > 0) & z > 0) L == TRUE")
      check("if (A == 'a' | A == 'b') x > 0")
      check("if (A == 'a' | L == TRUE) x > 0")
    })

    it("for a conjunction within a disjunction", {
      check("(x > 0 & y > 0) | z > 0")
      check("z > 0 | (x > 0 & y > 0)")
      check("(x > 0 & y > 0) | (z > 0 & x < 0)")
      check("if (x > 0) (y > 0 & z > 0) | L == TRUE")
    })

    it("for negations", {
      check("!(x > 0)")
      check("!(x > 0 & y > 0)")
      check("!(x > 0 | y > 0)")
      check("if (!(x > 0)) y > 0")
      check("!(A == 'a')")
      check("!(A %in% c('a', 'b'))")
      check("!(A %in% c('a', 'b')) | !(A %in% c('b', 'c'))")
    })

    it("for equalities in a condition", {
      check("if (x == 1) y == 1")
      check("if (x == 1 & y == 1) z == 1")
      check("if (x > 0) y == 1")
      check("if (A == 'a' & L == TRUE) x > 0 & y > 0")
      check("if (A %in% c('a', 'b')) L == TRUE")
      check("if (L == TRUE) A != 'a' & x > 0 & y > 0")
    })

    it("for in_range", {
      check("in_range(x, 0, 2)")
      check("if (L == TRUE) in_range(x, 0, 2)")
      check("if (in_range(x, 0, 2)) y > 0")
    })

    it("for combined linear and conditional rules", {
      domain <- list(x = 0:8, y = 0:8, z = 0:8)
      rules <- c("x + y == z", "x >= 0", "y >= 0", "if (x > 0) y >= 2", "z <= 8")
      set.seed(1)
      d <- unique(as.data.frame(lapply(domain, sample, size = 30, replace = TRUE)))
      expect_optimal(rules, d, c(x = 3, y = 2, z = 4), domain, solver)
      expect_optimal(rules, d, c(x = 1, y = 1, z = 1), domain, solver)
    })
  })
}
