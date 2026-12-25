# Reference implementation of Fellegi-Holt, without a mip solver: try every
# combination of variables and every candidate value, and let R evaluate the rules.
# Slow, but independent of the translation into a mixed integer problem.

# `if`, `||` and `&&` made vectorized, so rules can be evaluated on a whole grid
VECTORIZED <- list( `if` = function(cond, cons) !cond | cons
                  , `||` = `|`
                  , `&&` = `&`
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
  list( min_weight = min(changed %*% weight[names(grid)])
      , changed    = changed
      )
}

expect_optimal <- function(rules, data, weight, domain){
  v <- validate::validator(.data = data.frame(rule = rules, name = paste0("V", seq_along(rules))))
  le <- locate_errors(data, v, weight = weight[names(domain)])
  for (r in seq_len(nrow(data))){
    ref <- reference_weight(rules, data[r, , drop = FALSE], weight, domain)
    errors <- le$errors[r, names(domain)]
    label <- paste0( paste(rules, collapse = "; "), " with "
                   , paste(names(domain), unlist(data[r, names(domain)]), sep = "=", collapse = ", ")
                   )
    # is there a valid record that only differs in the located fields?
    repairable <- any(rowSums(ref$changed[, !errors, drop = FALSE]) == 0)
    expect_true(repairable, label = paste("repairable:", label))
    expect_equal(sum(weight[names(domain)][errors]), ref$min_weight, label = label)
  }
}
