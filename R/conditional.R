is_condition_ <- function(expr, or=TRUE, top=TRUE, ...){
  op <- op_to_s(expr)
  l <- left(expr)
  r <- right(expr)

  if (op == 'if' && !top){
    return(FALSE)
  }

  if (is_lin_(expr) || is_cat_(expr)){
    return(!top) # this prohibits that a pure categorical or linear rule is detected as conditional
  }

  switch (op,
    'if'  = is_condition_(l, !or, FALSE) && is_condition_(r, or, FALSE),
    "|"   = is_condition_(l, or, FALSE) && is_condition_(r, or, FALSE),
    "||"  = is_condition_(l, or, FALSE) && is_condition_(r, or, FALSE),
    "&"   = is_condition_(l, or, FALSE) && is_condition_(r, or, FALSE),
    "&&"  = is_condition_(l, or, FALSE) && is_condition_(r, or, FALSE),
    "!"   = is_condition_(l, !or, FALSE),
    "("   = is_condition_(l, or, FALSE),
    FALSE
  )
}

#' Which rules are conditional?
#'
#' `is_conditional()` checks for each rule if it is a combination of conditions, of which at least
#' one is about numbers.
#'
#' Examples are `if (income > 0) age >= 16` and `if (job == "manager") income >= 1000`. A rule with
#' "or" is also conditional: `income == 0 | age >= 16`.
#'
#' A rule with only categories, e.g. `if (pregnant == TRUE) sex == "female"`, is not called
#' conditional but categorical: see [is_categorical()].
#'
#' @inheritSection is_linear Which rules can errorlocate use?
#' @param rules rules made with [validate::validator()], or an `expression`.
#' @param ... not used
#' @return `logical` with a value for each rule: `TRUE` if the rule is conditional.
#' @example examples/conditional.R
#' @family rule type
#' @export
is_conditional <- function(rules, ...){
  if (is.expression(rules)){
    return(sapply(rules, is_condition_))
  }
  stopifnot(inherits(rules, "validator"))
  sapply(rules$rules, function(rule){
    is_condition_(rule@expr)
  })
}
