INFIX_CAT_NAME <- ":"

# determine if a rule is categorical
is_cat_ <- function(expr, or=TRUE, ...){
  # this allows for logicals such as "if (A) B"
  if (is.symbol(expr)){
    return(TRUE)
  }

  if(is.atomic(expr) || is.null(expr)){
    return(is.logical(expr))
  }

  op = op_to_s(expr)

  l <- left(expr)
  r <- right(expr)

  switch (op,
    "%in%" = TRUE,  # allow all literals (should check for character and logical)
    "%vin%" = TRUE, # Added to comply with validate >= 0.2.2
    "var_group" = TRUE, # added for var_group expansion
    "("    = is_cat_(l, or),
    "!"    = is_cat_(l, !or),
    "=="   = is.character(r) || is.logical(r),
    "!="   = is.character(r) || is.logical(r),
    "if"   = is_cat_(l, !or) && is_cat_(r, or),
    "|"    = or && is_cat_(l, or) && is_cat_(r, or),
    "||"   = or && is_cat_(l, or) && is_cat_(r, or),
    "&"    = !or && is_cat_(l, or) && is_cat_(r, or),
    "&&"   = !or && is_cat_(l, or) && is_cat_(r, or),
    FALSE
  )
}

# cat var info, utility function for collecting info with get_catvar
cvi <- function(var, value, not){
  list(list(
    var = deparse(var),
    value = eval(value), # we might want to evaluate in higher frame!
    not = not)) # this indicates if "var %in% value" or "!(var %in% value)"
}

# collect variable information within a rule, assumes that is_cat_ has been used
# to check whether it is categorical
get_catvar <- function(expr, not = FALSE){
  if (is.symbol(expr)){
    return(cvi(expr, TRUE, not))
  }

  op = op_to_s(expr)
  l <- left(expr)
  r <- right(expr)

  switch ( op,
          "%in%" = cvi(l, r, not),
          "%vin%" = cvi(l,r,not),
          "=="   = cvi(l, r, not),
          "!="   = cvi(l, r, !not),
          "if"   = c( get_catvar(l, !not), get_catvar(r, not)),
          "("    = get_catvar(l, not),
          "!"    = get_catvar(l, !not),
          "|"    = c( get_catvar(l, not), get_catvar(r, not)),
          "||"   = c( get_catvar(l, not), get_catvar(r, not)),
          "&"    = c( get_catvar(l, not), get_catvar(r, not)),
          "&&"   = c( get_catvar(l, not), get_catvar(r, not)),
          NULL
  )
}

# generate binary variable names from vars and their values.
bin_var_name <- function(x, infix=INFIX_CAT_NAME){
  if (is.logical(x$value)){
    x$var
  } else {
    if (is.numeric(x$value)){
      warning("'", x$var, "' seems a categorical variable, please recode it as a factor in the data.
Only use character or logical values in %in% rules to prevent this warning.",
              call. = FALSE)

    }
    paste0(x$var, infix, x$value)
  }
}

#' Which rules are categorical?
#'
#' `is_categorical()` checks for each rule if it is purely about categories or `TRUE`/`FALSE`
#' values, and not about numbers.
#'
#' Examples are `sex %in% c("male", "female")` and `if (pregnant == TRUE) sex == "female"`. The last
#' one contains an `if`, but it is categorical because all its parts are categorical.
#'
#' Store categories in your data as `character` or `factor`. Categories that are stored as numbers,
#' e.g. 1 and 2, give an error in [locate_errors()].
#'
#' @inheritSection is_linear Which rules can errorlocate use?
#' @param x rules made with [validate::validator()], or an `expression`.
#' @param ... not used
#' @return `logical` with a value for each rule: `TRUE` if the rule is categorical.
#' @example examples/categorical.R
#' @family rule type
#' @export
is_categorical <- function(x, ...){

  if (is.expression(x)){
    return(sapply(x, is_cat_))
  }

  stopifnot(inherits(x, "validator"))
  sapply(x$rules, function(rule){
    is_cat_(rule@expr)
  })
}

#' Coefficients of categorical rules
#'
#' Creates a matrix with a row for each categorical rule and a column for each category
#' `<variable>:<category>`.
#'
#' @param x validator object
#' @param ... not used
#' @return `list` with the matrix `A`, the `operator` and the right hand side `b` of each rule.
#' @keywords internal
cat_coefficients <- function(x, ...){
  stopifnot(inherits(x, "expressionset"))
  mr <- cat_as_mip_rules(x, ...)
  get_mr_matrix(mr)
}

#' Translate categorical rules into mip rules
#'
#' Rules that are not categorical are skipped.
#'
#' @param x validator object
#' @param ... not used
#' @return `list` of [mip_rule()] objects.
#' @keywords internal
cat_as_mip_rules <- function(x, ...){
  cat_rules <- x[is_categorical(x)]
  lapply(cat_rules$rules, function(rule){
    cat_mip_rule_(rule@expr, name=rule@name)
  })
}

# Translate a clause with only categorical/logical atoms into one mip rule.
#
# Each category is a binary variable `<var>:<category>`, a logical is a binary `<var>`.
# At least one atom must be true. With P the variables in positive atoms and N those in negated
# atoms:
#
#     sum(P) + sum(1 - N) >= 1    ->    sum(P) - sum(N) >= 1 - (number of negated atoms)
#
# This is stored in its normalized form, i.e. multiplied by -1 and with "<=".
cat_mip_rule_ <- function(e, name, ...){
  rule_l <- get_catvar(e)

  # `A == FALSE` is a negated atom, `!(A == FALSE)` is a positive one
  is_negated <- vapply(rule_l, function(x) xor(x$not, all(x$value == FALSE)), TRUE)

  a <- unlist(Map(function(x, negated){
    vars <- bin_var_name(x)
    setNames(rep(if (negated) -1 else 1, length(vars)), vars)
  }, rule_l, is_negated))

  # a variable can be used in several atoms
  a <- vapply(split(a, factor(names(a), levels = unique(names(a)))), sum, 1)
  b <- 1 - sum(is_negated)
  type <- setNames(rep("binary", length(a)), names(a))

  if (length(rule_l) > 1){
    return(mip_rule(-a, op = "<=", b = -b, rule = name, type = type))
  }

  # With one atom the constraint is exact: precisely one of the categories is set (b = 1) or
  # none of them (b = 0). The exception is a logical `A %in% c(TRUE, FALSE)`: always valid.
  is_exact <- length(a) > 1 || op_to_s(e) == "==" || is.character(rule_l[[1]]$value)
  mip_rule(a, op = if (is_exact) "==" else "<=", b = b, rule = name, type = type)
}
