LOGS <- c("log", "log1p", "log10", "log2")
# code is mainly copied from validate, but needed for linear sub expressions in
# conditional statements.

#' Which rules are linear?
#'
#' `is_linear()` checks for each rule if it is linear: a sum of variables, each multiplied by a
#' number, that is compared with another sum or number.
#'
#' Examples of linear rules are `age >= 0`, `profit + cost == turnover` and
#' `cost >= 0.6 * turnover`. Not linear are for example `x * y > 1` and `x^2 > 1`.
#'
#' @section Which rules can errorlocate use?:
#'
#' [locate_errors()] can use three types of rules:
#'
#' - **linear** rules are about numbers, e.g. `profit + cost == turnover`. See [is_linear()].
#' - **categorical** rules are about categories or `TRUE`/`FALSE`, e.g.
#'   `if (pregnant == TRUE) sex == "female"`. See [is_categorical()].
#' - **conditional** rules combine the other types with `if`, "or" (`|`) or "and" (`&`), e.g.
#'   `if (income > 0) age >= 16`. See [is_conditional()].
#'
#' At least one rule of these types is needed. Other rules are ignored with a warning. Errors that
#' only break such a rule are not found. Examples are rules with `!=` for numbers, products of
#' variables, and functions of a variable such as `mean(x)`, `abs(x)` or `nchar(x)`.
#'
#' Some of these can be rewritten. A ratio such as `cost / turnover >= 0.6` is rewritten for you
#' into `cost >= 0.6 * turnover`, which assumes that `turnover` is positive.
#'
#' Logarithms (`log`, `log2`, `log10` and `log1p`) of a variable are experimental: they are used
#' after `options(errorlocate.allow_log = TRUE)`, and are approximated.
#'
#' @param x rules made with [validate::validator()], or an `expression`.
#' @param ... not used
#' @return `logical` with a value for each rule: `TRUE` if the rule is linear.
#' @example examples/linear.R
#' @family rule type
#' @export
is_linear <- function(x, ...){
  if (is.expression(x)){
    return(sapply(x, is_lin_))
  }

  stopifnot(inherits(x, "validator"))
  sapply(x$rules, function(rule){
    is_lin_(rule@expr)
  })
}

# only the linear rules of a validator, without `STRICT_EPS`
lin_as_mip_rules <- function(x, ...){
  lin_rules <- x[is_linear(x)]

  lapply(lin_rules$rules, function(rule){
    rewrite_mip_rule(lin_mip_rule_(rule@expr, name=rule@name), eps=0)
  })
}

# check if a (sub) expression is linear
is_lin_ <- function(expr, top=TRUE, ...){
  op <- op_to_s(expr)
  l <- consume(left(expr))
  r <- consume(right(expr))

  if (top){
    if (is_num_range(expr)){
      return(TRUE)
    }
    if (!(op %in% c("==", ">", ">=", "<=", "<"))){ return(FALSE) }
    return(is_lin_(l, FALSE) && is_lin_(r, FALSE))
  }

  if (is.null(expr)){
    return(TRUE)
  }

  if (is.atomic(expr)){
    return(is.numeric(expr))
  }


  if (is.symbol(expr) || op == "var_group"){ return(TRUE) }

  if (op %in% c("+","-")){
      return( is_lin_(l, FALSE) && is_lin_(r, FALSE))
    }

  if (op == "*"){
      if (is.numeric(l) || is.numeric(left(l))){ return(is_lin_(r, FALSE)) }
      if (is.numeric(r) || is.numeric(left(r))){ return(is_lin_(l, FALSE)) }
  }
  if ( op %in% LOGS
     && isTRUE(getOption("errorlocate.allow_log"))
     ){
    if (is.numeric(l)){
      return(TRUE)
    }
    # this is a log transformed variable...
    if (is.symbol(l)){
      return(TRUE)
    }
    # TODO make this work for all linear subexpressions (takes more administration)
  }
  FALSE
}
#
# create a linear mip_rule from a linear expression.
# assumes that it is checked with is_lin_
lin_mip_rule_ <- function(e, sign = 1, name, ...){

  if (is.symbol(e)){
    return(setNames(sign, deparse(e)))
  }

  if (is.numeric(e)){
    return(c(.b=sign*e))
  }

  if (is.null(e)){  # catches unary operators +-
    return(NULL)
  }

  op <- op_to_s(e)
  l <- consume(left(e))
  r <- consume(right(e))

  if (op %in% c("==", ">", ">=", "<=", "<")){
    coef <- c(lin_mip_rule_(l, sign), lin_mip_rule_(r, -sign), .b=0) # makes sure that .b exists
    coef <- tapply(coef, names(coef), sum) # sum up coefficients
    b <- names(coef) == ".b"
    return(mip_rule(coef[!b], op, -coef[b], rule = name))
  }

  if (op == '-'){
    if (is.null(r)){ # unary "-l"
      return(lin_mip_rule_(l, -sign))
    } # else binary "l-r"
    return(c(lin_mip_rule_(l, sign), lin_mip_rule_(r, -sign)))
  }

  if (op == '+'){
    if (is.null(r)){ # unary "+l"
      return(lin_mip_rule_(l, sign))
    } # else binary "l+r"
    return(c(lin_mip_rule_(l, sign), lin_mip_rule_(r, sign)))
  }

  if (op == '*'){
    if (is.numeric(left(l))){
      l <- eval(l) # to deal with negative coefficients
    }
    if (is.numeric(l)){ return(lin_mip_rule_(r, sign*l)) }

    if (is.numeric(left(r))){
      r <- eval(r) # to deal with negative coefficients
    }
    if (is.numeric(r)){ return(lin_mip_rule_(l, sign*r)) }
  }

  if (op %in% LOGS){
    if (is.numeric(l)){
      l <- eval(e)
      return(lin_mip_rule_(l, sign))
    }
    if (is.symbol(l)){ # derive a new variable <var>._<logfn>
      n <- paste0(deparse(l), "._", op)
      return(setNames(sign, n))
    }
    stop("to be implemented")
  }
  stop("Invalid linear statement")
}

