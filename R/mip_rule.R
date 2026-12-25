#' Create one (in)equality of a mixed integer problem
#'
#' A `mip_rule` stores `a[1]*x1 + a[2]*x2 + ... <op> b`, e.g. `x - 2*y <= 3`.
#'
#' @param a `numeric` with the coefficients, its names are the variables.
#' @param op operator: `"<="`, `"=="`, `">="`, `">"` or `"<"`.
#' @param b `numeric`, the right hand side.
#' @param rule name of the rule.
#' @param type `character` with the type of each variable: `"double"` (default) or `"binary"` (0 or
#' 1).
#' @param weight weight of the rule. `Inf` (default) means that the rule must be satisfied.
#' @param ... not used
#' @return a `mip_rule` object.
#' @keywords internal
mip_rule <- function(a, op, b, rule, type, weight=Inf, ...){
  if (missing(type)){
    type <- rep("double", length(a))
    names(type) <- names(a)
  }
  structure(
    list(
      a=a, op=op, b=unname(b),
      rule   = rule,
      type   = type,
      weight = weight
    ),
    class="mip_rule"
  )
}

#' @export
as.character.mip_rule <- function(x, ...){
  a <- paste0(x$a, "*", names(x$a), collapse= " + ")
  a <- gsub("(?<=[^\\d.]|^)1\\*", "", a, perl = TRUE) # "1*" => "", but not in "1.1*"
  a <- gsub("+ -", "- ", a, fixed = TRUE)
  paste0(a, " ", x$op, " ", x$b)
}

#' @export
print.mip_rule <- function(x, ...){
  cat(x$rule, ": ", as.character(x), sep = "")
}

# normalize ">=" and ">" into "<=" and "<"
rewrite_mip_rule <- function(x, ...){
  if (x$op == '>='){
    x$a <- -x$a
    x$op <- '<='
    x$b <- -x$b
  } else if (x$op == ">"){
    x$a <- -x$a
    x$op <- '<'
    x$b <- -x$b
  }
  x
}

# get variables from a list of mip_rule objects
get_mr_vars <- function(x, ...){
  unique(unlist(lapply(x, function(r) names(r$a))))
}

# get rules names from a list of mip_rule objects
get_mr_rules <- function(x, ...){
  sapply(x, function(r){r$rule})
}

# variables of a list of mip_rule objects, in the order of the columns of the mip problem
get_mr_variables <- function(x, ...){
  variable <- sort(get_mr_vars(x, ...))
  # helper variables last, just aesthetics...
  is_helper <- grepl("^\\.delta_|\\._lin", variable)
  c(variable[!is_helper], variable[is_helper])
}

# get a coefficient matrix from a list of mip_rule objects
get_mr_matrix <- function(x, ...){
  variable <- get_mr_variables(x, ...)
  rule <- get_mr_rules(x, ...)
  n_rule <- length(rule)
  n_variable <- length(variable)

  A <- matrix(
    0,
    nrow=n_rule, ncol=n_variable,
    dimnames = list(rule=rule, variable=variable)
  )

  for (i in seq_len(n_rule)){
    a <- x[[i]]$a
    A[i, names(a)] <- a
  }
  op <- sapply(x, `[[`, 'op')
  b <- unname(sapply(x, `[[`, 'b'))

  list(A=A, operator=op, b=b)
}

# type ("double" or "binary") of each variable in a list of mip_rule objects
get_mr_type <- function(x, ...){
  type <- unlist(lapply(x, function(mr) mr$type))
  type[!duplicated(names(type))]
}
