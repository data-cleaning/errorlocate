# Soft constraints -------------------------------------------------------------
#
# The value of each variable in a record is added as a soft constraint: it may be violated, but
# that sets the binary variable `.delta_<variable>` to 1, which adds the weight of the variable
# to the objective. The variables with `.delta_ == 1` are the located errors.

# Largest absolute value that is supported, and the big M used to switch off a linear constraint.
# If M is too small, valid solutions are excluded: a value can not change more than M.
# If it is too large the solver sees a tiny (rounded) `.delta_` as zero, so M is a compromise.
MAX_VALUE <- 1e7

# convert statements of A == '1' into A + .delta_A == '1'
# convert statements of a:a - b:b <= 0 into a:a - b:b - delta <= 0
soft_cat_rule <- function(x, prefix=".delta_", name = x$rule,  ...){
  stopifnot(inherits(x, "mip_rule"))
  nm <- paste0(prefix, name, collapse = "")
  neg <- min(sum(x$a[x$a < 0]), -1L)
  delta <- ifelse(x$op == "==", 1L, neg)
  delta <- setNames(delta, nm)
  x$a <- c(x$a, delta)
  x$type <- c(x$type, setNames("binary", nm))
  x
}

# a*x <= b   ->   a*x - M*delta <= b, so with delta == 1 the constraint has no effect.
# Assumes that the rule has been normalized with `rewrite_mip_rule()`.
soft_lin_rule <- function(
  x, prefix=".delta_", name = x$rule, ...,
  M = MAX_VALUE
){
  stopifnot(inherits(x, "mip_rule"))
  nm <- paste0(prefix, name)
  x$a <- c(x$a, setNames(-M, nm))
  x$type <- c(x$type, setNames("binary", nm))
  x
}

#' Translate the values of a record into mip rules
#'
#' For each variable, e.g. `x` with value 10, this creates the rule "`x` is 10, unless `.delta_x` is
#' 1". The solver sets `.delta_x` to 1 if the value has to change. A variable with an infinite
#' weight gets the rule `x == 10`.
#'
#' @param values named `list` with the values.
#' @param weights named `numeric` with the weights, default 1 for each value.
#' @param delta_names alternative names for the `.delta_` variables, used for logarithms.
#' @param ... not used
#' @return `list` of [mip_rule()] objects.
#' @keywords internal
expect_values <- function(values, weights, delta_names = NULL, ...){
  if (missing(weights)){
    weights <- rep(1, length(values))
    names(weights) <- names(values)
  }

  if (is.null(delta_names)){
    delta_names <- names(values)
    names(delta_names) <- delta_names
  }

  stopifnot(
    length(values) == length(weights),
    all(names(values) %in% names(weights))
  )
  is_numeric <- vapply(values, is.numeric, TRUE)
  lin_values <- values[is_numeric]

  # a missing value has no constraint. Large values make the problem unstable, so these are
  # treated as missing
  is_usable <- vapply(lin_values, function(v) !is.na(v) && abs(v) < MAX_VALUE, TRUE)
  lin_values <- lin_values[is_usable]

  lin_rules1 <- lapply(names(lin_values), function(n){
    a <- setNames(1, n)
    b <- lin_values[[n]]
    w <- weights[n]
    if (is.finite(w)){
      n_ub <- paste0(n, "_ub")
      soft_lin_rule(
        mip_rule(a, op="<=", b =  b, rule = n_ub, weight = w),
        name = delta_names[n]
      )
    } else {
      mip_rule(a, op = "==", b = b, rule = n, weight = Inf)
    }
  })

  lin_rules2 <- lapply(names(lin_values), function(n){
    a <- setNames(1, n)
    b <- lin_values[[n]]
    w <- weights[n]
    if (is.finite(w)){
      n_lb <- paste0(n, "_lb")
      soft_lin_rule(
        mip_rule(-a, op = "<=", b = -b, rule = n_lb, weight = w),
        name = delta_names[n]
      )
    } else {
      NULL
    }
  })
  # to filter out the non finite weights....
  lin_rules2 <- lin_rules2[!vapply(lin_rules2, is.null, TRUE)]

  cat_values <- values[!is_numeric]
  cat_rules <- lapply(names(cat_values), function(n){
    value <- cat_values[[n]]
    a <- setNames(1, paste0(n, INFIX_CAT_NAME, value))
    b <- 1

    if (is.logical(value)){
      # rewrite (only need one column)
      names(a) <- n
      if (!isTRUE(value)){
        a <- -a
        b <- 0
      }
      # if NA, just skip this constraint, should this also hold for categories?
      if (is.na(value)){
        a[] <- 0 # effectively set delta to 1
        b <- 1
      }
    }
    w <- weights[n]
    mr <-
      mip_rule(
        a, op = "==", b = b,
        rule = n,
        weight = weights[n],
        type=sapply(a, function(x) "binary")
      )
    if (is.finite(w)){
      mr <- soft_cat_rule(mr)
    }
    mr
  })

  c(lin_rules1, lin_rules2, cat_rules)
}
