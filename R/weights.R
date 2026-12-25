#' Derive weights from the reliability of variables
#'
#' Sometimes you know that some variables are more reliable than others, but not how much. This
#' function turns such an order into weights: a more reliable variable is only marked as an error
#' when changing all less reliable variables does not help.
#'
#' @section Levels:
#'
#' Give each variable a level. A higher level means more reliable, for example:
#'
#' - level 1: answers that are often wrong. This is the default for variables that you do not
#'   mention.
#' - level 2: variables that are more reliable.
#' - level 3: variables that are even more reliable, etcetera.
#' - `Inf`: certainly correct, never marked as an error.
#'
#' Only the order counts: levels 1, 2 and 5 give the same weights as 1, 2 and 3.
#'
#' @section Why not use the levels as weights?:
#'
#' Weights are added. With weights 1 and 2, changing three variables of level 1 (total 3) is worse
#' than changing one variable of level 2. So the reliable variable is marked as an error.
#'
#' To prevent this the weight of a level is 1 more than the total weight of all variables of lower
#' levels.
#'
#' @section Strategies:
#'
#' - `"all"` (default) adds the weights of all less reliable variables. This guarantees that a
#'   reliable variable is only changed when there is no other solution.
#' - `"rule"` adds the weights of the less reliable variables within a rule, and uses the rule with
#'   the largest total. This gives smaller weights, but no guarantee: when a record breaks several
#'   rules, it may choose one reliable variable instead of several less reliable ones.
#'
#' The weights increase fast with the number of levels. Two or three levels are usually enough. A
#' solver can not handle very large weights accurately, so you get a warning if this happens.
#'
#' @section ARTIC:
#'
#' Reliability levels are used in ARTIC, a procedure of Istat (the Italian National Institute of
#' Statistics) for categorical data that uses `errorlocate` to find errors. As in ARTIC, a higher
#' level is more reliable. See [impute_donor()] for its last step: filling in the errors.
#'
#' @param rules rules made with [validate::validator()].
#' @param hier_levels the levels, e.g. `c(age = 3, job = 2)`, or a `data.frame` with the columns
#' `var` and `level`. Levels are whole numbers from 1, or `Inf`.
#' @param strategy `"all"` or `"rule"`, see section "Strategies".
#' @return named `numeric` with a weight for each variable in the rules. Use it as `weight` in
#' [locate_errors()] or [replace_errors()].
#' @references
#' R. Filippini and S. Toti (2026). ARTIC: Automatic random error treatment and imputation for
#' categorical variables. In: *4th Workshop on Methodologies for Official Statistics, Proceedings*,
#' pp. 201-211. Istat, Rome. ISBN 978-88-458-2211-7.
#' @example examples/derive_hierarchical_weights.R
#' @family weights
#' @export
derive_hierarchical_weights <- function(rules, hier_levels, strategy = c("all", "rule")){
  check_validator(rules)
  strategy <- match.arg(strategy)
  rule_vars <- get_rule_vars(rules)
  vars <- unique(unlist(rule_vars))

  hier_levels <- check_levels(hier_levels, vars)
  level <- setNames(rep(1, length(vars)), vars)
  level[names(hier_levels)] <- hier_levels

  weight <- setNames(rep(Inf, length(vars)), vars)
  for (l in sort(unique(level[is.finite(level)]))){
    lower <- weight[level < l]
    total <- if (strategy == "all"){
      sum(lower)
    } else {
      max(vapply(rule_vars, function(v) sum(lower[names(lower) %in% v]), 1))
    }
    weight[level == l] <- 1 + total
  }

  if (any(weight[is.finite(weight)] > MAX_WEIGHT)){
    warning(
      "Some weights are larger than ", format(MAX_WEIGHT, big.mark = " "), ". A solver may not be able ",
      "to distinguish small weights: use less levels, or `Inf` for variables that must not change.",
      call. = FALSE
    )
  }
  weight
}

# Solvers have a relative accuracy, so small weights are lost next to very large ones
MAX_WEIGHT <- 1e6

check_levels <- function(hier_levels, vars){
  if (is.data.frame(hier_levels)){
    if (!all(c("var", "level") %in% names(hier_levels))){
      stop("`hier_levels` should have the columns 'var' and 'level'.", call. = FALSE)
    }
    hier_levels <- setNames(hier_levels$level, hier_levels$var)
  }

  nms <- names(hier_levels)
  if (!is.numeric(hier_levels) || is.null(nms) || any(nms == "") || anyDuplicated(nms)){
    stop("`hier_levels` should have one level for each variable, e.g. `c(age = 2)`.", call. = FALSE)
  }
  if (anyNA(hier_levels) || any(hier_levels < 1 | hier_levels != round(hier_levels))){
    stop("Levels should be whole numbers from 1, or `Inf`.", call. = FALSE)
  }

  is_unknown <- !(nms %in% vars)
  if (any(is_unknown)){
    warning(
      "Ignoring levels of ", paste0("'", nms[is_unknown], "'", collapse = ", "),
      " (not in the rules).",
      call. = FALSE
    )
  }
  hier_levels[!is_unknown]
}

# The variables of each rule. There is no data to tell variables and constants apart, so only the
# constants of R are excluded.
get_rule_vars <- function(rules){
  lapply(to_exprs(rules), function(e){
    setdiff(all.vars(e), c("pi", "T", "F", "letters", "LETTERS", "month.name", "month.abb"))
  })
}

#' Derive weights from the probability of an error
#'
#' If you know how often each variable is wrong, e.g. from an earlier check of the data, this
#' function turns these probabilities into weights.
#'
#' The weight is `log((1 - p) / p)`. With these weights [locate_errors()] finds the errors that are
#' most likely, assuming that errors in different variables are independent of each other.
#'
#' A probability of 0 gives weight `Inf`: the variable is never wrong. Probabilities of 0.5 and
#' higher can not be used: the variable is then more often wrong than right.
#'
#' @param p named `numeric` with the probability of an error for each variable, e.g.
#' `c(age = 0.01, income = 0.1)`. A `matrix` with a probability for each value is also possible.
#' @return the weights, with the same names and dimensions as `p`. Use it as `weight` in
#' [locate_errors()] or [replace_errors()]. Variables that you do not mention get weight 1 there,
#' which is a probability of 0.27. So it is better to mention all variables of the rules.
#' @example examples/weight_from_prob.R
#' @family weights
#' @export
weight_from_prob <- function(p){
  if (!is.numeric(p) || anyNA(p) || any(p < 0 | p >= 0.5)){
    stop("`p` should contain probabilities from 0 to 0.5 (not included).", call. = FALSE)
  }
  log((1 - p) / p)
}

#' Check weights before you use them
#'
#' `check_weights()` shows what your weights mean for a set of rules. It helps to find typing errors
#' in names, weights that can not be used, and rules that can never be repaired.
#'
#' @param weight named `numeric` with the weight of each variable.
#' @param rules rules made with [validate::validator()].
#' @return `data.frame` with a row for each variable:
#'
#' - `variable`: its name.
#' - `weight`: its weight. This is 1 if you did not mention it.
#' - `rules`: the number of rules that use the variable.
#' - `ties`: variables with the same weight that are used in the same rule. If one of them is wrong,
#'   the choice between them is random.
#' - `note`: `"default weight"`, `"fixed"` (never changed), `"not in rules"` (has no effect) or
#'   `"not positive"` (use a larger weight).
#'
#' You get a warning if all variables of a rule are fixed: a record that breaks this rule has no
#' solution.
#' @example examples/check_weights.R
#' @family weights
#' @export
check_weights <- function(weight, rules){
  check_validator(rules)
  if (!is.numeric(weight) || is.null(names(weight)) || !is.null(dim(weight))){
    stop("`weight` should be a vector with names, e.g. `c(age = 2)`.", call. = FALSE)
  }
  rule_vars <- get_rule_vars(rules)
  vars <- unique(unlist(rule_vars))
  all_vars <- union(vars, names(weight))

  w <- setNames(rep(1, length(all_vars)), all_vars)
  w[names(weight)] <- weight
  is_fixed <- is.na(w) | w == Inf

  note <- rep("", length(w))
  note[!all_vars %in% names(weight)] <- "default weight"
  note[is_fixed] <- "fixed"
  note[!is_fixed & w <= 0] <- "not positive"
  note[!all_vars %in% vars] <- "not in rules"

  ties <- vapply(all_vars, function(v){
    in_rule <- vapply(rule_vars, function(rv) v %in% rv, TRUE)
    others <- setdiff(unlist(rule_vars[in_rule]), v)
    others <- others[!is_fixed[others] & !is_fixed[[v]] & w[others] == w[[v]]]
    paste(others, collapse = ", ")
  }, "")

  fixed_rules <- vapply(rule_vars, function(rv) length(rv) > 0 && all(is_fixed[rv]), TRUE)
  if (any(fixed_rules)){
    warning(
      "All variables are fixed in rule(s): ", paste(names(rule_vars)[fixed_rules], collapse = ", "),
      ". A record that breaks such a rule has no solution.",
      call. = FALSE
    )
  }

  data.frame(
    variable = all_vars,
    weight   = unname(w),
    rules    = vapply(all_vars, function(v) sum(vapply(rule_vars, function(rv) v %in% rv, TRUE)), 1),
    ties     = unname(ties),
    note     = note,
    row.names = NULL
  )
}
