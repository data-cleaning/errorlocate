op <- function(e){
  if (is.call(e)) { e[[1]]
  } else { e }
}

node <- op

op_to_s <- function(e){
  deparse(op(e))
}

left <- function(e){
  if (length(e) >= 2) e[[2]]
}


right <- function(e){
  if (length(e) >= 3) e[[3]]
}

# look ahead
la <- function(e){
  op_to_s(left(e))
}

# consume tokens, typically handy for brackets
consume <- function(e, token = "("){
  while(op_to_s(e) ==  token){
    e = left(e)
  }
  e
}

is_lin_eq <- function(e){
  is_lin_(e) && op_to_s(e) == "=="
}

invert_or_negate <- function(e){
  if (is_lin_(e)){
    if (is_lin_eq(e)){
      # not a single linear statement, see also `atom_clauses()`
      substitute( l < r | l > r, list(l = left(e), r = right(e)))
    } else {
      invert_(e)
    }
  } else {
    negate_(e)
  }
}

# Convert a rule into a list of clauses ---------------------------------------
#
# A mip problem is a set of constraints that must all hold ("and"), but a rule may contain
# "or", "not" and "if". Every rule is therefore rewritten into clauses, such that
#
#     rule == clause_1 & clause_2 & ...     with     clause == atom_1 | atom_2 | ...
#
# (conjunctive normal form). An atom is a linear or categorical statement without "&" or "|".
# Each clause becomes one mip constraint, see `dnf_to_mip_rule()`. The rewriting uses:
#
#     if (A) B          ->  !A | B
#     !(A & B)          ->  !A | !B
#     !(A | B)          ->  !A & !B
#     (A & B) | C       ->  (A | C) & (B | C)
#
# For example `if (x > 0) y > 0 & z > 0` has the clauses `x <= 0 | y > 0` and `x <= 0 | z > 0`.
#
# A clause is stored as a list of atoms with class "dnf". The number of clauses can grow
# exponentially with the number of "&" within an "|", but in practice rules are small.
as_dnfs <- function(expr){
  lapply(rule_clauses(expr), function(atoms){
    # a repeated atom adds no information
    atoms <- atoms[!duplicated(vapply(atoms, deparse_all, ""))]
    structure(atoms, class="dnf")
  })
}

# Recursive part of `as_dnfs()`.
# When `negate = TRUE` the clauses of `!expr` are returned: the negation is pushed down
# to the atoms, which swaps the role of "&" and "|" on its way.
rule_clauses <- function(expr, negate = FALSE){
  expr <- rewrite_in_range(consume(expr))
  l <- left(expr)
  r <- right(expr)

  switch(
    op_to_s(expr),
    "("  = rule_clauses(l, negate),
    "!"  = rule_clauses(l, !negate),
    "if" = any_of(rule_clauses(l, !negate), rule_clauses(r, negate), negate),
    "|"  =,
    "||" = any_of(rule_clauses(l, negate), rule_clauses(r, negate), negate),
    "&"  =,
    "&&" = any_of(rule_clauses(l, negate), rule_clauses(r, negate), !negate),
    atom_clauses(expr, negate)
  )
}

# Combine the clauses of two sub expressions with "|" or, when `negate` is TRUE, with "&".
any_of <- function(clauses1, clauses2, negate){
  if (negate){
    return(c(clauses1, clauses2))
  }
  # (A & B) | (C & D)  ->  (A | C) & (A | D) & (B | C) & (B | D)
  combined <- lapply(clauses1, function(c1){
    lapply(clauses2, function(c2) c(c1, c2))
  })
  unlist(combined, recursive = FALSE)
}

atom_clauses <- function(expr, negate){
  if (!negate){
    return(list(list(expr)))
  }
  if (is_lin_eq(expr)){
    # x != y is not a linear constraint, but x < y | x > y is one clause with two atoms
    l <- left(expr)
    r <- right(expr)
    return(list(list(bquote(.(l) < .(r)), bquote(.(l) > .(r)))))
  }
  list(list(invert_or_negate(expr)))
}

deparse_all <- function(x, width.cutoff = 500L, ...){
  if (is.list(x)){ # nested dnf parsing
    text <- sapply(x, as.character)
    text <- paste0(text, collapse = " & ")
    text <- paste0("(", text, ")")
    return(text)
  }

  text <- deparse(x, width.cutoff = width.cutoff, ...)
  if (length(text) == 1){
    return(text)
  }

  text <- sub("^\\s+", "", text)
  paste0(text, collapse = "")
}

#' @export
as.character.dnf <- function(x, as_if = FALSE, ...){
  x <- x[] # removes NULL entries
  x_s <- sapply(x, deparse_all)
  if (as_if && length(x) > 1){
    #TODO fix this for nested dnfs
    x_i <- sapply(x, invert_or_negate)
    x_i_s <- sapply(x_i, deparse_all)
    s <- paste(utils::head(x_i_s, -1), collapse = " & ")
    paste0("if (",s,") ", utils::tail(x_s, 1))
  } else {
    paste(x_s, collapse = ' | ')
  }
}

#' @export
print.dnf <- function(x, as_if = FALSE, ...){
  cat(as.character(x, as_if = as_if, ...))
}

#' @export
as.expression.dnf <- function(x, as_if = FALSE, ...){
  parse(text=as.character(x, as_if = as_if, ...))
}

# Translate one clause into mip rules.
#
# Linear atoms can not be part of an "or" constraint directly, so each gets a binary variable
# `<name>._lin<i>`: when it is 0 the linear atom must hold, when it is 1 the atom is switched
# off with a big M term (see `soft_lin_rule()`):
#
#     x > 0 | A == "a"   ->   -x - M * V1._lin1 < 0
#                             !V1._lin1 | A == "a"
#
# The remaining clause contains only binary variables, see `cat_mip_rule_()`.
#
# `lin_offset` is the number of `_lin` variables already used by other clauses of the rule.
# These must not be shared: switching off an atom in one clause says nothing about the others.
dnf_to_mip_rule <- function(d, name = "", lin_offset = 0L, ...){
  is_lin <- vapply(d, is_lin_, TRUE)

  if (length(d) == 1 && is_lin){ # purely linear, no switch needed
    return(list(lin_mip_rule_(d[[1]], name = name)))
  }

  lin_atoms <- d[is_lin]
  names(lin_atoms) <- sprintf("%s._lin%d", rep(name, sum(is_lin)), lin_offset + seq_len(sum(is_lin)))
  d[is_lin] <- lapply(names(lin_atoms), function(n) bquote(!.(as.name(n))))

  lin_rules <- lapply(names(lin_atoms), function(n){
    lin_mip_rule_(lin_atoms[[n]], name = n)
  })

  # an equality can not be switched off with one big M term: use both "<=" and ">="
  is_eq <- vapply(lin_rules, function(mr) mr$op == "==", TRUE)
  set_op <- function(mr, op){
    mr$op <- op
    mr
  }
  lin_rules <- c(
    lin_rules[!is_eq],
    lapply(lin_rules[is_eq], set_op, op = "<="),
    lapply(lin_rules[is_eq], set_op, op = ">=")
  )
  lin_rules <- lapply(lin_rules, function(mr){
    soft_lin_rule(rewrite_mip_rule(mr), prefix = "")
  })

  c(
    list(cat_mip_rule_(as.expression(d)[[1]], name = name)),
    lin_rules
  )
}

is_translatable <- function(exprs){
  is_linear(exprs) | is_categorical(exprs) | is_conditional(exprs)
}

# Translates the validator rules into mip rules, warns for rules that are not supported.
to_miprules <- function(x, ...){
  check_validator(x)
  exprs <- to_exprs(x)

  can_translate <- is_translatable(exprs)
  if (!all(can_translate)){
    warning(
      "*******\n",
      "Ignoring non linear rules: \n",
      paste0(
        "  ", exprs[!can_translate],
        " [", names(exprs)[!can_translate],"]",
        collapse = "\n"
      ),
      "\n******\n",
      call. = FALSE
    )
  }
  exprs <- exprs[can_translate]
  if (length(exprs) == 0){
    stop(
      "There are no rules that can be used to find errors: at least one linear, categorical or ",
      "conditional rule is needed. See `?is_linear`.",
      call. = FALSE
    )
  }

  mr <- lapply(names(exprs), function(name){
    mip_rules <- list()
    n_lin <- 0L
    for (d in as_dnfs(exprs[[name]])){
      mip_rules <- c(mip_rules, dnf_to_mip_rule(d, name = name, lin_offset = n_lin))
      n_lin <- n_lin + sum(vapply(d, is_lin_, TRUE))
    }
    lapply(mip_rules, rewrite_mip_rule)
  })

  unlist(mr, recursive = FALSE)
}

get_translatable_vars <- function(x){
  exprs <- to_exprs(x)
  all.vars(exprs[is_translatable(exprs)])
}
