#' Fill in missing values with values of a similar record
#'
#' After [replace_errors()] the errors in your data are `NA`. `impute_donor()` fills in these values
#' with the values of another record, the *donor*, such that the result satisfies the rules. The
#' donor is chosen at random from records without errors that are similar.
#'
#' It follows the imputation phase of ARTIC (Filippini and Toti, 2026), a procedure of Istat for
#' categorical data.
#'
#' @section How is a donor chosen?:
#'
#' A donor is a record that satisfies all rules and has no missing values in the variables of the
#' rules. For each record the steps below are tried, until a donor is found. Each step is less
#' strict than the previous one:
#'
#' - **1**: the donor has the same values for all other variables in the rules.
#' - **2a**: these values may differ, as long as it makes no difference for the rules. For example,
#'   if the only rule about age is `if (age < 16) job == "none"`, the ages 30 and 50 are equivalent.
#' - **2b**: the same, but only for variables that share a rule with the missing values.
#' - **3**: the missing values are drawn from the values of all donors, as long as the result
#'   satisfies the rules. Missing values that do not share a rule can have a different donor.
#' - **4**: the same as step 3, but `strata` are ignored. If no donor has suitable values, a random
#'   combination of existing values that satisfies the rules is used.
#'
#' In steps 1 and 2 all missing values of a record come from the same donor, so the relation between
#' these variables is preserved. Steps 3 and 4 should be exceptions: when they are used often, use
#' fewer `strata`.
#'
#' @section Checking the result:
#'
#' `attr(result, "imputation")` is a `data.frame` with a row for each record that had missing
#' values: the `record` (row number), the `variables` that were missing, and the `step` that was
#' used. The step is `NA` when no suitable values were found. The missing values are then not filled
#' in, and you get a warning.
#'
#' @section For which data?:
#'
#' The method is meant for categorical variables. Numbers can be used in the rules, e.g.
#' `age >= 16`, but filling in numbers often fails for rules such as `profit + cost == turnover`: it
#' is unlikely that a donor has exactly the right amount.
#'
#' Only variables that are used in the rules are filled in.
#'
#' @section Differences with ARTIC:
#'
#' ARTIC is a complete procedure with a user interface and reports. This function only does the
#' imputation. It does not limit the number of times that a donor is used. In step 4 it first uses
#' the values of donors, before it combines values at random.
#'
#' @param data `data.frame` in which the errors are replaced with `NA`, the result of
#' [replace_errors()].
#' @param rules rules made with [validate::validator()], the same as used for finding the errors.
#' @param strata optional, names of variables for which the donor must have the same value, e.g.
#' `c("region", "age_class")`. They do not have to be part of the rules.
#' @param min_donors the minimum number of possible donors in steps 1 and 2, default 1. If there are
#' less, the next step is tried. A higher value prevents that one record is used very often.
#' @return `data` in which the missing values are filled in, with attribute `"imputation"`.
#' @references
#' R. Filippini and S. Toti (2026). ARTIC: Automatic random error treatment and imputation for
#' categorical variables. In: *4th Workshop on Methodologies for Official Statistics, Proceedings*,
#' pp. 201-211. Istat, Rome. ISBN 978-88-458-2211-7.
#'
#' I.P. Fellegi and D. Holt (1976). A systematic approach to automatic edit and imputation. *Journal
#' of the American Statistical Association*, 71(353), 17-35. \doi{10.1080/01621459.1976.10481472}
#' @seealso [derive_hierarchical_weights()] for the reliability levels of ARTIC, [base::set.seed()]
#' to get the same donors each time.
#' @example examples/impute_donor.R
#' @export
impute_donor <- function(data, rules, strata = NULL, min_donors = 1){
  check_validator(rules)
  stopifnot(is.data.frame(data))
  if (!all(strata %in% names(data))){
    stop_missing_vars(setdiff(strata, names(data)))
  }
  if (!is.numeric(min_donors) || length(min_donors) != 1 || is.na(min_donors) || min_donors < 1){
    stop("`min_donors` should be a number: 1 or more.", call. = FALSE)
  }

  exprs <- to_exprs(rules)
  rule_vars <- lapply(exprs, all.vars)
  constants <- find_constants(setdiff(unlist(rule_vars), names(data)))
  if (length(constants$missing)){
    stop_missing_vars(constants$missing)
  }
  rule_vars <- lapply(rule_vars, intersect, names(data))
  vars <- unique(unlist(rule_vars))

  is_missing <- vapply(vars, function(v) is.na(data[[v]]), logical(nrow(data)))
  is_missing <- matrix(is_missing, nrow = nrow(data), dimnames = list(NULL, vars))
  n_missing <- rowSums(is_missing)
  records <- which(n_missing > 0)
  invalid <- find_invalid(data, rules)
  donors <- setdiff(which(n_missing == 0), invalid)

  n_errors <- length(setdiff(invalid, records))
  if (n_errors > 0){
    warning(
      n_errors, " record(s) without missing values break the rules. ",
      "Remove the errors first with `replace_errors()`.",
      call. = FALSE
    )
  }

  missing_vars <- lapply(records, function(r) vars[is_missing[r, ]])
  job <- list(
    records      = records,
    donors       = donors,
    missing_vars = missing_vars,
    pattern      = vapply(missing_vars, paste, "", collapse = ", "),
    exprs        = exprs,
    rule_vars    = rule_vars,
    strata       = strata
  )
  result <- list(data = data, step = rep(NA_character_, length(records)))
  if (length(records) && length(donors)){
    result <- impute_same_donor(result, job, min_donors)
    result <- impute_admissible(result, job)
    result <- undo_invalid(result, job, rules)
  }

  n_failed <- sum(is.na(result$step))
  if (n_failed > 0){
    warning(
      "No suitable values were found for ", n_failed, " record(s), see ",
      "`attr(result, \"imputation\")`.",
      call. = FALSE
    )
  }
  data <- result$data
  attr(data, "imputation") <- data.frame(
    record    = records,
    variables = job$pattern,
    step      = result$step
  )
  data
}

# Step 1 and 2: one donor for all missing values ---------------------------------
#
# Records with the same missing variables are done together. A donor is suitable if it has the same
# key: the values (step 1) or classes (step 2) of the variables that are not missing.
#
# This gives a valid record. With equal classes, each condition in a rule has the same result for the
# observed values of the record and those of the donor. The missing values are those of the donor.
# So each rule has the same result as for the donor, which is valid.
impute_same_donor <- function(result, job, min_donors){
  data <- result$data
  classes <- value_classes(data, job$exprs, job$rule_vars)

  for (p in unique(job$pattern)){
    in_pattern <- which(job$pattern == p)
    missing <- job$missing_vars[[in_pattern[1]]]
    observed <- setdiff(names(classes), missing)
    is_related <- vapply(job$rule_vars, function(v) any(v %in% missing), TRUE)
    related <- intersect(observed, unlist(job$rule_vars[is_related]))
    strata <- data[setdiff(job$strata, missing)]

    profiles <- list(
      "1"  = c(data[observed], strata),
      "2a" = c(classes[observed], strata),
      "2b" = c(classes[related], strata)
    )
    for (step in names(profiles)){
      todo <- in_pattern[is.na(result$step[in_pattern])]
      if (length(todo) == 0){
        break
      }
      records <- job$records[todo]
      key <- record_key(profiles[[step]], c(records, job$donors))
      pool <- split(job$donors, factor(key[-seq_along(records)], levels = unique(key)))
      pool <- pool[key[seq_along(records)]]

      found <- lengths(pool) >= min_donors
      donor <- vapply(pool[found], sample_one, 1)
      result$data[records[found], missing] <- data[donor, missing]
      result$step[todo[found]] <- step
    }
  }
  result
}

# A record can still be invalid when its observed values break a rule. Imputation can not repair that.
undo_invalid <- function(result, job, rules){
  done <- which(!is.na(result$step))
  if (length(done) == 0){
    return(result)
  }
  invalid <- done[find_invalid(result$data[job$records[done], , drop = FALSE], rules)]
  for (i in invalid){
    result$data[job$records[i], job$missing_vars[[i]]] <- NA
    result$step[i] <- NA
  }
  result
}

# Replace each value by a class, such that values in the same class satisfy the same conditions.
#
# For example, with the rules `if (age < 16) job == "none"` and `if (age >= 67) job != "student"`, `age`
# has three classes. A variable that is compared with another variable, e.g. `x + y == z`, keeps its
# own values.
value_classes <- function(data, exprs, rule_vars){
  can_split <- is_translatable(exprs)
  conditions <- unlist(lapply(exprs[can_split], as_dnfs), recursive = FALSE)
  conditions <- unlist(lapply(conditions, unclass), recursive = FALSE)
  condition_vars <- lapply(conditions, function(e) intersect(all.vars(e), names(data)))

  is_single <- lengths(condition_vars) == 1
  keeps_value <- unlist(c(condition_vars[!is_single], rule_vars[!can_split]))

  vars <- unique(unlist(rule_vars))
  classes <- lapply(setNames(vars, vars), function(v){
    if (v %in% keeps_value){
      return(data[[v]])
    }
    values <- unique(data[[v]])
    is_about_v <- is_single & vapply(condition_vars, function(cv) v %in% cv, TRUE)
    results <- lapply(conditions[is_about_v], function(e){
      as.character(eval(e, setNames(list(values), v), globalenv()))
    })
    do.call(paste, results)[match(data[[v]], values)]
  })
  as.data.frame(classes, stringsAsFactors = FALSE, optional = TRUE)
}

# One text for each record, which is equal for records with equal values
record_key <- function(columns, records){
  if (length(columns) == 0){
    return(rep("all", length(records)))
  }
  codes <- lapply(columns, function(v) match(v[records], unique(v)))
  do.call(paste, unname(codes))
}

# Step 3 and 4: values that satisfy the rules ------------------------------------
#
# Missing variables that do not share a rule are independent (given the observed values), so these
# are done separately. This gives more possible donors.
impute_admissible <- function(result, job){
  data <- result$data
  in_stratum <- if (length(job$strata)){
    key <- record_key(data[job$strata], seq_len(nrow(data)))
    split(job$donors, key[job$donors])
  }

  for (i in which(is.na(result$step))){
    r <- job$records[i]
    stratum <- if (length(job$strata)) in_stratum[[key[r]]] else job$donors
    used <- "3"

    values <- list()
    for (group in connected_groups(job$missing_vars[[i]], job$rule_vars)){
      is_about_group <- vapply(job$rule_vars, function(v) any(v %in% group), TRUE)
      rules <- exprs_to_validator(job$exprs[is_about_group])
      draw <- function(candidates) draw_admissible(candidates, data[r, , drop = FALSE], rules)

      value <- draw(data[stratum, group, drop = FALSE])
      if (is.null(value)){
        used <- "4"
        value <- draw(data[job$donors, group, drop = FALSE])
      }
      if (is.null(value)){
        value <- draw(value_combinations(data[job$donors, group, drop = FALSE]))
      }
      if (is.null(value)){
        values <- NULL
        break
      }
      values <- c(values, value)
    }
    if (!is.null(values)){
      result$data[r, names(values)] <- values
      result$step[i] <- used
    }
  }
  result
}

# Draw a candidate (row) for which `record` satisfies the rules, NULL if there is none. A
# combination of values that occurs more often has a larger probability.
draw_admissible <- function(candidates, record, rules){
  if (nrow(candidates) == 0){
    return(NULL)
  }
  key <- record_key(candidates, seq_len(nrow(candidates)))
  is_first <- !duplicated(key)
  count <- tabulate(match(key, key[is_first]))
  candidates <- candidates[is_first, , drop = FALSE]

  observed <- record[rep(1, nrow(candidates)), setdiff(names(record), names(candidates)), drop = FALSE]
  invalid <- find_invalid(cbind(candidates, observed), rules)
  is_valid <- !(seq_len(nrow(candidates)) %in% invalid)
  if (!any(is_valid)){
    return(NULL)
  }
  as.list(candidates[sample_one(which(is_valid), prob = count[is_valid]), , drop = FALSE])
}

# All combinations of existing values, or a random selection if there are too many
value_combinations <- function(d, max_size = 1e5){
  values <- lapply(d, unique)
  if (prod(lengths(values)) <= max_size){
    return(expand.grid(values, stringsAsFactors = FALSE, KEEP.OUT.ATTRS = FALSE))
  }
  as.data.frame(lapply(values, function(v) v[sample.int(length(v), max_size, replace = TRUE)]))
}

# Divide variables in groups that are connected by a rule
connected_groups <- function(vars, rule_vars){
  group <- setNames(seq_along(vars), vars)
  for (v in rule_vars){
    shared <- group[names(group) %in% v]
    group[group %in% shared] <- min(shared, length(vars) + 1)
  }
  unname(split(vars, group))
}

exprs_to_validator <- function(exprs){
  rule <- vapply(exprs, deparse_all, "")
  validate::validator(.data = data.frame(rule = rule, name = names(rule)))
}

# `sample(x, 1)` draws from 1:x if x is a single number
sample_one <- function(x, prob = NULL){
  x[sample.int(length(x), 1, prob = prob)]
}
