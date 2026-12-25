check_validator <- function(x){
  if (!inherits(x, "validator")){
    stop("This method needs a 'validator' object, but was given a '", class(x), "'.",call. = FALSE)
  }
  invisible(x)
}

to_exprs <- function(x, ..., ratios=TRUE){
  # make names unique
  names(x) <- names(x)

  exprs <-
    x$exprs( lin_eq_eps   = 0
           , lin_ineq_eps = 0
           , replace_in   = FALSE
           , vectorize    = FALSE
           , expand_assignments = TRUE
           , expand_groups = TRUE
           , ...
           )
  if (isTRUE(ratios)){
    exprs[] <- lapply(exprs, rewrite_ratio)
  }
  exprs[] <- lapply(exprs, rewrite_in_range)
  as.expression(exprs)
}

seconds_since <- function(start){
  as.numeric(difftime(Sys.time(), start, units = "secs"))
}

# Split variables that are used in rules, but are not a column of the data.
#
# Rules may use a constant, e.g. `x <= max_x` or `x <= pi`. Its value is looked up in the global
# environment and the attached packages. Functions do not count: many variable names (`c`, `t`,
# `df`) are also the name of a function.
#
# Returns the `values` of the numeric constants, the names of `other` constants (e.g. `letters`,
# these are evaluated during translation) and the names that are really `missing`.
find_constants <- function(vars){
  found <- lapply(setNames(vars, vars), function(v){
    value <- get0(v, envir = globalenv(), inherits = TRUE)
    if (is.atomic(value)) value
  })
  is_missing <- vapply(found, is.null, TRUE)
  is_number <- vapply(found, function(v) is.numeric(v) && length(v) == 1, TRUE)
  list( values  = found[is_number]
      , other   = vars[!is_missing & !is_number]
      , missing = vars[is_missing]
      )
}

stop_missing_vars <- function(vars){
  stop( "Missing column(s): "
      , paste0("'", vars, "'", collapse = ", ")
      , ". Add them to your data and rerun."
      , call. = FALSE
      )
}

# `timeout` is the number of seconds that may be spent on one record, 0 and Inf mean no limit.
check_timeout <- function(timeout){
  if (!is.numeric(timeout) || length(timeout) != 1 || is.na(timeout) || timeout < 0){
    stop("`timeout` should be a positive number of seconds.", call. = FALSE)
  }
  if (timeout == 0) Inf else timeout
}

# lpSolve only accepts whole seconds and uses 0 for "no limit"
lp_timeout <- function(timeout){
  timeout <- check_timeout(timeout)
  if (is.finite(timeout)) ceiling(timeout) else 0
}

# whole seconds that are left for a second attempt
remaining_time <- function(timeout, elapsed){
  max(floor(timeout - elapsed), 0)
}
