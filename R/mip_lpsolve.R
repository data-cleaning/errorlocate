# Interface to the mip solver lpSolveAPI.

# lpSolve has no strict inequalities: `a*x < b` is solved as `a*x <= b - STRICT_EPS`
STRICT_EPS <- 1e-3

# Is there a solution? The meaning of the status codes of `lpSolveAPI::solve.lpExtPtr()`;
# NA means unknown.
LP_FEASIBLE <- c( "0"  = TRUE   # optimal solution found
                , "1"  = TRUE   # sub optimal solution, e.g. the best one within the time limit
                , "2"  = FALSE  # infeasible
                , "3"  = TRUE   # unbounded
                , "4"  = TRUE   # degenerate
                , "5"  = NA     # numerical failure
                , "6"  = NA     # process aborted
                , "7"  = NA     # timeout, without a solution
                , "9"  = TRUE   # presolved
                , "10" = FALSE  # branch and bound failed
                , "11" = FALSE  # branch and bound stopped
                , "12" = TRUE   # a feasible branch and bound found
                , "13" = FALSE  # no feasible branch and bound found
                )
LP_TIMEOUT <- 7L

lp_is_feasible <- function(status){
  status <- as.character(status)
  if (status %in% names(LP_FEASIBLE)) LP_FEASIBLE[[status]] else FALSE
}

# Solve a list of mip rules, returns the status, the value of each variable and the lp object.
solve_mip_lp <- function(rules, objective, ...){
  variables <- get_mr_variables(rules)
  lp <- translate_mip_lp(rules, objective, ...)
  status <- solve(lp)

  if (ncol(lp) == 0){
    # Presolve removed all variables. lpSolve then always reports "optimal", even when the
    # problem is infeasible, so solve it without presolve.
    args <- list(...)
    args$presolve <- "none"
    lp <- do.call(translate_mip_lp, c(list(rules, objective), args))
    status <- solve(lp)
  }

  feasible <- lp_is_feasible(status)
  values <- if (isTRUE(feasible)){
    # presolve removes variables and may change names, so ask for the original problem. This
    # contains the objective, the constraints and the variables: we need the last ones
    utils::tail(lpSolveAPI::get.primal.solution(lp, orig = TRUE), length(variables))
  } else {
    rep(1, length(variables))
  }

  list( status   = status
      , feasible = feasible
      , values   = setNames(values, variables)
      , lp       = lp
      )
}

#' translate linear rules into an lp problem
#' @importFrom lpSolveAPI dimnames<-.lpExtPtr
#' @param  rules mip rules
#' @param objective function
#' @param eps accuracy for equality/inequality
#' @param ... additional [lpSolveAPI::lp.control()] parameters that are set for the mip problem
translate_mip_lp <- function( rules
                            , objective=NULL
                            , eps = STRICT_EPS
                            , ...
                            ){
  lc <- get_mr_matrix(rules)
  type <- get_mr_type(rules)

  A <- lc$A
  nvar <- ncol(A)

  lps <- lpSolveAPI::make.lp( nrow = nrow(A)
                            , ncol = nvar
                            )

  lpSolveAPI::name.lp(lps, "errorlocate")
  lpSolveAPI::lp.control( lps,
                          presolve="rows",
                          epsint = 1e-15,
                          epspivot = 1e-15,
                          epsd = 1e-12
                        )
  # overwrite options
  lpSolveAPI::lp.control( lps, ...)

  dimnames(lps) <- dimnames(A)

  for (v in seq_len(nvar)){
    lpSolveAPI::set.column(lps, v, A[,v])
  }

  ops <- lc$operator
  ops[ops=="=="] <- "="
  ops[strict <- ops=="<"] <- "<="

  is_binary <- type  == "binary"
  if (any(is_binary)){
    columns <- type[is_binary]
    columns <- match(names(columns), colnames(A))
    lpSolveAPI::set.type(lps, columns, "binary")
  }
  is_double <- !is_binary

  if (any(is_double)){
    columns <- type[is_double]
    columns <- match(names(columns), colnames(A))
    lpSolveAPI::set.type(lps, columns, "real")
    lpSolveAPI::set.bounds(lps, lower=rep(-Inf, length(columns)), columns=columns)
  }

  # A categorical variable has one value: a SOS1 constraint makes its binary variables exclusive.
  # It is needed for correctness when the rules do not specify the domain of the variable.
  for (sos in asSOS(colnames(lps))){
    lpSolveAPI::add.SOS( lps, sos$name,
             type=1, priority=1,
             columns=sos$columns,
             weights=sos$weights
    )
  }

  # SOS2: only two adjacent points of a log approximation are used, see `log_constraint_rules()`
  for (sos2 in asSOS2(colnames(lps))){
    lpSolveAPI::set.bounds(lps
                          , lower=rep(0L, length(sos2$columns))
                          , upper=rep(1L, length(sos2$columns))
                          , columns=sos2$columns
                          )

    lpSolveAPI::add.SOS( lps, sos2$name,
                         type=2, priority = 1,
                         columns=sos2$columns,
                         weights = sos2$weights
    )

  }

  if (length(objective)){
    obj <- objective[is.finite(objective) & objective > 0]
    columns <- match(names(obj), colnames(A))

    # this is due to NA variables that are not part of the problem any more...

    if (any(is_na <- is.na(columns))){
      obj <- obj[!is_na]
      columns <- columns[!is_na]
      #stop("Invalid objective function")
    }
    lpSolveAPI::set.objfn(lps, unname(obj), columns)
  }
  lpSolveAPI::set.constr.type(lps,types=ops)

  b <- ifelse(strict, lc$b - eps, lc$b)
  lpSolveAPI::set.constr.value(lps, b)
  lps
}

# splits category names (<variable>:<category>) into variable column groups needed
# for SOS1 constraints
asSOS <- function(vars){
  CAT <- ":.+"

  idx <- grepl(CAT, vars)
  var <- sub(CAT, "", vars)

  sosname <- unique(var[idx])
  lapply(setNames(sosname, sosname), function(sos){
    columns = which(var == sos)
    list( name=sos
          , columns=columns
          , weights = seq_along(columns)
    )
  })
}

# groups the points of a log approximation (<variable>._x<i>), needed for SOS2 constraints. The
# weights define the order of the points.
asSOS2 <- function(vars){

  LOG <- "(.+\\._x).+"

  idx <- grepl(LOG, vars)
  var <- sub(LOG, "\\1", vars)
  sosname <- unique(var[idx])
  lapply(setNames(sosname, sosname), function(sos){
    columns = which(var == sos)
    list( name=sos
        , columns=columns
        , weights = seq_along(columns)
    )
  })
}
