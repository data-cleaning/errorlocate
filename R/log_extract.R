LOGTRANSFORM <- "\\._(log.*)"

log_extract <- function(log_vars){
  log_vars <- log_vars[grepl(LOGTRANSFORM, log_vars)]
  num_vars <- sub(LOGTRANSFORM, "", log_vars)
  m <- regexec(LOGTRANSFORM, log_vars)
  log_fn <- sapply( regmatches(log_vars, m)
                  , function(x){x[[2]]}
                  )
  data.frame(num_vars, log_vars, log_fn, stringsAsFactors = FALSE)
}

create_log_constraints <- function(li, data = NULL, n = 10, r = c(1,1e5)){
  lc <- lapply(seq_len(nrow(li)), function(i){
    num_var <- li$num_vars[i]
    if (!is.null(data[[num_var]])){
      r2 <- range(data[[num_var]], na.rm = TRUE)
      if (all(is.finite(r2))){
        r <- r2
      }
    }
    log_constraint_rules( li$num_vars[i]
                        , li$log_vars[i]
                        , li$log_fn[i]
                        , n = n
                        , r = r
                        )
  })

  if (length(lc)){ # unlist of empty list is NULL
    lc <- unlist(lc, recursive = FALSE)
  }
  lc
}

# Approximate `log_var = log(num_var)` with a piecewise linear function through `n` points:
#
#     num_var = sum(w * value),   log_var = sum(w * log(value)),   sum(w) = 1
#
# in which at most two adjacent weights `w` (named `<num_var>._x<i>`) are not zero. That last
# condition is a SOS2 constraint, which is added in `translate_mip_lp()`.
log_constraint_rules <- function( num_var, log_var, logfn, n = 10, r = c(1,1e5)
                                , d = NULL
                                ){
  stopifnot(n > 1)
  r[1] <- max(r[1], 1)
  if (r[1] >=  r[2]){
    r <- c(r[1]/10, 10*r[1])
  }

  # retrieve log function
  log_f <- get(logfn)
  exp_f <- switch( logfn
                 , log10 = function(x){10^x}
                 , log1p = expm1
                 , exp
                 )

  # sample points based on slope
  value_log <- seq(log_f(r[1]), log_f(r[2]), length.out = n)
  value_log <- unique(sort(c(value_log, d)))

  value <- exp_f(value_log) # log distributed points covering range.
  f_value <- value_log

  # create points
  points <- paste0(num_var, "._x", sprintf("%03d", seq_len(n)))

  # function rule:
  a <- c(-1, f_value)
  names(a) <- c(log_var, points)

  func_rule <- mip_rule( a = a
                    , op = "=="
                    , b = 0
                    , rule = paste0(log_var, ".", "func"))
  # ref rule:
  a <- c(-1, value)
  names(a) <- c(num_var, points)
  ref_rule <- mip_rule( a = a
                         , op = "=="
                         , b = 0
                         , rule = paste0(log_var, ".", "ref"))

  # convex rule:
  a <- rep(1, length(points))
  names(a) <- points
  cvx_rule <- mip_rule( a = a
                       , op = "=="
                       , b = 1
                       , rule = paste0(log_var, ".", "cvx"))

  list(func_rule, ref_rule, cvx_rule)
}
