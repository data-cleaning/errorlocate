#' Base class for class locate errors based on rules and data
#'
#' ErrorLocalizer can be used as a base class to implement a new error localization algorithm.
#' The derived class must implement two methods: `initialize`, which is called
#' before any error localization is done and `locate` which operates upon data. The
#' extra parameter `...` can used to supply algorithmic specific parameters.
#' @export
setRefClass("ErrorLocalizer",
  fields=list(
    "rules" = "validator",
    "used_rules" = "logical",
    "ref" = "data.frame"
  ),
  methods=list(
    initialize  = function(...){
      stop("Abstract class: not implemented. Please use an inherited class")
    },
    locate = function(data, ref=NULL, ..., cl = NULL, Ncpus = getOption("Ncpus", 1),timeout=60){
      stop("Implement locate on subclass of ErrorLocalizer")
    }
  )
)

#' Fellegi-Holt Errorlocalizer
#'
#' Implementation of the Fellegi-Holt algorithm using the `ErrorLocalizer` base class.
#' Given a set of validation rules and a dataset the Fellegi-Holt algorithm finds for each record
#' the smallest (weighted) combination of variables that are erroneous (if any).
#'
#' @note Most users do not need this class and can use [locate_errors()].
#'
#' `errorlocalizer` implements Fellegi holt using a MIP-solver. For problems in which
#' coefficients of the validation rules or the data are too different, you should consider scaling
#' the data.
#' @include MipRules.R
#' @exportClass FHLocalizer
#' @import parallel
#'
fh_localizer <-
  setRefClass("FHLocalizer",
    contains="ErrorLocalizer",
    fields = list(
      ._miprules = "ANY"
    ),
    methods = list(
      initialize = function(rules, ref = NULL){
        rules <<- rules
        ._miprules <<- miprules(rules)
      },
      locate = function( data, weight=NULL, add_noise = TRUE, ...
                       , cl = NULL
                       , n = 10
                       , Ncpus = getOption("Ncpus", 1)
                       , timeout=60
                       ){
        timeout <- check_timeout(timeout)

        constants <- check_columns(data, ._miprules)
        data <- mask_large_values(data, ._miprules$._vars_num)
        weight <- expand_weights(data, weight, as.data.frame = FALSE)

        # work on a copy, so the localizer can be reused for other data
        mip <- ._miprules$copy()
        mip$._vars <- setdiff(mip$._vars, constants$other)
        # set ranges of log constraints if any
        mip$update_log_constraints(data, n = n)

        # solving is expensive, so only do this for records that are not valid
        invalid <- find_invalid(data, rules)
        records <- lapply(invalid, function(r){
          w <- weight[r, intersect(mip$._vars, names(data))]
          # noise is added here and not in the workers: the random numbers, and therefore the
          # result, do not depend on the number of workers
          if (isTRUE(add_noise)){
            w <- errorlocate::add_noise(w)
          }
          list( row    = r
              , values = c(as.list(data[r, names(w), drop=FALSE]), constants$values)
              , weight = c(w, vapply(constants$values, function(v) Inf, 1))
              )
        })

        sols <- solve_records(records, mip, timeout = timeout, ..., cl = cl, Ncpus = Ncpus)
        res <- collect_solutions(sols, data)
        adapt <- res$adapt

        weight_per_record <- rowSums(ifelse(adapt, weight, 0), na.rm = TRUE)

        is.na(adapt) <- is.na(data)
        create_errorlocation(
          values = adapt,
          weight = weight_per_record,
          duration = res$duration,
          status = res$status,
          solution = res$solution
        )
      }
    )
)

# Check that the data has all variables used in the rules, and that these have a usable type.
# Returns the constants that are used in the rules, see `find_constants()`.
check_columns <- function(data, mip){
  vars <- mip$._vars
  constants <- find_constants(setdiff(vars, names(data)))
  if (length(constants$missing)){
    stop_missing_vars(constants$missing)
  }

  is_number <- vapply(data, is.numeric, TRUE)
  categorical_as_integer <- setdiff(intersect(names(data)[is_number], vars), mip$._vars_num)
  if (length(categorical_as_integer)){
    stop('Categorical columns coded as integers: '
         , paste0("'", categorical_as_integer, "'", collapse = ", ")
         , ". Change them to `factor` and rerun."
         , call. = FALSE
    )
  }
  constants
}

# Large values make the mip problem numerically unstable (see `MAX_VALUE`): set them to NA.
mask_large_values <- function(data, vars_num){
  vars <- names(data)[vapply(data, is.numeric, TRUE)]
  vars <- intersect(vars_num, vars)
  is_large <- lapply(data[vars], function(v) !is.na(v) & abs(v) > MAX_VALUE)
  too_big <- vars[vapply(is_large, any, TRUE)]

  for (v in too_big){
    is.na(data[[v]]) <- is_large[[v]]
  }

  if (length(too_big)){
    warning("Large values detected in: "
        , paste0("'", too_big ,"'", collapse = ", ")
        , ". Values > abs(1e7) were set to NA. "
        , "\nThis might be indication that these column(s) should be rescaled."
        , "\n(the problem because otherwise numerically unstable)"
        , call. = FALSE
        )
  }
  data
}

# Row numbers of records that violate a rule, or for which a rule can not be checked (NA).
find_invalid <- function(data, rules){
  # `||` and `&&` only work on a single value, `validate` can not use them for a whole column
  rules <- rules$copy()
  rules$rules <- lapply(rules$rules, function(rule){
    rule@expr <- vectorize_logic(rule@expr)
    rule
  })

  cf <- validate::confront(data, rules)
  if (length(validate::errors(cf)) > 0){
    # some rules could not be evaluated, so we do not know which records are valid: check all
    return(seq_len(nrow(data)))
  }
  agg <- aggregate(cf, by = "record")
  which((agg$nfail + agg$nNA) > 0)
}

# Solve the mip problem of one record.
# `record` is a list with the `row` number, the `values` and the `weight` of the variables.
solve_record <- function(record, mip, timeout, ...){
  start <- Sys.time()

  el <- tryCatch({
    mip$set_values(record$values, record$weight, add_noise = FALSE)
    mip$execute(timeout = timeout, ...)
  }, error = function(e){
    list(solution = FALSE, s = NA_integer_, adapt = logical())
  })

  # No solution may be due to numerical instability: try again with a different scaling, but
  # within the time limit for this record.
  time_left <- remaining_time(timeout, seconds_since(start))
  if (!el$solution && !(el$s %in% LP_TIMEOUT) && time_left > 0){
    warning("Dropping geometric `scaling` for record ", record$row
           , " (?lpSolveAPI::lp.control.options)"
           , call. = FALSE
           )
    args <- utils::modifyList( list(...)
                             , list( timeout = time_left
                                   , scaling = c("range", "equilibrate", "integers")
                                   )
                             )
    el <- do.call(mip$execute, args)
  }

  if (!el$solution){
    dump_path <- file.path(tempdir(), paste0("no_solution_record_", record$row, ".mps"))
    mip$write_lp(dump_path, type = "mps")
    warning( "dumping lp problem for record ", record$row
           , " in '", dump_path, "'"
           , call. = FALSE
           )
  }

  # the lp object uses a lot of memory and can not be sent between processes
  el$lp <- NULL
  el$duration <- seconds_since(start)
  el$row <- record$row
  el
}

# Solve all records: sequentially, by forking (`cl` is a number) or on a cluster.
solve_records <- function(records, mip, ..., cl = NULL, Ncpus = 1){
  Ncpus <- min(Ncpus, length(records))
  if (is.null(cl) && Ncpus > 1){
    cl <- parallel::makeCluster(Ncpus, setup_strategy = "sequential")
    on.exit(parallel::stopCluster(cl))
  }

  if (is.null(cl)){
    return(solve_sequential(records, mip, ...))
  }

  if (is.numeric(cl)){
    message("starting parallel: ", cl, " cores (non-Windows)")
    return(parallel::mclapply(records, solve_record, mip = mip, ..., mc.cores = cl))
  }

  if (!inherits(cl, "cluster")){
    stop("`cl` should be a number or a cluster, see `parallel::makeCluster()`.", call. = FALSE)
  }
  message("Setting up ", class(cl)[1], " job with ", length(cl)," nodes")
  parallel::clusterEvalQ(cl, library(errorlocate))
  # sending the mip object is slow, so do that once per worker and not for each record
  parallel::clusterCall(cl, set_worker_job, mip = mip, ...)
  message("Starting cluster job...")
  # one record at a time, so a slow record does not hold up others
  sols <- parallel::parLapplyLB(cl, records, solve_worker_record, chunk.size = 1)
  parallel::clusterCall(cl, clear_worker_job)
  sols
}

# The mip object and solver options on a worker, used for all records it processes.
worker <- new.env(parent = emptyenv())

set_worker_job <- function(...){
  worker$job <- list(...)
  invisible()
}

clear_worker_job <- function(){
  worker$job <- NULL
  invisible()
}

solve_worker_record <- function(record){
  do.call(solve_record, c(list(record), worker$job))
}

# shows a progress bar in an interactive session
solve_sequential <- function(records, mip, ...){
  progress <- function(i) NULL
  if (interactive() && length(records) > 0){
    pb <- utils::txtProgressBar(min = 0, max = length(records), style = 3)
    on.exit(close(pb))
    last_update <- Sys.time()
    progress <- function(i){
      # updating is slow, so once a second is enough
      if (seconds_since(last_update) > 1 || i == length(records)){
        utils::setTxtProgressBar(pb, i)
        last_update <<- Sys.time()
      }
    }
  }

  lapply(seq_along(records), function(i){
    el <- solve_record(records[[i]], mip = mip, ...)
    progress(i)
    el
  })
}

# Combine the solutions of the invalid records into results for all records of `data`.
collect_solutions <- function(sols, data){
  N <- nrow(data)
  status <- integer(N)
  duration <- numeric(N)
  solution <- rep(TRUE, N)
  adapt <- matrix( FALSE
                 , nrow = N
                 , ncol = ncol(data)
                 , dimnames = list(NULL, names(data))
                 )

  for (sol in sols){
    r <- sol$row
    adapt[r, names(sol$adapt)] <- sol$adapt
    duration[r] <- sol$duration
    solution[r] <- sol$solution
    status[r] <- sol$s
  }

  if (any(!solution)){
    warning("For some records the procedure was unsuccessful, "
           , "please check the '$solution' and '$status' of the errorlocations.\n"
           , "Records: "
           , paste0(which(!solution), collapse = ", ")
           , call. = FALSE
           )
  }
  list(adapt = adapt, status = status, duration = duration, solution = solution)
}
