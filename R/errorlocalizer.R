#' Base class to add your own method
#'
#' `ErrorLocalizer` is meant for developers who want to add another method for finding errors. To
#' find errors in your data use [locate_errors()].
#'
#' Create a class that inherits from `ErrorLocalizer`, see [methods::setRefClass()], with two
#' methods:
#'
#' - `initialize(rules, ...)` prepares the rules. It is called once.
#' - `locate(data, weight, ..., cl, Ncpus, timeout, solver)` finds the errors in `data` and returns
#'   an [errorlocation-class()] object. Arguments for your own method can be added.
#'
#' An object of your class can be used as argument `x` of [locate_errors()] and [replace_errors()].
#' `FHLocalizer` is an example, see [FHLocalizer-class].
#'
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
    locate = function(data, ref=NULL, ..., cl = NULL, Ncpus = getOption("errorlocate.ncpus"), timeout=60){
      stop("Implement locate on subclass of ErrorLocalizer")
    }
  )
)

#' Find errors with the method of Fellegi and Holt
#'
#' `FHLocalizer` is the class that does the work for [locate_errors()]. Most users do not need it
#' and can use [locate_errors()].
#'
#' For each invalid record it finds the set of variables with the lowest total weight that has to
#' change to satisfy all rules. It does this by solving a mixed integer problem, see
#' [inspect_mip()].
#'
#' @section Very large and very small numbers:
#'
#' Solvers have a limited accuracy. If a record contains both very large and very small numbers, the
#' solver may fail. It helps to change the unit of the large variables, e.g. from euros to thousands
#' of euros. Remember to change your rules as well.
#'
#' Numbers above 1e7 (or below -1e7) can not be used: they are treated as missing, with a warning.
#'
#' @include MipRules.R
#' @exportClass FHLocalizer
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
      locate = function(
        data, weight=NULL, add_noise = TRUE, ...,
        cl = NULL,
        n = 10,
        Ncpus = getOption("errorlocate.ncpus"),
        timeout=60,
        solver = "lpsolve"
      ){
        timeout <- check_timeout(timeout)
        solver <- add_old_options(as_solver(solver), list(...))

        constants <- check_columns(data, ._miprules)
        data <- mask_large_values(data, ._miprules$._vars_num)
        weight <- expand_weights(data, weight, as.data.frame = FALSE)

        # work on a copy, so the localizer can be reused for other data
        mip <- ._miprules$copy()
        mip$solver <- solver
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
          list(
            row    = r,
            values = c(as.list(data[r, names(w), drop=FALSE]), constants$values),
            weight = c(w, vapply(constants$values, function(v) Inf, 1))
          )
        })

        sols <- solve_records(records, mip, timeout = timeout, cl = cl, Ncpus = Ncpus)
        dump_unsolved(sols, records, mip)
        res <- collect_solutions(sols, data)
        adapt <- res$adapt

        weight_per_record <- rowSums(ifelse(adapt, weight, 0), na.rm = TRUE)

        is.na(adapt) <- is.na(data)
        create_errorlocation(
          values = adapt,
          weight = weight_per_record,
          duration = res$duration,
          status = res$status,
          outcome = res$outcome,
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
    stop(
      'Categorical columns coded as integers: ',
      paste0("'", categorical_as_integer, "'", collapse = ", "),
      ". Change them to `factor` and rerun.",
      call. = FALSE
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
    warning(
      "Large values detected in: ",
      paste0("'", too_big ,"'", collapse = ", "),
      ". Values > abs(1e7) were set to NA. ",
      "\nThis might be indication that these column(s) should be rescaled.",
      "\n(the problem because otherwise numerically unstable)",
      call. = FALSE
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

# Solve the mip problem of one record, in this process or on a worker (see parallel.R).
# `record` is a list with the `row` number, the `values` and the `weight` of the variables.
#
# Warnings on a worker are lost, so these are part of the result: see `collect_solutions()`.
solve_record <- function(record, mip, timeout){
  start <- Sys.time()
  messages <- character()
  sol <- tryCatch(
    withCallingHandlers(
      solve_with_retry(record, mip, timeout, start),
      warning = function(w){
        messages <<- c(messages, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) failed_record(record, conditionMessage(e))
  )
  sol$row <- record$row
  sol$duration <- seconds_since(start)
  sol$warnings <- c(messages, sol$warnings)
  # the solver object uses a lot of memory and can not be sent between processes
  sol$lp <- NULL
  sol
}

solve_with_retry <- function(record, mip, timeout, start){
  mip$set_values(record$values, record$weight, add_noise = FALSE)
  sol <- mip$execute(timeout = timeout)

  # No solution may be due to numerical instability: try again with other settings, but within
  # the time limit for this record.
  time_left <- remaining_time(timeout, seconds_since(start))
  if (sol$solution || sol$outcome == "timeout" || time_left == 0){
    return(sol)
  }
  alternative <- alternative_solver(mip$solver, record$row)
  if (is.null(alternative)){
    return(sol)
  }
  original <- mip$solver
  on.exit(mip$solver <- original) # `mip` is also used for the next record
  mip$solver <- alternative
  mip$execute(timeout = time_left)
}

# The result of a record for which the solver, or the worker, gave an error
failed_record <- function(record, message){
  list(
    row      = record$row,
    solution = FALSE,
    outcome  = "error",
    s        = NA_integer_,
    adapt    = logical(),
    duration = NA_real_,
    warnings = paste0("Record ", record$row, ": ", message)
  )
}

# Write the problem of each record without a solution to a file, so it can be inspected.
dump_unsolved <- function(sols, records, mip){
  for (i in which(!vapply(sols, function(sol) sol$solution, TRUE))){
    record <- records[[i]]
    path <- file.path(tempdir(), paste0("no_solution_record_", record$row, ".mps"))
    is_written <- tryCatch({
      mip$set_values(record$values, record$weight, add_noise = FALSE)
      mip$write_lp(path, type = "mps")
      TRUE
    }, error = function(e) FALSE)
    if (is_written){
      warning("dumping lp problem for record ", record$row, " in '", path, "'", call. = FALSE)
    }
  }
}

# Combine the solutions of the invalid records into results for all records of `data`.
collect_solutions <- function(sols, data){
  N <- nrow(data)
  status <- integer(N)
  outcome <- rep("valid", N)
  duration <- numeric(N)
  solution <- rep(TRUE, N)
  adapt <- matrix(
    FALSE,
    nrow = N,
    ncol = ncol(data),
    dimnames = list(NULL, names(data))
  )

  for (sol in sols){
    for (message in sol$warnings){
      warning(message, call. = FALSE)
    }
    r <- sol$row
    adapt[r, names(sol$adapt)] <- sol$adapt
    duration[r] <- sol$duration
    solution[r] <- sol$solution
    status[r] <- sol$s
    outcome[r] <- sol$outcome
  }

  if (any(!solution)){
    warning(
      "For some records the procedure was unsuccessful, ",
      "please check the '$outcome' of the errorlocation, see `?errorlocation`.\n",
      "Records: ",
      paste0(which(!solution), collapse = ", "),
      call. = FALSE
    )
  }
  list(
    adapt    = adapt,
    status   = status,
    outcome  = outcome,
    duration = duration,
    solution = solution
  )
}
