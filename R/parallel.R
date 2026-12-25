# Solving the records, sequentially or in parallel.
#
# The records are independent, so they can be divided over other R processes ("workers"):
#
# 1. The main process prepares everything, including the random noise. So the result does not depend
#    on the number of workers.
# 2. Each worker gets the rules once: these are large, so sending them for each record is slow.
# 3. A worker that is free gets the next record, so a slow record does not hold up the others.

# Compute profile for the workers that we start, so workers that are started by the user are not
# changed.
MIRAI_PROFILE <- "errorlocate"

# Solve all records, returns a list with the result of `solve_record()` for each record.
#
# - `Ncpus = NULL`: use the workers that are started with `mirai::daemons()`, if any.
# - `Ncpus = 1`   : sequential
# - `Ncpus > 1`   : start workers for these records
# - `cl`          : deprecated, a cluster or a number of forked processes
solve_records <- function(records, mip, timeout, cl = NULL, Ncpus = NULL){
  Ncpus <- check_ncpus(Ncpus)
  if (!is.null(cl)){
    warning(
      "Argument `cl` is deprecated: use `Ncpus` or start workers with `mirai::daemons()`. ",
      "See `?locate_errors`.",
      call. = FALSE
    )
    return(solve_on_cluster(records, mip, timeout, cl))
  }

  if (is.null(Ncpus)){
    if (length(records) > 1 && has_daemons()){
      return(solve_on_daemons(records, mip, timeout))
    }
    Ncpus <- 1
  }
  Ncpus <- min(Ncpus, length(records))
  if (Ncpus <= 1){
    return(solve_sequential(records, mip, timeout))
  }

  # starting workers changes the random seed of this process
  seed <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (!is.null(seed)){
    on.exit(assign(".Random.seed", seed, envir = globalenv()))
  }

  if (!has_mirai()){
    message("Install package `mirai` for better parallel processing.")
    cl <- parallel::makeCluster(Ncpus, setup_strategy = "sequential")
    on.exit(parallel::stopCluster(cl), add = TRUE)
    return(solve_on_cluster(records, mip, timeout, cl))
  }

  mirai::daemons(Ncpus, .compute = MIRAI_PROFILE)
  on.exit(mirai::daemons(0, .compute = MIRAI_PROFILE), add = TRUE)
  solve_on_daemons(records, mip, timeout, n = Ncpus, profile = MIRAI_PROFILE)
}

check_ncpus <- function(Ncpus){
  if (is.null(Ncpus)){
    return(NULL)
  }
  if (!is.numeric(Ncpus) || length(Ncpus) != 1 || is.na(Ncpus) || Ncpus < 1){
    stop("`Ncpus` should be a number of processors: 1 or more.", call. = FALSE)
  }
  floor(Ncpus)
}

# `everywhere(.min = )` was added in version 2.5.1
has_mirai <- function(){
  requireNamespace("mirai", quietly = TRUE) && utils::packageVersion("mirai") >= "2.5.1"
}

# Did the user start workers? Without loading `mirai`: if it is not loaded, there are none.
has_daemons <- function(){
  isNamespaceLoaded("mirai") && has_mirai() && mirai::daemons_set()
}

solve_sequential <- function(records, mip, timeout){
  progress <- progress_bar(length(records))
  on.exit(progress$close())

  lapply(seq_along(records), function(i){
    sol <- solve_record(records[[i]], mip = mip, timeout = timeout)
    progress$update(i)
    sol
  })
}

# Solve the records on the workers of a mirai compute profile, `n` is the number of workers to wait
# for.
solve_on_daemons <- function(records, mip, timeout, n = 1, profile = NULL){
  send_job(mip, timeout, n, profile)
  on.exit(mirai::everywhere(
    clear_worker_job(),
    .args = list(clear_worker_job = clear_worker_job),
    .compute = profile
  ))

  tasks <- mirai::mirai_map(records, solve_worker_record, .compute = profile)
  # does nothing for tasks that are done, but it is needed after an interrupt or a crash
  on.exit(mirai::stop_mirai(tasks), add = TRUE, after = FALSE)

  wait_for_tasks(tasks, profile)
  mirai::stop_mirai(tasks)

  Map(function(sol, record){
    if (mirai::is_error_value(sol)){
      return(failed_record(record, worker_error(sol)))
    }
    if (is.null(sol)){ # a worker that was started later does not have the rules
      sol <- solve_record(record, mip = mip, timeout = timeout)
    }
    sol
  }, tasks[], records)
}

# Send the rules and settings to each worker.
send_job <- function(mip, timeout, n, profile){
  version <- as.character(utils::packageVersion("errorlocate"))
  job <- mirai::everywhere(
    {
      worker_version <- as.character(utils::packageVersion("errorlocate"))
      if (worker_version == version){
        set_worker_job(mip = mip, timeout = timeout)
      }
      worker_version
    },
    .args = list(
      set_worker_job = set_worker_job,
      mip = mip, timeout = timeout, version = version
    ),
    .min = n,
    .compute = profile
  )
  for (worker_version in job[]){
    if (mirai::is_error_value(worker_version)){
      stop("Can not use `errorlocate` on a worker: ", worker_error(worker_version), call. = FALSE)
    }
    if (worker_version != version){
      stop(
        "The workers use version ", worker_version, " of `errorlocate`, but this session uses ",
        version, ". Install the same version, or use `Ncpus = 1`.",
        call. = FALSE
      )
    }
  }
}

# `mirai` waits forever if all workers have crashed, so check that there are still workers.
wait_for_tasks <- function(tasks, profile){
  progress <- progress_bar(length(tasks))
  on.exit(progress$close())

  pause <- 0.001
  last_check <- Sys.time()
  while (mirai::unresolved(tasks)){
    Sys.sleep(pause)
    pause <- min(1.5 * pause, 0.05)
    if (seconds_since(last_check) > 1){
      if (mirai::status(.compute = profile)$connections == 0){
        break
      }
      progress$update(sum(!vapply(tasks, mirai::unresolved, TRUE)))
      last_check <- Sys.time()
    }
  }
  invisible()
}

worker_error <- function(e){
  if (mirai::is_mirai_error(e)){
    return(attr(e, "message"))
  }
  # an error code, e.g. because the process stopped
  paste0("the worker stopped (", mirai::nextcode(unclass(e)), ")")
}

# Deprecated: `cl` is a number (forking) or a cluster of package `parallel`.
solve_on_cluster <- function(records, mip, timeout, cl){
  if (is.numeric(cl)){
    return(parallel::mclapply(records, solve_record, mip = mip, timeout = timeout, mc.cores = cl))
  }
  if (!inherits(cl, "cluster")){
    stop("`cl` should be a number or a cluster, see `parallel::makeCluster()`.", call. = FALSE)
  }
  parallel::clusterCall(cl, set_worker_job, mip = mip, timeout = timeout)
  on.exit(parallel::clusterCall(cl, clear_worker_job))
  parallel::parLapplyLB(cl, records, solve_worker_record, chunk.size = 1)
}

# On a worker ------------------------------------------------------------------

# The mip object and settings, used for all records that this worker solves
worker <- new.env(parent = emptyenv())

set_worker_job <- function(...){
  worker$job <- list(...)
  invisible()
}

clear_worker_job <- function(){
  worker$job <- NULL
  invisible()
}

# NULL if this worker does not have a job
solve_worker_record <- function(record){
  if (is.null(worker$job)){
    return(NULL)
  }
  do.call(solve_record, c(list(record), worker$job))
}

# Progress ---------------------------------------------------------------------

# A progress bar in an interactive session, otherwise it does nothing.
progress_bar <- function(n){
  if (!interactive() || n == 0){
    return(list(update = function(i) NULL, close = function() NULL))
  }
  pb <- utils::txtProgressBar(min = 0, max = n, style = 3)
  last_update <- Sys.time()
  list(
    update = function(i){
      # updating is slow, so once a second is enough
      if (seconds_since(last_update) > 1 || i == n){
        utils::setTxtProgressBar(pb, i)
        last_update <<- Sys.time()
      }
    },
    close = function() close(pb)
  )
}
