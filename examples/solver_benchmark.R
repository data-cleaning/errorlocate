# Benchmark for vignettes/solvers.Rmd. It takes a few minutes, so the vignette reads the result from
# vignettes/solver_benchmark.csv. Run it from the root of the package:
#
#   Rscript examples/solver_benchmark.R

library(errorlocate)
options(errorlocate.ncpus = 1)

TIMEOUT <- 10 # seconds per record
N_RECORDS <- 8

# A company with `k` departments. The amounts of a department add up, and so do the departments.
company_rules <- function(k){
  department <- function(i){
    gsub("#", i, fixed = TRUE, c(
      "turnover# == wages# + materials# + profit#",
      "wages# >= 0",
      "materials# >= 0",
      "wages# <= 0.7 * turnover#",
      "if (materials# > 0) turnover# >= 10"
    ))
  }
  rules <- c(
    unlist(lapply(seq_len(k), department)),
    paste("total ==", paste0("turnover", seq_len(k), collapse = " + ")),
    'size %in% c("small", "large")',
    paste('if (size == "small") total <=', 300 * k)
  )
  validator(.data = data.frame(rule = rules, name = paste0("r", seq_along(rules))))
}

# A valid record in which `n_errors` amounts are replaced
company_record <- function(k, n_errors){
  amounts <- lapply(seq_len(k), function(i){
    x <- c(wages = runif(1, 10, 100), materials = runif(1, 20, 100), profit = runif(1, 40, 100))
    x <- round(x)
    x <- c(x, turnover = sum(x))
    setNames(x, paste0(names(x), i))
  })
  x <- as.list(unlist(amounts))
  x$total <- sum(unlist(x[paste0("turnover", seq_len(k))]))
  for (v in sample(names(x), n_errors)){
    x[[v]] <- x[[v]] * sample(c(-1, 0.1, 10), 1) + sample(7, 1)
  }
  data.frame(x, size = "small")
}

run <- function(k, errors, solver){
  set.seed(k)
  n_errors <- if (errors == "few") 2 else max(2, k)
  data <- do.call(rbind, lapply(seq_len(N_RECORDS), function(i) company_record(k, n_errors)))
  set.seed(1)
  le <- suppressWarnings(locate_errors(data, company_rules(k), solver = solver, timeout = TIMEOUT))
  data.frame(
    variables = ncol(data),
    errors    = errors,
    solver    = solver,
    record    = seq_len(N_RECORDS),
    outcome   = le$outcome,
    weight    = le$weight,
    seconds   = round(le$duration, 4)
  )
}

jobs <- expand.grid(
  k = c(24, 16, 8, 4, 2, 1),
  errors = c("many", "few"),
  solver = c("lpsolve", "highs"),
  stringsAsFactors = FALSE
)
# fewer processes than cores, so they do not slow each other down
cores <- max(1, parallel::detectCores() - 3)
results <- parallel::mcmapply(
  run, jobs$k, jobs$errors, jobs$solver,
  SIMPLIFY = FALSE, mc.cores = cores, mc.preschedule = FALSE
)
results <- do.call(rbind, results)
results <- results[order(results$errors, results$variables, results$solver, results$record), ]
write.csv(results, "vignettes/solver_benchmark.csv", row.names = FALSE)
