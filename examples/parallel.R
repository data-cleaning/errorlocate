# Compares sequential and parallel processing. Run it with the installed package:
#
#   Rscript examples/parallel.R

library(errorlocate)

N <- 5000
N_WORKERS <- 4

rules <- validator(
  profit + cost == turnover,
  cost >= 0.6 * turnover, # cost should be at least 60% of turnover
  turnover >= 0           # cannot be negative
)

# Demo data in which each record is invalid
set.seed(1)
turnover <- round(rlnorm(N, log(2e5)))
cost <- round(runif(N, min = 0.6, max = 1.1) * turnover)
profit <- turnover - cost + round(rnorm(N, 10))
data <- data.frame(profit, cost, turnover)

elapsed <- function(...){
  set.seed(1)
  system.time(locate_errors(data, rules, ...))[["elapsed"]]
}

# 1. One processor
sequential <- elapsed(Ncpus = 1)

# 2. Start workers for one call
one_call <- elapsed(Ncpus = N_WORKERS)

# 3. Workers that are used for several calls
mirai::daemons(N_WORKERS)
first <- elapsed()
second <- elapsed()
mirai::daemons(0)

print(data.frame(
  method  = c("sequential", "Ncpus", "daemons, first call", "daemons, second call"),
  seconds = c(sequential, one_call, first, second)
))
