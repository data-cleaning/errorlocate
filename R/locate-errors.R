#' Find errors in data
#'
#' `locate_errors()` checks each record (row) of your data with a set of rules. If a record breaks a
#' rule, it searches for the values that are most likely wrong. Your data is not changed: use
#' [replace_errors()] to remove the errors.
#'
#' @section How are the errors chosen?:
#'
#' For each invalid record `locate_errors()` searches for the smallest set of values that has to
#' change to satisfy all rules. If you supply weights, it searches for the set with the lowest total
#' weight.
#'
#' An error is therefore a *suggestion*: the most likely explanation given your rules and weights.
#' More and better rules give better suggestions. Variables that are not used in any rule are never
#' marked as an error.
#'
#' @section Reading the result:
#'
#' The result is an [errorlocation-class()] object, say `le`:
#'
#' - `summary(le)` counts the errors per variable and per record.
#' - `le$errors` has a row for each record and a column for each variable. `TRUE` is an error,
#'   `FALSE` is no error and `NA` means that the value was already missing.
#' - `le$outcome` tells how the search ended for each record. Check this when you get a warning: if
#'   no solution was found, *all* variables used in the rules can be marked as an error.
#'
#' @section Which variables do you trust?:
#'
#' By default all variables are equally likely to be wrong. With `weight` you can change that:
#'
#' - `weight = c(age = 2, income = 1)`: `age` is more reliable, so `income` is marked first.
#' - `weight = c(age = Inf)`: `age` is certainly correct and is never marked.
#' - `weight = derive_hierarchical_weights(rules, c(age = 2))`: `age` is only marked if there is no
#'   other solution, see [derive_hierarchical_weights()].
#'
#' Variables that you do not mention have weight 1. See [expand_weights()] for other possibilities,
#' such as different weights per record.
#'
#' @section Getting the same result each time:
#'
#' Sometimes there are several solutions that are equally good. For example, if `profit + cost` is
#' not equal to `turnover` and there are no other rules, each of the three can be wrong.
#' `locate_errors()` then chooses one at random.
#'
#' Use [base::set.seed()] before calling `locate_errors()` to get the same choice each time. The
#' result does not depend on the number of processors.
#'
#' @section When it takes too long:
#'
#' The time needed increases with the number of connected rules and with the number of errors in a
#' record. You can:
#'
#' - use several processors, e.g. `Ncpus = 4`, see the next section.
#' - try another solver: `solver = "highs"`, see [solver_lpsolve()].
#' - set a lower `timeout`. The best solution found so far is then used, but there may be a better
#'   one.
#'
#' `le$duration` contains the number of seconds for each record.
#'
#' @section Using several processors:
#'
#' The records can be divided over several R processes, called workers. This needs package `mirai`:
#' `install.packages("mirai")`. There are two ways:
#'
#' - `locate_errors(data, rules, Ncpus = 4)` starts 4 workers and stops them afterwards. This is the
#'   easiest way.
#' - `mirai::daemons(4)` starts workers that you can use for several calls. `locate_errors()` uses
#'   them automatically. Stop them with `mirai::daemons(0)`. The workers can also be on other
#'   computers, see `?mirai::daemons`.
#'
#' Starting workers takes about a second, so it only pays off when one processor needs more than a few
#' seconds. The workers need the same version of `errorlocate` as your session.
#'
#' The result is the same for each number of workers. If a worker fails for a record, the other
#' records are still processed. The failed record gets the outcome `"error"`, with a warning.
#'
#' @param data `data.frame` with the data to be checked.
#' @param x rules made with [validate::validator()]. Linear, categorical and conditional rules can
#' be used, see [is_linear()] for an explanation. Advanced: an `ErrorLocalizer` object.
#' @param weight optional, how much you trust each variable, e.g. `c(age = 2, income = 1)`. See
#' section "Which variables do you trust?" and [expand_weights()].
#' @param ref not supported yet: gives an error when it is used.
#' @param ... advanced settings: `add_noise = FALSE` switches off the random choice between equally
#' good solutions. Setting lpSolve options here is deprecated, use `solver = solver_lpsolve(...)`.
#' @param cl deprecated, use `Ncpus` or `mirai::daemons()`. A cluster made with
#' [parallel::makeCluster()], or a number of processes for [parallel::mclapply()].
#' @param Ncpus number of processors to use. By default the workers that you started with
#' `mirai::daemons()` are used, and otherwise one processor. Use `options(errorlocate.ncpus = 4)` to
#' change the default. See section "Using several processors".
#' @param timeout maximum number of seconds for one record, default 60. Use `Inf` for no limit.
#' lpSolve checks the time only now and then, so it can take slightly longer.
#' @param solver the solver to use: `"lpsolve"` (default), `"highs"`, or a solver with options, see
#' [solver_lpsolve()]. For most data the default is fine.
#' @return an [errorlocation-class()] object that describes the errors.
#'
#' @seealso `vignette("errorlocate", package = "errorlocate")` for an introduction,
#' [parallel::detectCores()] for the number of processors of your computer.
#' @example examples/locate_errors.R
#' @family error finding
#' @export
setGeneric("locate_errors", function(
  data, x, ..., cl = NULL,
  Ncpus = getOption("errorlocate.ncpus"), timeout = 60,
  solver = "lpsolve"
){
  standardGeneric("locate_errors")
})

#' @export
#' @rdname locate_errors
setMethod('locate_errors', signature = c("data.frame", "validator"),
  function(
    data, x, weight=NULL, ref=NULL, ..., cl = NULL,
    Ncpus = getOption("errorlocate.ncpus"), timeout=60,
    solver = "lpsolve"
  ){
    fh <- fh_localizer(x)
    locate_errors(
      data=data, fh, ref=ref, weight=weight, ...,
      cl = cl, Ncpus = Ncpus, timeout = timeout, solver = solver
    )
  }
)


#' @export
#' @rdname locate_errors
setMethod('locate_errors', signature = c("data.frame", "ErrorLocalizer"),
  function(
    data, x, weight=NULL, ref=NULL, ..., cl = NULL,
    Ncpus = getOption("errorlocate.ncpus"), timeout=60,
    solver = "lpsolve"
  ){
    check_ref(ref)
    x$locate(
      data=data, weight=weight, ...,
      cl = cl, Ncpus = Ncpus, timeout=timeout, solver = solver
    )
  }
)

# weights used to be accepted by accident on the position of `ref`
check_ref <- function(ref){
  if (!is.null(ref)){
    stop("`ref` is not supported yet. Weights should be named: `weight = `.", call. = FALSE)
  }
}
