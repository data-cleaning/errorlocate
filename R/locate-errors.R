#' Find errors in data
#'
#' Find out which fields in a data.frame are "faulty" using validation rules
#' This method returns found errors, according to the specified method `x`.
#' Use method [replace_errors()], to automatically remove these errors. Use
#' [base::set.seed()] beforehand to make the function call reproducible.
#'
#' Use an `Inf` `weight` specification to fixate variables that can not be changed.
#' See [expand_weights()] for more details.
#'
#' `locate_errors` uses lpSolveAPI to formulate and solves a mixed integer problem.
#' For details see the vignettes.
#' This solver has many options:  [lpSolveAPI::lp.control.options]. Noteworthy
#' options to be used are:
#'
#' - `break.at.value`: set this to minimum weight + 1 to improve speed.
#' - `presolve`: default for errorlocate is "rows". Set to "none" when you have
#' solutions where all variables are deemed wrong.
#'
#' `locate_errors` can be run on multiple cores using R package `parallel`.
#'
#'  - The easiest way to use the parallel option is to set `Ncpus` to the number of
#' desired cores, @seealso [parallel::detectCores()].
#'
#' - Alternatively one can create a cluster object ([parallel::makeCluster()])
#' and use `cl` to pass the cluster object.
#'
#' - Or set `cl` to an integer which results in [parallel::mclapply()], which only works
#' on non-windows.
#'
#' @param data data to be checked
#' @param x validation rules or errorlocalizer object to be used for finding
#' possible errors.
#' @param ref not supported (yet), gives an error when it is used.
#' @param weight `numeric` optional weight specification to be used in the
#' error localization (see [expand_weights()]).
#' @param ... optional parameters that are passed to [lpSolveAPI::lp.control()] (see details)
#' @param cl optional parallel / cluster.
#' @param Ncpus number of nodes to use. See details
#' @param timeout maximum number of seconds that is spent on a record, default 60. If time runs out
#' the best solution so far is used; when there is none, `$solution` is `FALSE` for that record. lpSolve
#' checks the time only now and then, so it can take slightly longer. Use `Inf` for no limit.
#' @return [errorlocation-class()] object describing the errors found.
#'
#' @example examples/locate_errors.R
#' @family error finding
#' @export
setGeneric("locate_errors", function( data, x, ..., cl = NULL
                                    , Ncpus = getOption("Ncpus", 1), timeout = 60
                                    ){
  standardGeneric("locate_errors")
})

#' @export
#' @rdname locate_errors
setMethod('locate_errors', signature = c("data.frame", "validator")
        , function(data, x, weight=NULL, ref=NULL, ..., cl = NULL
                   , Ncpus = getOption("Ncpus", 1), timeout=60){
  fh <- fh_localizer(x)
  locate_errors(data=data, fh, ref=ref, weight=weight, ..., cl = cl, Ncpus = Ncpus, timeout = timeout)
})


#' @export
#' @rdname locate_errors
setMethod('locate_errors', signature = c("data.frame", "ErrorLocalizer")
        , function(data, x, weight=NULL, ref=NULL, ..., cl = NULL
                  , Ncpus = getOption("Ncpus", 1), timeout=60){
  check_ref(ref)
  x$locate(data=data, weight=weight, ..., cl = cl, Ncpus = Ncpus, timeout=timeout)
})

check_ref <- function(ref){
  if (!is.null(ref)){
    stop("`ref` is not supported yet. Weights should be named: `weight = `.", call. = FALSE)
  }
}
