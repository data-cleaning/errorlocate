#' Replace errors with NA
#'
#' `replace_errors()` returns a copy of your data in which the errors are replaced with `NA`. All
#' other values stay the same.
#'
#' @section Two ways to use it:
#'
#' 1. `replace_errors(data, rules)` finds the errors and removes them in one step.
#' 2. `replace_errors(data, le)` removes the errors that you found earlier with
#'    `le <- locate_errors(data, rules)`.
#'
#' The second way lets you look at the errors before you remove them. It is also faster if you
#' already have the result, because finding the errors is the slow part.
#'
#' @section What was removed?:
#'
#' Use [errors_removed()] on the result to see which values were removed.
#'
#' If no solution was found for a record, *all* variables used in the rules can be marked as an
#' error, and these are replaced too. You will get a warning. In that case use the second way and
#' look at `le$outcome` first.
#'
#' @section What to do next:
#'
#' The new `NA` values can be filled in (imputed). For categorical data use [impute_donor()]: it takes
#' your rules into account. For numbers you can use the packages `deductive` and `simputation`. Check
#' the data again afterwards with [validate::confront()], because an imputed value can also break a
#' rule.
#'
#' @param data `data.frame` with the data to be checked.
#' @param x rules made with [validate::validator()], or the result of [locate_errors()].
#' @param ref not supported yet: gives an error when it is used.
#' @param ... passed on to [locate_errors()], e.g. `weight`, `timeout` or `solver`. Not used when
#' `x` is the result of [locate_errors()].
#' @param cl deprecated, use `Ncpus`, see [locate_errors()].
#' @param Ncpus number of processors to use, see [locate_errors()].
#' @param value only `"NA"` can be used: errors are replaced with `NA`. `"suggestion"` is not
#' supported yet.
#' @seealso [errorlocation-class()] for the description of the errors.
#' @return `data` in which the errors are replaced with `NA`.
#' @example ./examples/replace_errors.R
#' @family error finding
#' @export
setGeneric("replace_errors", function(
  data,
  x,
  ref=NULL, ...,
  cl = NULL,
  Ncpus = getOption("errorlocate.ncpus"),
  value = c("NA", "suggestion")
){
  standardGeneric("replace_errors")
})

#' @export
#' @rdname replace_errors
setMethod('replace_errors', c("data.frame", "validator"),
  function(
    data, x, ref=NULL, ..., cl = NULL,
    Ncpus = getOption("errorlocate.ncpus"),
    value = c("NA", "suggestion")
  ){
    check_ref(ref)
    check_value(value)
    fh <- fh_localizer(x)
    replace_errors(data, fh, ..., cl = cl, Ncpus = Ncpus)
  }
)

#' @export
#' @rdname replace_errors
setMethod('replace_errors', c("data.frame", "ErrorLocalizer"),
  function(
    data, x,
    ref = NULL,
    ...,
    cl = NULL,
    Ncpus = getOption("errorlocate.ncpus"),
    value = c("NA", "suggestion")
  ){
    check_ref(ref)
    check_value(value)
    el <- locate_errors(data, x, ..., cl = cl, Ncpus = Ncpus)
    replace_errors(data, el)
  }
)

#' @export
#' @rdname replace_errors
setMethod('replace_errors', c("data.frame", "errorlocation"),
  function(
    data, x,
    ref = NULL, ...,
    cl = NULL,  # not used...
    Ncpus = NULL,  # not used
    value = c("NA", "suggestion")
  ){
      check_ref(ref)
      check_value(value)
      is.na(data) <- values(x, na_as_error = TRUE)
      attr(data,"errorlocation") <- x
      data
  }
)

check_value <- function(value){
  if (match.arg(value, c("NA", "suggestion")) == "suggestion"){
    stop("value = \"suggestion\" is not supported yet, use \"NA\".", call. = FALSE)
  }
}
