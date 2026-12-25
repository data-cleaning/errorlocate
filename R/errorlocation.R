#' The result of locating errors
#'
#' An `errorlocation` object describes which values are wrong according to [locate_errors()]. You do
#' not create it yourself: it is the result of [locate_errors()] and [errors_removed()].
#'
#' @section What can you do with it?:
#'
#' With `le <- locate_errors(data, rules)`:
#'
#' - `print(le)` shows the number of errors and missing values.
#' - `summary(le)` counts the errors per variable and the number of errors per record.
#' - `le$errors` or `values(le)` is a matrix with the errors.
#' - `values(le, na_as_error = TRUE)` is the same, but missing values are marked as errors.
#' - `as.data.frame(le)` gives the errors as a `data.frame`.
#' - `replace_errors(data, le)` removes the errors from the data.
#'
#' @section Fields:
#'
#' These all have one row or element for each record of the data:
#'
#' - `$errors`: `matrix` with the same rows and columns as the data. `TRUE` is an error, `FALSE` is
#'   no error and `NA` means that the value was already missing in the data.
#' - `$weight`: the total weight of the errors. It is 0 for a valid record. For an invalid record it
#'   includes the weight of its missing values.
#' - `$outcome`: how the search for errors ended, see below.
#' - `$duration`: the number of seconds that was needed.
#' - `$status`: the code returned by the solver. Most users should look at `$outcome`, because the
#'   meaning of this code depends on the solver. For lpSolve see [lpSolveAPI::solve.lpExtPtr()].
#'
#' @section What does the outcome mean?:
#'
#' Errors were found, or there are none:
#'
#' - `"valid"`: the record satisfies all rules.
#' - `"optimal"`: the best solution was found.
#' - `"feasible"`: a solution was found, but there may be a better one. Usually the time limit was
#'   reached: try a higher `timeout` or another solver.
#'
#' No solution was found. Do not use `$errors` for these records, because all variables used in the
#' rules can be marked:
#'
#' - `"infeasible"`: no change of the values can satisfy all rules. The rules may contradict each
#'   other, or too many variables have weight `Inf`.
#' - `"timeout"`: the time limit was reached: try a higher `timeout` or another solver.
#' - `"error"`: the solver failed, for example because of very large and very small numbers in one
#'   record. Try another solver, or change the unit of some variables, e.g. from euros to thousands
#'   of euros.
#'
#' @exportClass errorlocation
#' @family error finding
#' @rdname errorlocation
create_errorlocation <- setRefClass('errorlocation',
  fields=list(
    ._call = 'call',
    ._values = 'matrix',
    ._weight = 'numeric',
    ._status = 'integer',
    ._outcome = 'character',
    ._solution = 'logical',
    ._duration = 'numeric',
    ._suggestion = 'list',
    errors = function(){
      ._values
    },
    weight = function(){
      ._weight
    },
    status = function(){
      ._status
    },
    outcome = function(){
      ._outcome
    },
    duration = function(){
      ._duration
    }
  ),
  methods=list(
    initialize = function(
      values=matrix(),
      status=integer(),
      weight= rep(1, NROW(values)),
      suggestion=list(),
      duration=numeric(),
      solution = logical(),
      outcome = character()
    ){
      ._call <<- sys.call(-7)
      ._values <<- values
      ._status <<- status
      ._outcome <<- outcome
      ._duration <<- duration
      ._weight <<- weight
      ._suggestion <<- suggestion
      ._solution <<- solution
    },
    show = function() {
      cat("call: ", deparse(._call), "\n")
      cat("located ", length(which(._values)), " error(s).\n")
      cat("located ", sum(is.na(._values)), " missing value(s).\n")
      n_fail <- sum(!._solution)
      if (n_fail > 0){
        cat("Failed to find a solution for ", n_fail, "record(s).\n")
      }
      n_feasible <- sum(._outcome == "feasible")
      if (n_feasible > 0){
        cat("For ", n_feasible, "record(s) there may be a better solution, see '$outcome'.\n")
      }
      cat("Use 'summary', 'values', '$errors' or '$weight', to explore and retrieve the errors.")
    }
  )
)

setMethod("values", "errorlocation", function(x, na_as_error = FALSE, ...){
  values <- x$._values
  if (isTRUE(na_as_error)){
    values[is.na(values)] <- TRUE
  }
  values
})

#' @method as.data.frame errorlocation
#' @export
as.data.frame.errorlocation <- function(x, row.names = NULL, optional = FALSE, ...){
  as.data.frame(x$._values, row.names = row.names, optional = optional, ...)
}

summary.errorlocation <- function(object, ...){
  errors <- values(object)
  variable <- data.frame (
    name = colnames(errors),
    errors = colSums(errors, na.rm=TRUE),
    missing = colSums(is.na(errors)),
    stringsAsFactors = FALSE,
    row.names = NULL
  )

  variable <- variable[order(variable$errors, decreasing = TRUE),]
  structure(
    list(
      variable = variable,
      record_errors = table("errors" = rowSums(errors, na.rm = TRUE)),
      record_missing = table("missing" = rowSums(is.na(errors)))
    ),
    class="summary.errorlocation"
  )
}

#' @export
print.summary.errorlocation <- function(x, ...){
  cat("Variable:\n")
  print(x$variable)
  cat("Errors per record:\n")
  print(as.data.frame(x$record_errors, responseName="records"))
}

setMethod("summary", "errorlocation", summary.errorlocation)

#' See which errors were removed
#'
#' [replace_errors()] stores the errors that it removed together with the data. `errors_removed()`
#' retrieves them.
#'
#' Use it directly on the result of [replace_errors()]. The information can be lost when you change
#' the data afterwards, for example when you select rows.
#'
#' @param x `data.frame`, the result of [replace_errors()].
#' @param ... not used
#' @return an [errorlocation-class()] object, or `NULL` if `x` is not the result of
#' [replace_errors()].
#' @example ./examples/errors_removed.R
#' @family error finding
#' @export
errors_removed <- function(x, ...){
  attr(x, "errorlocation")
}
