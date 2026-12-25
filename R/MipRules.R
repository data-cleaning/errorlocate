#' Rules as a mixed integer problem
#'
#' `miprules()` translates rules made with [validate::validator()] into a mixed integer problem
#' (MIP). This is the internal engine of the package.
#'
#' Most users do not need it: use [locate_errors()] to find errors, and [inspect_mip()] to see how a
#' record is translated. Use `miprules()` if you want to do these steps yourself, for example to
#' solve many variations of a record.
#'
#' @section Steps:
#'
#' 1. `mip <- miprules(rules)` translates the rules.
#' 2. `mip$set_values(values, weights)` adds the values of a record, and their weights.
#' 3. `mip$execute()` solves the problem.
#'
#' @section Methods:
#'
#' - `$set_values(values, weights)` sets the values of a record and their weights. Both have the
#'   names of the variables. Without weights all variables have weight 1. Without values the record
#'   is removed.
#' - `$execute(timeout = 60, ...)` solves the problem within `timeout` seconds. Other arguments are
#'   options for the solver, see [solver_lpsolve()]. The result is a list with, among others:
#'     - `$errors`: which variables are wrong.
#'     - `$outcome`: how the search ended, see [errorlocation-class()].
#'     - `$values`: values of all variables in the problem, that satisfy the rules.
#' - `$is_infeasible()` is `TRUE` if there is no solution, `FALSE` if there is one and `NA` if this
#'   is not known. Before `$set_values()` it checks the rules only: `TRUE` means that they
#'   contradict each other.
#' - `$mip_rules()` gives the list of (in)equalities.
#' - `$to_lp()` gives the problem as an `lpSolveAPI` object.
#' - `$write_lp(filename, ...)` writes the problem to a file, see [lpSolveAPI::write.lp()].
#'
#' @family Mixed Integer Problem
#' @exportClass MipRules
#' @example ./examples/miprules.R
#' @export miprules
miprules <- setRefClass("MipRules",
   fields = list(
     rules         = "validator",
     objective     = "numeric",
     ._miprules    = "list",
     ._log_rules   = "list", # extra constraints for log transformed rules
     ._value_rules = "list",
     ._vars        = "character",
     ._vars_num    = "character",
     ._log_transform = "data.frame",
     ._values      = "ANY",
     solver        = "ANY"
   ),
   methods = list(
     initialize = function(rules = NULL, n = 10, solver = "lpsolve"){
       if (is.null(rules)){ return() } # needed for `$copy()`
       rules <<- rules
       ._values <<- list()
       solver <<- as_solver(solver)

       ._miprules <<- to_miprules(rules)
       ._vars <<- get_translatable_vars(rules)

       var_num <- lapply(._miprules, function(mr){
          names(mr$type)[mr$type == "double"]
       })
       var_num <- as.character(unique(unlist(var_num)))

       # extract log transformed variables
       ._log_transform <<- log_extract(var_num)

       # set log constraints
       ._log_rules <<- create_log_constraints(._log_transform)

       # make sure original variables are also in _vars_num
       ._vars_num <<- unique(c(._log_transform$num_vars, var_num))

     },
     mip_rules = function(){
       c(._miprules, ._log_rules, ._value_rules)
     },
     set_values = function(
       values,
       weights,
       add_noise = TRUE
     ){
       if (missing(values) || length(values) == 0){
         objective <<- numeric()
         ._values <<- list()
         ._value_rules <<- list()
         return(invisible())
       }

       missing_vars <- setdiff(._vars, names(values))
       if (length(missing_vars)){
          stop(
            "Missing variable(s): ",
            paste0("'", missing_vars, "'", collapse = ", "),
            ".",
            call. = FALSE
          )
       }

       if (missing(weights)){
         weights <- rep(1, length(values))
         names(weights) <- names(values)
       }

       # omitting vars that are not in rules...
       values <- values[._vars]
       ._values <<- values
       weights <- weights[._vars]

       ._value_rules <<- expect_values(values, weights)
       if (isTRUE(add_noise)){ # breaks ties between solutions of equal weight
         weights <- errorlocate::add_noise(weights)
       }
       objective <<- setNames(weights, paste0(".delta_", names(weights)))
     },
     update_log_constraints = function(data, n = 10){
       ._log_rules <<- create_log_constraints(
         ._log_transform,
         data = data,
         n = n
       )
     },
     to_lp = function(...){
       translate_mip_lp(mip_rules(), objective, ...)
     },
     problem = function(){
       mip_problem(mip_rules(), objective, observed = ._values)
     },
     write_lp = function(filename, ...){
       lpSolveAPI::write.lp(to_lp(), filename, ...)
     },
     execute = function(timeout = 60, ...){
       s <- solver
       s$options <- utils::modifyList(s$options, list(...))
       res <- solve_mip(s, problem(), timeout = timeout)

       # a variable is erroneous when its soft constraint is violated. Variables with an infinite
       # weight have no soft constraint
       delta <- names(objective)[is.finite(objective)]
       adapt <- setNames(res$values[delta] > 0.5, substring(delta, nchar(".delta_") + 1))
       # a missing value has no constraint either, but always has to be changed
       adapt[is.na(adapt)] <- TRUE

       list(
         s = res$status,
         outcome = res$outcome,
         solution = res$solution,
         values = res$values,
         lp = res$model,
         adapt = adapt,
         errors = adapt
       )
     },
     is_infeasible = function(){  # since we only check a subset of the rules,
       mr <- mip_rules()          # we can only detect infeasiblity, not feasiblity
       outcome <- solve_mip(solver, mip_problem(mr))$outcome
       switch(
         outcome,
         optimal    = ,
         feasible   = FALSE,
         infeasible = TRUE,
         NA         # unknown
       )
     },
     show = function(){
       cat("Mip rules object:\n")
       cat("   methods: '$to_lp()', '$execute', '$set_values()'\n")
       cat("   properties: '$mip_rules', '$objective', '$is_infeasible', '$rules'\n")
       cat("\n")
       cat("Generates the lp program (see ?inspect_mip) \n\n")
       print(to_lp())
     }
   )
)
