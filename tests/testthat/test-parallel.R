rules <- validator(a + b == total)
d <- data.frame(a = rep(1, 20), b = 1, total = 1)

locate <- function(...){
  set.seed(1)
  locate_errors(d, rules, ...)
}

# workers load the installed version, which may differ from the source that is tested
skip_if_not_same_version <- function(){
  is_installed <- file.exists(system.file("Meta", "package.rds", package = "errorlocate"))
  skip_if_not(is_installed, "workers load the installed version")
}

describe("Ncpus", {
  it("is checked", {
    expect_error(locate(Ncpus = 0), "`Ncpus` should be")
    expect_error(locate(Ncpus = "a"), "`Ncpus` should be")
    expect_error(locate(Ncpus = c(1, 2)), "`Ncpus` should be")
  })
  it("has its own option", {
    withr::local_options(Ncpus = -1, errorlocate.ncpus = 1)
    expect_silent(locate()) # `Ncpus` is an option of `install.packages()`
    withr::local_options(errorlocate.ncpus = -1)
    expect_error(locate(), "`Ncpus` should be")
  })
  it("does not start more workers than records", {
    expect_equal(nrow(locate_errors(d[1, ], rules, Ncpus = 2)$errors), 1)
  })
})

describe("workers started by this package", {
  it("give the same result, and leave the random seed as it was", {
    skip_on_cran()
    skip_if_not_installed("mirai", "2.5.1")
    skip_if_not_same_version()
    twice <- function(...){
      first <- locate(...)
      second <- locate_errors(d, rules, ...)
      list(first$errors, second$errors, first$outcome, runif(1))
    }
    expect_identical(twice(Ncpus = 2), twice(Ncpus = 1))
    expect_false(mirai::daemons_set(MIRAI_PROFILE))
  })
  it("can use a cluster without mirai", {
    skip_on_cran()
    skip_if_not_same_version()
    local_mocked_bindings(has_mirai = function() FALSE)
    expect_message(le <- locate(Ncpus = 2), "Install package `mirai`")
    expect_identical(le$errors, locate()$errors)
  })
})

describe("workers started by the user", {
  # `sync`: the tasks are done in this process, so this also tests the source
  local_daemons <- function(frame = parent.frame()){
    mirai::daemons(sync = TRUE)
    withr::defer(mirai::daemons(0), envir = frame)
  }

  it("are used by default", {
    skip_if_not_installed("mirai", "2.5.1")
    expected <- locate()
    local_daemons()
    withr::local_options(errorlocate.ncpus = NULL)
    used <- 0
    solve <- solve_on_daemons
    local_mocked_bindings(solve_on_daemons = function(...){
      used <<- used + 1
      solve(...)
    })
    expect_identical(locate()$errors, expected$errors)
    expect_equal(used, 1)
    locate(Ncpus = 1)
    expect_equal(used, 1)
    expect_true(mirai::daemons_set())
    expect_null(worker$job)
  })

  it("may start after the rules are sent", {
    skip_if_not_installed("mirai", "2.5.1")
    expected <- locate()
    local_daemons()
    local_mocked_bindings(send_job = function(...) NULL)
    expect_identical(locate(Ncpus = NULL)$errors, expected$errors)
  })

  it("give the same warnings", {
    skip_if_not_installed("mirai", "2.5.1")
    impossible <- validator(a > 1, a < 0)
    messages <- function(){
      x <- capture_warnings(locate_errors(d[1:2, ], impossible, Ncpus = NULL))
      gsub("\\s+", " ", x)
    }
    expected <- messages()
    expect_match(expected, "dumping lp problem for record 2", all = FALSE)
    local_daemons()
    expect_equal(messages(), expected)
  })
})

describe("a record that fails", {
  mip <- miprules(rules)
  good <- list(
    row    = 1,
    values = list(a = 1, b = 1, total = 1),
    weight = c(a = 1, b = 1.1, total = 1.2)
  )
  bad <- list(row = 2, values = list(a = 1), weight = c(a = 1))

  it("does not stop the others", {
    sols <- solve_records(list(bad, good), mip, timeout = 60)
    expect_equal(sols[[1]]$outcome, "error")
    expect_match(sols[[1]]$warnings, "Record 2: Missing variable")
    expect_equal(sols[[2]]$outcome, "optimal")
  })

  it("is reported when all workers have stopped", {
    skip_on_cran()
    skip_if_not_installed("mirai", "2.5.1")
    mirai::daemons(1, .compute = "test")
    withr::defer(mirai::daemons(0, .compute = "test"))
    tasks <- mirai::mirai_map(1:3, function(i) if (i == 2) quit("no") else i, .compute = "test")
    wait_for_tasks(tasks, "test") # does not wait forever
    mirai::stop_mirai(tasks)
    sols <- tasks[]
    expect_equal(sols[[1]], 1)
    expect_true(mirai::is_error_value(sols[[3]]))
    expect_match(worker_error(sols[[2]]), "the worker stopped")
  })
})

describe("argument cl", {
  it("still works, with a warning", {
    skip_on_os("windows")
    expect_warning(le <- locate(cl = 2), "`cl` is deprecated")
    expect_identical(le$errors, locate()$errors)
  })
  it("accepts a cluster", {
    skip_on_cran()
    skip_if_not_same_version()
    cl <- parallel::makeCluster(2)
    withr::defer(parallel::stopCluster(cl))
    expect_warning(le <- locate(cl = cl), "`cl` is deprecated")
    expect_identical(le$errors, locate()$errors)
  })
})
