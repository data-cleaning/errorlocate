rules <- validator(
  job %in% c("none", "student", "employed"),
  remote %in% c("yes", "no"),
  if (age < 16) job != "employed",
  if (job != "employed") remote == "no"
)
donors <- data.frame(
  age    = c(12, 35, 50),
  job    = c("student", "employed", "employed"),
  remote = c("no", "yes", "no"),
  region = c("n", "n", "s")
)
impute <- function(..., strata = NULL, rows = donors, min_donors = 1){
  d <- rbind(data.frame(..., stringsAsFactors = FALSE), rows)
  impute_donor(d, rules, strata = strata, min_donors = min_donors)
}
step <- function(x) attr(x, "imputation")$step

describe("impute_donor", {
  it("uses a donor with the same values (step 1)", {
    res <- impute(age = 35, job = NA, remote = "yes", region = "s")
    expect_equal(res$job[1], "employed")
    expect_equal(step(res), "1")
  })
  it("uses a donor with equivalent values (step 2a)", {
    res <- impute(age = 60, job = NA, remote = "yes", region = "s")
    expect_equal(res$job[1], "employed")
    expect_equal(step(res), "2a")
  })
  it("ignores variables that do not share a rule (step 2b)", {
    res <- impute(age = 60, job = "none", remote = NA, region = "s")
    expect_equal(step(impute(age = 60, job = "student", remote = NA, region = "s")), "2b")
    expect_equal(res$remote[1], "no")
  })
  it("draws suitable values (step 3), also outside the stratum (step 4)", {
    rows <- donors[2:3, ]
    # age 12: only "student" and "none" are possible, which these donors do not have
    expect_warning(
      res <- impute(age = 12, job = NA, remote = "no", region = "n", rows = rows),
      "No suitable values"
    )
    expect_true(is.na(res$job[1]))
    expect_true(is.na(step(res)))

    res <- impute(age = NA, job = "student", remote = "no", region = "s", strata = "region")
    expect_equal(step(res), "3")
    expect_equal(res$age[1], 50)

    res <- impute(age = 14, job = NA, remote = "no", region = "s", strata = "region")
    expect_equal(step(res), "4")
    expect_equal(res$job[1], "student")
  })
  it("combines existing values when no donor is suitable", {
    r <- validator(A %in% c("a", "b"), B %in% c("a", "b"), C %in% c("x", "y"), if (C == "y") A == B)
    d <- data.frame(A = c(NA, "a", "b"), B = c(NA, "b", "a"), C = c("y", "x", "x"))
    res <- impute_donor(d, r)
    expect_equal(res$A[1], res$B[1])
    expect_equal(step(res), "4")
  })
  it("takes all missing values from one donor in step 1 and 2", {
    r <- validator(A %in% letters, B %in% letters, C %in% letters)
    d <- data.frame(A = c(rep(NA, 50), letters), B = c(rep(NA, 50), rev(letters)), C = "a")
    res <- impute_donor(d, r)
    expect_true(all(step(res) == "1"))
    expect_equal(match(res$A, letters), 27 - match(res$B, letters))
  })
  it("uses `strata` and `min_donors`", {
    set.seed(1)
    rows <- donors[c(2, 2, 2, 3), ]
    rows$remote <- "yes"
    rows$age <- c(35, 35, 40, 50)
    many <- function(...){
      impute(age = rep(35, 30), job = NA, remote = "yes", region = "n", rows = rows, ...)
    }
    expect_true(all(step(many()) == "1"))
    expect_true(all(step(many(min_donors = 3)) == "2a"))
    expect_true(all(step(many(min_donors = 4, strata = "region")) == "3"))
  })
  it("keeps the other values, and the type of the data", {
    d <- rbind(donors, data.frame(age = 60, job = NA, remote = "yes", region = NA))
    d$job <- factor(d$job)
    d$extra <- c(NA, 1, 2, 3)
    res <- impute_donor(d, rules)
    expect_equal(levels(res$job), levels(d$job))
    attr(res, "imputation") <- NULL
    expect_equal(res[1:3, ], d[1:3, ])
    expect_equal(res$extra, d$extra)
    expect_true(is.na(res$region[4]))
  })
  it("does not use or repair records with errors", {
    bad <- data.frame(age = 12, job = "employed", remote = "no", region = "n")
    expect_warning(res <- impute_donor(rbind(bad, donors), rules), "replace_errors")
    expect_equal(res$job[1], "employed")
    expect_equal(nrow(attr(res, "imputation")), 0)

    # the observed values break a rule
    expect_warning(
      res <- impute(age = NA, job = "none", remote = "yes", region = "n"),
      "No suitable"
    )
    expect_true(is.na(res$age[1]))
  })
  it("works without missing values and without donors", {
    res <- impute_donor(donors, rules)
    attr(res, "imputation") <- NULL
    expect_equal(res, donors)
    d <- donors
    d$job <- NA_character_
    expect_warning(res <- impute_donor(d, rules), "3 record")
    expect_true(all(is.na(res$job)))
  })
  it("checks its input", {
    expect_error(impute_donor(donors, rules, strata = "country"), "'country'")
    expect_error(impute_donor(donors[-1], rules), "'age'")
    expect_error(impute_donor(donors, rules, min_donors = 0), "`min_donors` should be")
  })
})

describe("impute_donor with random rules", {
  skip_on_cran()
  it("always gives valid records", {
    set.seed(1)
    vars <- c("A", "B", "C", "D")
    categories <- c("a", "b", "c")
    grid <- expand.grid(setNames(rep(list(categories), 4), vars), stringsAsFactors = FALSE)
    for (i in 1:20){
      text <- replicate(4, {
        v <- sample(vars, 2)
        x <- sample(categories, 3, replace = TRUE)
        sprintf("if (%s == '%s') %s %%in%% c('%s', '%s')", v[1], x[1], v[2], x[2], x[3])
      })
      text <- c(text, sprintf("%s %%in%% c('a', 'b', 'c')", vars))
      r <- validator(.data = data.frame(rule = text, name = paste0("r", 1:8)))
      invalid <- find_invalid(grid, r)
      cleaned <- replace_errors(grid, r)
      if (length(invalid) == nrow(grid)) next

      res <- impute_donor(cleaned, r) # all valid records are donors, so there is always a solution
      expect_equal(find_invalid(res, r), integer())
      is_observed <- !is.na(cleaned)
      expect_equal(as.matrix(res)[is_observed], as.matrix(cleaned)[is_observed])
    }
  })
})
