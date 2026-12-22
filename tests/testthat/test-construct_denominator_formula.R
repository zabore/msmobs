vars <- list(
  treatment = "treatment",
  baseline = c("age", "comorbidity"),
  tv_conf = "L"
)

test_that("initial treatment formulas contain no treatment history", {
  for (history in c("full", "previous")) {
    f <- construct_denominator_formula(vars, 1L, history)

    expect_s3_class(f, "formula")
    expect_identical(
      attr(terms(f), "term.labels"),
      c("age", "comorbidity", "L")
    )
  }
})

test_that("full treatment history includes all preceding assignments", {
  f <- construct_denominator_formula(vars, 2L, "full")

  expect_identical(
    attr(terms(f), "term.labels"),
    c("age", "comorbidity", "L", ".prior_treatment1")
  )

  f <- construct_denominator_formula(vars, 3L, "full")

  expect_identical(
    attr(terms(f), "term.labels"),
    c(
      "age",
      "comorbidity",
      "L",
      ".prior_treatment1",
      ".prior_treatment2"
    )
  )
})

test_that("previous treatment history includes only the preceding assignment", {
  for (k in 2:3) {
    f <- construct_denominator_formula(vars, k, "previous")

    expect_identical(
      attr(terms(f), "term.labels"),
      c("age", "comorbidity", "L", ".prior_treatment")
    )
  }
})

test_that("full treatment history accommodates additional treatment lines", {
  f <- construct_denominator_formula(vars, 5L, "full")

  expect_identical(
    attr(terms(f), "term.labels"),
    c(
      "age",
      "comorbidity",
      "L",
      paste0(".prior_treatment", 1:4)
    )
  )
})

test_that("time-varying confounder is omitted when not specified", {
  v <- vars
  v$tv_conf <- NULL

  f <- construct_denominator_formula(v, 1L, "full")

  expect_identical(
    attr(terms(f), "term.labels"),
    c("age", "comorbidity")
  )

  f <- construct_denominator_formula(v, 3L, "full")

  expect_identical(
    attr(terms(f), "term.labels"),
    c(
      "age",
      "comorbidity",
      ".prior_treatment1",
      ".prior_treatment2"
    )
  )

  f <- construct_denominator_formula(v, 3L, "previous")

  expect_identical(
    attr(terms(f), "term.labels"),
    c("age", "comorbidity", ".prior_treatment")
  )
})

test_that("user-specified treatment column is the formula response", {
  v <- vars
  v$treatment <- "therapy"

  f <- construct_denominator_formula(v, 1L, "full")

  expect_identical(f[[2L]], as.name("therapy"))
})

test_that("a single baseline covariate is supported", {
  v <- vars
  v$baseline <- "age"
  v$tv_conf <- NULL

  f <- construct_denominator_formula(v, 1L, "full")

  expect_identical(
    attr(terms(f), "term.labels"),
    "age"
  )
})

test_that("denominator formulas always include an intercept", {
  for (history in c("full", "previous")) {
    for (k in 1:3) {
      f <- construct_denominator_formula(vars, k, history)

      expect_identical(attr(terms(f), "intercept"), 1L)
    }
  }
})
