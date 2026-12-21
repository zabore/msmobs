dat <- data.frame(
  .line = rep(1:3, each = 30),
  treatment = factor(
    rep(rep(c("A", "B", "C"), each = 10), times = 3)
  )
)

vars <- list(treatment = "treatment")

test_that("adequately represented treatment groups are accepted", {
  expect_no_warning(
    validate_treatment_data(dat, vars)
  )
})

test_that("missing reference treatment groups are rejected", {
  d <- dat[!(dat$.line == 2 & dat$treatment == "A"), ]

  expect_error(
    validate_treatment_data(d, vars),
    "Line 2, treatment A"
  )
})

test_that("missing nonreference treatment groups are rejected", {
  d <- dat[!(dat$.line == 3 & dat$treatment == "C"), ]

  expect_error(
    validate_treatment_data(d, vars),
    "Line 3, treatment C"
  )
})

test_that("unused treatment factor levels are rejected", {
  d <- dat[dat$treatment != "C", ]

  expect_error(
    validate_treatment_data(d, vars),
    "Every treatment category must be represented"
  )
})

test_that("sparse treatment groups generate warnings", {
  d <- dat[-which(dat$.line == 2 & dat$treatment == "B")[1L], ]

  expect_warning(
    validate_treatment_data(d, vars),
    "Line 2, treatment B: 9 patients"
  )
})

test_that("multiple sparse treatment groups are reported together", {
  remove <- c(
    which(dat$.line == 2 & dat$treatment == "A")[1:2],
    which(dat$.line == 3 & dat$treatment == "C")[1:4]
  )

  d <- dat[-remove, ]

  expect_warning(
    validate_treatment_data(d, vars),
    "Line 2, treatment A: 8 patients\\n  Line 3, treatment C: 6 patients"
  )
})

test_that("single-line treatment data are supported", {
  d <- dat[dat$.line == 1, ]

  expect_no_warning(
    validate_treatment_data(d, vars)
  )
})

test_that("binary treatment data are supported", {
  d <- dat[dat$treatment != "C", ]
  d$treatment <- droplevels(d$treatment)

  expect_no_warning(
    validate_treatment_data(d, vars)
  )
})

test_that("user-specified treatment column names are respected", {
  d <- dat
  names(d)[names(d) == "treatment"] <- "therapy"

  expect_no_warning(
    validate_treatment_data(
      d,
      vars = list(treatment = "therapy")
    )
  )
})
