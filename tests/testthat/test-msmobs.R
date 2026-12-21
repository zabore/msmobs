# Small source fixture for representative public-interface tests.
dat <- data.frame(
  patient_id = 1:4,
  time = c(2, 4, 6, 8),
  status = c(1L, 0L, 1L, 0L),
  treatment = factor(c("A", "B", "A", "B")),
  tstart = rep(0, 4),
  age = c(50, 60, 70, 55),
  sex = factor(c("M", "F", "F", "M")),
  L = c(0.1, 0.5, -0.2, 0.3)
)

# Replicate patients so each treatment category has at least ten patients.
integration_dat <- dat[rep(seq_len(nrow(dat)), each = 10L), , drop = FALSE]
integration_dat$patient_id <- seq_len(nrow(integration_dat))

# Helper function with default valid inputs
fit_msmobs <- function(
  formula = survival::Surv(time, status) ~ age + sex,
  data = integration_dat,
  ...
) {
  msmobs(
    formula = formula,
    data = data,
    id = patient_id,
    treatment = treatment,
    tstart = tstart,
    ...
  )
}

# Two-line data with both treatment categories represented at each line.
two_line_dat <- rbind(integration_dat, integration_dat)
two_line_dat$tstart[(nrow(integration_dat) + 1L):nrow(two_line_dat)] <- 1
two_line_dat$treatment[(nrow(integration_dat) + 1L):nrow(two_line_dat)] <-
  factor(
    ifelse(integration_dat$treatment == "A", "B", "A"),
    levels = levels(integration_dat$treatment)
  )

test_that("msmobs returns the expected object class", {
  expect_s3_class(fit_msmobs(), "msmobs")
})

test_that("quoted column names are accepted", {
  fit <- msmobs(
    survival::Surv(time, status) ~ age + sex,
    data = integration_dat,
    id = "patient_id",
    treatment = "treatment",
    tstart = "tstart",
    tv_conf = "L"
  )

  expect_s3_class(fit, "msmobs")
})

test_that("unquoted column names are accepted", {
  fit <- msmobs(
    survival::Surv(time, status) ~ age + sex,
    data = integration_dat,
    id = patient_id,
    treatment = treatment,
    tstart = tstart,
    tv_conf = L
  )

  expect_s3_class(fit, "msmobs")
})

test_that("time-varying confounder is optional", {
  expect_s3_class(fit_msmobs(), "msmobs")
  expect_s3_class(fit_msmobs(tv_conf = NULL), "msmobs")
  expect_s3_class(fit_msmobs(tv_conf = L), "msmobs")
})

test_that("multinomial treatments are accepted", {
  d <- integration_dat
  d$treatment <- factor(rep(c("A", "B", "C"), length.out = nrow(d)))

  expect_s3_class(fit_msmobs(data = d), "msmobs")
})

test_that("valid stabilizer methods are accepted", {
  for (method in c("unstabilized", "conditional", "marginal")) {
    expect_s3_class(
      fit_msmobs(stabilizer = method),
      "msmobs"
    )
  }
})

test_that("invalid stabilizer methods are rejected", {
  expect_error(fit_msmobs(stabilizer = "invalid"))
})

test_that("msmobs constructs the treatment-line dataset", {
  fit <- fit_msmobs(data = two_line_dat)

  expected <- prepare_treatment_data(
    data = two_line_dat,
    vars = list(
      id = "patient_id",
      treatment = "treatment",
      tstart = "tstart"
    ),
    response = survival::Surv(two_line_dat$time, two_line_dat$status)
  )

  expect_identical(fit$treatment_data, expected)
})

test_that("supported treatment history specifications are accepted", {
  for (history in c("full", "previous")) {
    expect_s3_class(
      fit_msmobs(treatment_history = history),
      "msmobs"
    )
  }
})

test_that("unsupported treatment history specifications are rejected", {
  expect_error(
    fit_msmobs(treatment_history = "invalid"),
    "'arg' should be one of"
  )
})

test_that("treatment data are independent of history specification", {
  fit_default <- fit_msmobs(data = two_line_dat)
  fit_full <- fit_msmobs(data = two_line_dat, treatment_history = "full")
  fit_previous <- fit_msmobs(
    data = two_line_dat,
    treatment_history = "previous"
  )

  expect_identical(fit_default$treatment_data, fit_full$treatment_data)
  expect_identical(fit_full$treatment_data, fit_previous$treatment_data)
})

test_that("input validation errors propagate through msmobs", {
  d <- integration_dat
  d$age <- NULL

  expect_error(
    fit_msmobs(data = d),
    "Required columns not found in `data`: age"
  )
})

test_that("missing treatment groups are rejected by msmobs", {
  d <- two_line_dat[
    !(two_line_dat$tstart > 0 &
      two_line_dat$treatment == "B"),
    ,
    drop = FALSE
  ]

  expect_error(
    fit_msmobs(data = d),
    "Line 2, treatment B"
  )
})

test_that("sparse treatment groups generate warnings in msmobs", {
  expect_warning(
    fit_msmobs(data = dat),
    "Fewer than 10 patients in the following treatment groups"
  )
})

test_that("adequately represented treatment data are accepted", {
  expect_no_warning(
    fit_msmobs(data = two_line_dat)
  )
})
