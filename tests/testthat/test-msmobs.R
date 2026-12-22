# Source fixture for public-interface integration tests.
dat <- msm_example

# Helper function with default valid inputs.
fit_msmobs <- function(
  formula = survival::Surv(time, status) ~ age + comorbidity,
  data = dat,
  ...
) {
  msmobs(
    formula = formula,
    data = data,
    id = id,
    treatment = treatment,
    tstart = tstart,
    ...
  )
}

test_that("msmobs returns the expected object class", {
  expect_s3_class(fit_msmobs(), "msmobs")
})

test_that("quoted column names are accepted", {
  fit <- msmobs(
    survival::Surv(time, status) ~ age + comorbidity,
    data = dat,
    id = "id",
    treatment = "treatment",
    tstart = "tstart",
    tv_conf = "L"
  )

  expect_s3_class(fit, "msmobs")
})

test_that("unquoted column names are accepted", {
  fit <- msmobs(
    survival::Surv(time, status) ~ age + comorbidity,
    data = dat,
    id = id,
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

test_that("binary treatments are accepted", {
  d <- dat

  d$treatment <- factor(
    ifelse(d$treatment == "A", "A", "B"),
    levels = c("A", "B")
  )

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
  fit <- fit_msmobs()

  expected <- prepare_treatment_data(
    data = dat,
    vars = list(
      id = "id",
      treatment = "treatment",
      tstart = "tstart"
    ),
    response = survival::Surv(dat$time, dat$status)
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
  fit_default <- fit_msmobs()
  fit_full <- fit_msmobs(treatment_history = "full")
  fit_previous <- fit_msmobs(treatment_history = "previous")

  expect_identical(
    fit_default$treatment_data,
    fit_full$treatment_data
  )

  expect_identical(
    fit_full$treatment_data,
    fit_previous$treatment_data
  )
})

test_that("input validation errors propagate through msmobs", {
  d <- dat
  d$age <- NULL

  expect_error(
    fit_msmobs(data = d),
    "Required columns not found in `data`: age"
  )
})

test_that("missing treatment groups are rejected by msmobs", {
  prepared <- prepare_treatment_data(
    data = dat,
    vars = list(
      id = "id",
      treatment = "treatment",
      tstart = "tstart"
    ),
    response = survival::Surv(dat$time, dat$status)
  )

  # Retain the initial treatment line for all patients
  # and the second treatment line for patients receiving A or C.
  d <- prepared[
    prepared$.line == 1L |
      (prepared$.line == 2L & prepared$treatment != "B"),
    names(dat),
    drop = FALSE
  ]

  expect_error(
    fit_msmobs(data = d),
    "Line 2, treatment B"
  )
})

test_that("sparse treatment groups generate warnings in msmobs", {
  # Retain only initial treatment assignments.
  d <- dat[dat$tstart == 0, , drop = FALSE]

  # Retain nine patients receiving treatment A.
  rows_a <- which(d$treatment == "A")
  d <- d[-rows_a[-seq_len(9L)], , drop = FALSE]

  expect_warning(
    fit_msmobs(data = d),
    "Fewer than 10 patients in the following treatment groups"
  )
})

test_that("adequately represented treatment data are accepted", {
  expect_no_warning(fit_msmobs())
})

test_that("msmobs estimates denominator probabilities correctly", {
  fit <- fit_msmobs(tv_conf = L)

  vars <- list(
    treatment = "treatment",
    baseline = c("age", "comorbidity"),
    tv_conf = "L"
  )

  expected_models <- fit_denominator_models(
    data = fit$treatment_data,
    vars = vars,
    treatment_history = "full"
  )

  expected_denominator <- extract_observed_probabilities(
    probabilities = expected_models$probabilities,
    treatment = fit$treatment_data$treatment
  )

  expect_equal(
    fit$denominator_models$probabilities,
    expected_models$probabilities
  )

  expect_equal(
    fit$denominator_models$ppd,
    expected_models$ppd
  )

  expect_equal(
    fit$denominator_models$convergence,
    expected_models$convergence
  )

  expect_equal(
    fit$denominator,
    expected_denominator
  )
})

test_that("treatment history specification affects denominator models", {
  fit_full <- fit_msmobs(
    tv_conf = L,
    treatment_history = "full"
  )

  fit_previous <- fit_msmobs(
    tv_conf = L,
    treatment_history = "previous"
  )

  expect_equal(
    fit_full$denominator_models$ppd$df,
    rep(c(4L, 6L, 8L), each = 3L)
  )

  expect_equal(
    fit_previous$denominator_models$ppd$df,
    rep(c(4L, 6L, 6L), each = 3L)
  )
})

test_that("time-varying confounder specification affects denominator models", {
  fit_tv <- fit_msmobs(tv_conf = L)
  fit_no_tv <- fit_msmobs()

  expect_equal(
    fit_tv$denominator_models$ppd$df,
    rep(c(4L, 6L, 8L), each = 3L)
  )

  expect_equal(
    fit_no_tv$denominator_models$ppd$df,
    rep(c(3L, 5L, 7L), each = 3L)
  )
})
