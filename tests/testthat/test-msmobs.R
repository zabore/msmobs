# Example dataset for testing input validation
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

# Helper function with default valid inputs
fit_msmobs <- function(
  formula = survival::Surv(time, status) ~ age + sex,
  data = dat,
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

test_that("msmobs returns the expected object class", {
  expect_s3_class(fit_msmobs(), "msmobs")
})

test_that("quoted column names are accepted", {
  fit <- msmobs(
    survival::Surv(time, status) ~ age + sex,
    data = dat,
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
    data = dat,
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
  d <- dat
  d$treatment <- factor(c("A", "B", "C", "A"))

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

test_that("trunc_pct must be a valid percentile", {
  for (value in list(-0.1, 1.1, NA, "0.99", c(0.9, 0.99), NULL)) {
    expect_error(
      fit_msmobs(trunc_pct = value),
      "`trunc_pct` must be a percentile"
    )
  }
})

test_that("trunc_pct accepts valid boundary values", {
  expect_s3_class(fit_msmobs(trunc_pct = 0), "msmobs")
  expect_s3_class(fit_msmobs(trunc_pct = 1), "msmobs")
})

test_that("period_width must be a positive finite number", {
  for (value in list(0, -1, Inf, NA, "1", c(1, 2), NULL)) {
    expect_error(
      fit_msmobs(period_width = value),
      "`period_width` must be a positive finite number"
    )
  }
})

test_that("fractional period widths are accepted", {
  expect_s3_class(
    fit_msmobs(period_width = 0.25),
    "msmobs"
  )
})

test_that("formula must be a two-sided formula", {
  expect_error(
    fit_msmobs(formula = ~age),
    "`formula` must be a two-sided formula"
  )

  expect_error(
    fit_msmobs(formula = "time ~ age"),
    "`formula` must be a two-sided formula"
  )
})

test_that("data must be a data frame", {
  expect_error(
    fit_msmobs(data = as.matrix(dat)),
    "`data` must be a data frame"
  )
})

test_that("at least one baseline covariate is required", {
  expect_error(
    fit_msmobs(
      formula = survival::Surv(time, status) ~ 1
    ),
    "At least one baseline covariate"
  )
})

test_that("a single baseline covariate is accepted", {
  expect_s3_class(
    fit_msmobs(
      formula = survival::Surv(time, status) ~ age
    ),
    "msmobs"
  )
})

test_that("all required columns must exist", {
  required_cols <- c(
    "patient_id",
    "treatment",
    "tstart",
    "time",
    "status",
    "age",
    "sex"
  )

  for (column in required_cols) {
    d <- dat
    d[[column]] <- NULL

    expect_error(
      fit_msmobs(data = d),
      paste0("Required columns not found in `data`: ", column)
    )
  }
})

test_that("specified time-varying confounder must exist", {
  expect_error(
    fit_msmobs(tv_conf = nonexistent),
    "Required columns not found in `data`: nonexistent"
  )
})

test_that("formula response must be a Surv object", {
  expect_error(
    fit_msmobs(formula = time ~ age),
    "The left-hand side of `formula` must be a Surv object"
  )
})

test_that("left-censored survival outcomes are rejected", {
  expect_error(
    fit_msmobs(
      formula = survival::Surv(time, status, type = "left") ~ age
    ),
    "Only right-censored survival outcomes are supported"
  )
})

test_that("counting-process survival outcomes are rejected", {
  d <- dat
  d$start <- 0

  expect_error(
    fit_msmobs(
      formula = survival::Surv(start, time, status) ~ age,
      data = d
    ),
    "Only right-censored survival outcomes are supported"
  )
})

test_that("treatment must be a factor", {
  d <- dat
  d$treatment <- as.character(d$treatment)

  expect_error(
    fit_msmobs(data = d),
    "The treatment column must be a factor"
  )
})

test_that("treatment must have at least two levels", {
  d <- dat
  d$treatment <- factor(rep("A", nrow(d)))

  expect_error(
    fit_msmobs(data = d),
    "The treatment factor must have at least two levels"
  )
})

test_that("treatment start times must be nonnegative finite numbers", {
  for (value in c(-1, Inf, -Inf)) {
    d <- dat
    d$tstart[1] <- value

    expect_error(
      fit_msmobs(data = d),
      "The treatment start time column must contain nonnegative finite numbers"
    )
  }
})

test_that("fractional treatment start times are accepted", {
  d <- rbind(dat, dat[1, ])
  d$tstart[nrow(d)] <- 0.5

  expect_s3_class(fit_msmobs(data = d), "msmobs")
})

test_that("consecutive treatment lines may have the same treatment", {
  d <- rbind(dat, dat[1, ])
  d$tstart[nrow(d)] <- 1

  expect_s3_class(fit_msmobs(data = d), "msmobs")
})

test_that("time-varying confounder must be numeric", {
  d <- dat
  d$L <- factor(d$L)

  expect_error(
    fit_msmobs(data = d, tv_conf = L),
    "The time-varying confounder column must be numeric"
  )
})

test_that("each patient must have an initial treatment start time of zero", {
  d <- dat
  d$tstart[1] <- 1

  expect_error(
    fit_msmobs(data = d),
    "The first treatment line must start at time zero for each patient"
  )
})

test_that("treatment start time validation is independent of row order", {
  d <- rbind(dat[1, ], dat)
  d$tstart[1] <- 0.5

  expect_s3_class(
    fit_msmobs(data = d),
    "msmobs"
  )
})

test_that("reserved column names are not allowed", {
  reserved_cols <- c(
    ".line",
    ".prior_treatment",
    ".tstop",
    ".event"
  )

  for (col in reserved_cols) {
    d <- dat
    d[[col]] <- 0

    expect_error(
      fit_msmobs(data = d),
      "Input data contain reserved column names"
    )
  }
})

test_that("non-reserved dot-prefixed column names are allowed", {
  d <- dat
  d$.other <- 0

  expect_s3_class(
    fit_msmobs(data = d),
    "msmobs"
  )
})

test_that("required columns must not contain missing values", {
  required_cols <- c(
    "patient_id",
    "treatment",
    "tstart",
    "time",
    "status",
    "age",
    "sex",
    "L"
  )

  for (col in required_cols) {
    d <- dat
    d[[col]][1] <- NA

    expect_error(
      fit_msmobs(data = d, tv_conf = L),
      "Required columns contain missing values"
    )
  }
})

test_that("unused columns may contain missing values", {
  d <- dat
  d$L <- NA_real_

  expect_s3_class(
    fit_msmobs(data = d),
    "msmobs"
  )
})

test_that("evaluated survival response must not contain missing values", {
  expect_error(
    fit_msmobs(
      formula = survival::Surv(
        ifelse(time > 2, time, NA_real_),
        status
      ) ~ age + sex
    ),
    "The survival response must not contain missing values"
  )
})

test_that("patient-level variables must be constant within patients", {
  for (col in c("age", "sex", "time", "status")) {
    d <- rbind(dat, dat[1, ])
    i <- nrow(d)

    d$tstart[i] <- 1
    d[[col]][i] <- dat[[col]][2]

    expect_error(
      fit_msmobs(data = d),
      "Patient-level variables must be constant within patients"
    )
  }
})

test_that("treatment and time-varying confounders may vary within patients", {
  d <- rbind(dat, dat[1, ])
  i <- nrow(d)

  d$tstart[i] <- 1
  d$treatment[i] <- dat$treatment[2]
  d$L[i] <- dat$L[2]

  expect_s3_class(
    fit_msmobs(data = d, tv_conf = L),
    "msmobs"
  )
})

test_that("treatment start times must be unique within patients", {
  d <- rbind(dat, dat[1, ])

  expect_error(
    fit_msmobs(data = d),
    "Treatment start times must be unique within each patient"
  )
})

test_that("distinct treatment start times within patients are allowed", {
  d <- rbind(dat, dat[1, ])
  d$tstart[nrow(d)] <- 1

  expect_s3_class(
    fit_msmobs(data = d),
    "msmobs"
  )
})

test_that("survival times must be positive finite numbers", {
  for (value in c(0, -1, Inf, -Inf)) {
    d <- dat
    d$time[1] <- value

    expect_error(
      fit_msmobs(data = d),
      "Survival times must be positive finite numbers"
    )
  }
})

test_that("treatment start times must precede observed survival time", {
  for (value in c(2, 3)) {
    d <- rbind(dat, dat[1, ])
    d$tstart[nrow(d)] <- value

    expect_error(
      fit_msmobs(data = d),
      "Treatment start times must precede the observed survival time"
    )
  }
})

test_that("msmobs constructs the treatment-line dataset", {
  d <- rbind(dat, dat[1, ])
  d$tstart[nrow(d)] <- 1
  d$treatment[nrow(d)] <- dat$treatment[2]

  fit <- fit_msmobs(data = d)

  result <- fit$treatment_data

  expect_equal(nrow(result), nrow(d))

  expect_identical(
    names(result),
    c(
      names(d),
      ".line",
      ".prior_treatment",
      ".tstop",
      ".event",
      ".prior_treatment1"
    )
  )

  expect_identical(
    result$.line,
    c(1L, 2L, 1L, 1L, 1L)
  )

  expect_identical(
    result$.prior_treatment,
    factor(
      c(NA, "A", NA, NA, NA),
      levels = levels(d$treatment)
    )
  )

  expect_equal(
    result$.tstop,
    c(1, 2, 4, 6, 8)
  )

  expect_identical(
    result$.event,
    c(0L, 1L, 0L, 1L, 0L)
  )
})

test_that("numbered treatment history column names are reserved", {
  for (nm in c(
    ".prior_treatment1",
    ".prior_treatment2",
    ".prior_treatment100"
  )) {
    d <- dat
    d[[nm]] <- NA_character_

    expect_error(
      fit_msmobs(data = d),
      "Input data contain reserved column names"
    )
  }
})

test_that("similar nonreserved column names are permitted", {
  d <- dat

  d$.prior_treatment_other <- "A"
  d$.prior_treatment1_other <- "B"

  expect_s3_class(
    fit_msmobs(data = d),
    "msmobs"
  )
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
  d <- rbind(dat, dat[1, ])
  d$tstart[nrow(d)] <- 1
  d$treatment[nrow(d)] <- dat$treatment[2]

  fit_default <- fit_msmobs(data = d)

  fit_full <- fit_msmobs(
    data = d,
    treatment_history = "full"
  )

  fit_previous <- fit_msmobs(
    data = d,
    treatment_history = "previous"
  )

  expect_identical(
    fit_default$treatment_data,
    fit_full$treatment_data
  )

  expect_identical(
    fit_full$treatment_data,
    fit_previous$treatment_data
  )
})
