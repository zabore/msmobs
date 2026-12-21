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
validate_input_fixture <- function(
  formula = survival::Surv(time, status) ~ age + sex,
  data = dat,
  tv_conf = NULL,
  period_width = 1,
  trunc_pct = 0.99
) {
  validate_inputs(
    formula = formula,
    data = data,
    vars = list(
      id = "patient_id",
      treatment = "treatment",
      tstart = "tstart",
      tv_conf = tv_conf
    ),
    period_width = period_width,
    trunc_pct = trunc_pct
  )
}

test_that("trunc_pct must be a valid percentile", {
  for (value in list(-0.1, 1.1, NA, "0.99", c(0.9, 0.99), NULL)) {
    expect_error(
      validate_input_fixture(trunc_pct = value),
      "`trunc_pct` must be a percentile"
    )
  }
})

test_that("trunc_pct accepts valid boundary values", {
  expect_type(validate_input_fixture(trunc_pct = 0), "list")
  expect_type(validate_input_fixture(trunc_pct = 1), "list")
})

test_that("period_width must be a positive finite number", {
  for (value in list(0, -1, Inf, NA, "1", c(1, 2), NULL)) {
    expect_error(
      validate_input_fixture(period_width = value),
      "`period_width` must be a positive finite number"
    )
  }
})

test_that("fractional period widths are accepted", {
  expect_type(
    validate_input_fixture(period_width = 0.25),
    "list"
  )
})

test_that("formula must be a two-sided formula", {
  expect_error(
    validate_input_fixture(formula = ~age),
    "`formula` must be a two-sided formula"
  )

  expect_error(
    validate_input_fixture(formula = "time ~ age"),
    "`formula` must be a two-sided formula"
  )
})

test_that("data must be a data frame", {
  expect_error(
    validate_input_fixture(data = as.matrix(dat)),
    "`data` must be a data frame"
  )
})

test_that("at least one baseline covariate is required", {
  expect_error(
    validate_input_fixture(
      formula = survival::Surv(time, status) ~ 1
    ),
    "At least one baseline covariate"
  )
})

test_that("a single baseline covariate is accepted", {
  expect_type(
    validate_input_fixture(
      formula = survival::Surv(time, status) ~ age
    ),
    "list"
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
      validate_input_fixture(data = d),
      paste0("Required columns not found in `data`: ", column)
    )
  }
})

test_that("specified time-varying confounder must exist", {
  expect_error(
    validate_input_fixture(tv_conf = "nonexistent"),
    "Required columns not found in `data`: nonexistent"
  )
})

test_that("formula response must be a Surv object", {
  expect_error(
    validate_input_fixture(formula = time ~ age),
    "The left-hand side of `formula` must be a Surv object"
  )
})

test_that("left-censored survival outcomes are rejected", {
  expect_error(
    validate_input_fixture(
      formula = survival::Surv(time, status, type = "left") ~ age
    ),
    "Only right-censored survival outcomes are supported"
  )
})

test_that("counting-process survival outcomes are rejected", {
  d <- dat
  d$start <- 0

  expect_error(
    validate_input_fixture(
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
    validate_input_fixture(data = d),
    "The treatment column must be a factor"
  )
})

test_that("treatment must have at least two levels", {
  d <- dat
  d$treatment <- factor(rep("A", nrow(d)))

  expect_error(
    validate_input_fixture(data = d),
    "The treatment factor must have at least two levels"
  )
})

test_that("treatment start times must be nonnegative finite numbers", {
  for (value in c(-1, Inf, -Inf)) {
    d <- dat
    d$tstart[1] <- value

    expect_error(
      validate_input_fixture(data = d),
      "The treatment start time column must contain nonnegative finite numbers"
    )
  }
})

test_that("fractional treatment start times are accepted", {
  d <- rbind(dat, dat[1, ])
  d$tstart[nrow(d)] <- 0.5

  expect_type(validate_input_fixture(data = d), "list")
})

test_that("consecutive treatment lines may have the same treatment", {
  d <- rbind(dat, dat[1, ])
  d$tstart[nrow(d)] <- 1

  expect_type(validate_input_fixture(data = d), "list")
})

test_that("time-varying confounder must be numeric", {
  d <- dat
  d$L <- factor(d$L)

  expect_error(
    validate_input_fixture(data = d, tv_conf = "L"),
    "The time-varying confounder column must be numeric"
  )
})

test_that("each patient must have an initial treatment start time of zero", {
  d <- dat
  d$tstart[1] <- 1

  expect_error(
    validate_input_fixture(data = d),
    "The first treatment line must start at time zero for each patient"
  )
})

test_that("treatment start time validation is independent of row order", {
  d <- rbind(dat[1, ], dat)
  d$tstart[1] <- 0.5

  expect_type(
    validate_input_fixture(data = d),
    "list"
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
      validate_input_fixture(data = d),
      "Input data contain reserved column names"
    )
  }
})

test_that("non-reserved dot-prefixed column names are allowed", {
  d <- dat
  d$.other <- 0

  expect_type(
    validate_input_fixture(data = d),
    "list"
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
      validate_input_fixture(data = d, tv_conf = "L"),
      "Required columns contain missing values"
    )
  }
})

test_that("unused columns may contain missing values", {
  d <- dat
  d$L <- NA_real_

  expect_type(
    validate_input_fixture(data = d),
    "list"
  )
})

test_that("evaluated survival response must not contain missing values", {
  expect_error(
    validate_input_fixture(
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
      validate_input_fixture(data = d),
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

  expect_type(
    validate_input_fixture(data = d, tv_conf = "L"),
    "list"
  )
})

test_that("treatment start times must be unique within patients", {
  d <- rbind(dat, dat[1, ])

  expect_error(
    validate_input_fixture(data = d),
    "Treatment start times must be unique within each patient"
  )
})

test_that("distinct treatment start times within patients are allowed", {
  d <- rbind(dat, dat[1, ])
  d$tstart[nrow(d)] <- 1

  expect_type(
    validate_input_fixture(data = d),
    "list"
  )
})

test_that("survival times must be positive finite numbers", {
  for (value in c(0, -1, Inf, -Inf)) {
    d <- dat
    d$time[1] <- value

    expect_error(
      validate_input_fixture(data = d),
      "Survival times must be positive finite numbers"
    )
  }
})

test_that("treatment start times must precede observed survival time", {
  for (value in c(2, 3)) {
    d <- rbind(dat, dat[1, ])
    d$tstart[nrow(d)] <- value

    expect_error(
      validate_input_fixture(data = d),
      "Treatment start times must precede the observed survival time"
    )
  }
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
      validate_input_fixture(data = d),
      "Input data contain reserved column names"
    )
  }
})

test_that("similar nonreserved column names are permitted", {
  d <- dat

  d$.prior_treatment_other <- "A"
  d$.prior_treatment1_other <- "B"

  expect_type(
    validate_input_fixture(data = d),
    "list"
  )
})
