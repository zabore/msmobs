dat <- data.frame(
  patient_id = c(1, 2, 1, 1, 2),
  time = c(16.4, 8, 16.4, 16.4, 8),
  status = c(1L, 0L, 1L, 1L, 0L),
  treatment = factor(
    c("B", "C", "A", "B", "A"),
    levels = c("A", "B", "C")
  ),
  tstart = c(5.3, 0, 0, 11.7, 4.2),
  age = c(60, 50, 60, 60, 50),
  L = c(0.3, 0.5, 0.8, -0.2, 0.1)
)

vars <- list(
  id = "patient_id",
  treatment = "treatment",
  tstart = "tstart",
  tv_conf = "L",
  baseline = "age"
)

response <- survival::Surv(dat$time, dat$status)

test_that("original observations are retained and ordered", {
  result <- prepare_treatment_data(dat, vars, response)

  expect_equal(nrow(result), nrow(dat))

  expect_identical(
    result[names(dat)],
    dat[c(3, 1, 4, 2, 5), , drop = FALSE]
  )
})

test_that("treatment lines are numbered within patients", {
  result <- prepare_treatment_data(dat, vars, response)

  expect_identical(
    result$.line,
    c(1L, 2L, 3L, 1L, 2L)
  )
})

test_that("prior treatment is derived within patients", {
  result <- prepare_treatment_data(dat, vars, response)

  expect_identical(
    result$.prior_treatment,
    factor(
      c(NA, "A", "B", NA, "C"),
      levels = levels(dat$treatment)
    )
  )
})

test_that("patients may have only one treatment line", {
  d <- dat[dat$tstart == 0, , drop = FALSE]
  y <- survival::Surv(d$time, d$status)

  result <- prepare_treatment_data(d, vars, y)

  expect_identical(
    result$.line,
    c(1L, 1L)
  )

  expect_true(all(is.na(result$.prior_treatment)))
})

test_that("treatment interval end times are derived correctly", {
  result <- prepare_treatment_data(dat, vars, response)

  expect_equal(
    result$.tstop,
    c(5.3, 11.7, 16.4, 4.2, 8)
  )
})

test_that("events are assigned to the final treatment line", {
  result <- prepare_treatment_data(dat, vars, response)

  expect_identical(
    result$.event,
    c(0L, 0L, 1L, 0L, 0L)
  )
})

test_that("single treatment lines retain observed survival outcomes", {
  d <- dat[dat$tstart == 0, , drop = FALSE]
  y <- survival::Surv(d$time, d$status)

  result <- prepare_treatment_data(d, vars, y)

  expect_equal(
    result$.tstop,
    c(16.4, 8)
  )

  expect_identical(
    result$.event,
    c(1L, 0L)
  )
})

test_that("interval information uses the evaluated survival response", {
  y <- survival::Surv(
    dat$time * 2,
    dat$status == 0
  )

  result <- prepare_treatment_data(dat, vars, y)

  expect_equal(
    result$.tstop,
    c(5.3, 11.7, 32.8, 4.2, 16)
  )

  expect_identical(
    result$.event,
    c(0L, 0L, 0L, 0L, 1L)
  )
})

test_that("numbered treatment history columns are generated", {
  result <- prepare_treatment_data(dat, vars, response)

  expect_identical(
    names(result),
    c(
      names(dat),
      ".line",
      ".prior_treatment",
      ".tstop",
      ".event",
      ".prior_treatment1",
      ".prior_treatment2"
    )
  )
})

test_that("full prior treatment history is derived correctly", {
  result <- prepare_treatment_data(dat, vars, response)

  expect_identical(
    result$.prior_treatment1,
    factor(
      c(NA, "A", "A", NA, "C"),
      levels = levels(dat$treatment)
    )
  )

  expect_identical(
    result$.prior_treatment2,
    factor(
      c(NA, NA, "B", NA, NA),
      levels = levels(dat$treatment)
    )
  )
})

test_that("numbered history columns are omitted for single-line datasets", {
  d <- dat[dat$tstart == 0, , drop = FALSE]
  y <- survival::Surv(d$time, d$status)

  result <- prepare_treatment_data(d, vars, y)

  expect_identical(
    names(result),
    c(
      names(d),
      ".line",
      ".prior_treatment",
      ".tstop",
      ".event"
    )
  )
})

test_that("full treatment history supports mixed numbers of lines", {
  # Retain all lines for patient 1 and only the first for patient 2
  d <- dat[dat$patient_id == 1 | dat$tstart == 0, , drop = FALSE]
  y <- survival::Surv(d$time, d$status)

  result <- prepare_treatment_data(d, vars, y)

  expect_identical(
    result$.line,
    c(1L, 2L, 3L, 1L)
  )

  expect_identical(
    result$.prior_treatment,
    factor(
      c(NA, "A", "B", NA),
      levels = levels(d$treatment)
    )
  )

  expect_identical(
    result$.prior_treatment1,
    factor(
      c(NA, "A", "A", NA),
      levels = levels(d$treatment)
    )
  )

  expect_identical(
    result$.prior_treatment2,
    factor(
      c(NA, NA, "B", NA),
      levels = levels(d$treatment)
    )
  )
})
