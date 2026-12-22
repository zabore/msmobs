dat <- subset(msm_example, tstart == 0)

dat_binary <- droplevels(
  subset(dat, treatment %in% c("A", "B"))
)

model <- nnet::multinom(
  treatment ~ age + comorbidity + L,
  data = dat,
  trace = FALSE
)

model_binary <- nnet::multinom(
  treatment ~ age + comorbidity + L,
  data = dat_binary,
  trace = FALSE
)

test_that("multinomial predictions return a probability matrix", {
  p <- predict_treatment_probabilities(model, dat)

  expect_true(is.matrix(p))
  expect_true(is.numeric(p))
  expect_identical(dim(p), c(nrow(dat), 3L))
  expect_identical(colnames(p), c("A", "B", "C"))
  expect_equal(rowSums(p), rep(1, nrow(dat)), ignore_attr = TRUE)
  expect_true(all(p >= 0 & p <= 1))
})

test_that("multinomial probabilities agree with native predictions", {
  p <- predict_treatment_probabilities(model, dat)

  expected <- stats::predict(
    model,
    newdata = dat,
    type = "probs"
  )

  expect_equal(p, expected)
})

test_that("binary predictions return a two-column probability matrix", {
  p <- predict_treatment_probabilities(model_binary, dat_binary)

  expect_true(is.matrix(p))
  expect_true(is.numeric(p))
  expect_identical(dim(p), c(nrow(dat_binary), 2L))
  expect_identical(colnames(p), c("A", "B"))
  expect_equal(rowSums(p), rep(1, nrow(dat_binary)), ignore_attr = TRUE)
  expect_true(all(p >= 0 & p <= 1))
})

test_that("binary probabilities are assigned to the correct categories", {
  p <- predict_treatment_probabilities(model_binary, dat_binary)

  expected <- stats::predict(
    model_binary,
    newdata = dat_binary,
    type = "probs"
  )

  expect_equal(p[, "B"], expected)
  expect_equal(p[, "A"], 1 - expected)
})

test_that("single multinomial predictions retain matrix dimensions", {
  p <- predict_treatment_probabilities(
    model,
    dat[1L, , drop = FALSE]
  )

  expected <- predict_treatment_probabilities(model, dat)

  expect_identical(dim(p), c(1L, 3L))
  expect_identical(colnames(p), c("A", "B", "C"))
  expect_equal(as.numeric(p), as.numeric(expected[1L, ]))
})

test_that("single binary predictions retain matrix dimensions", {
  p <- predict_treatment_probabilities(
    model_binary,
    dat_binary[1L, , drop = FALSE]
  )

  expected <- predict_treatment_probabilities(
    model_binary,
    dat_binary
  )

  expect_identical(dim(p), c(1L, 2L))
  expect_identical(colnames(p), c("A", "B"))
  expect_equal(as.numeric(p), as.numeric(expected[1L, ]))
})

test_that("probability columns respect treatment factor ordering", {
  d <- dat
  d$treatment <- stats::relevel(d$treatment, ref = "C")

  m <- nnet::multinom(
    treatment ~ age + comorbidity + L,
    data = d,
    trace = FALSE
  )

  p <- predict_treatment_probabilities(m, d)

  expect_identical(colnames(p), c("C", "A", "B"))

  expect_equal(
    p,
    stats::predict(m, newdata = d, type = "probs")
  )
})

test_that("probability rows follow prediction data ordering", {
  rows <- c(10L, 3L, 7L, 1L)

  p <- predict_treatment_probabilities(
    model,
    dat[rows, , drop = FALSE]
  )

  expected <- predict_treatment_probabilities(model, dat)

  expect_equal(p, expected[rows, , drop = FALSE])
})
