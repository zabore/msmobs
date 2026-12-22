dat <- subset(msm_example, tstart == 0)

test_that("PPD is correctly calculated for multinomial treatments", {
  model <- nnet::multinom(
    treatment ~ age + comorbidity + L,
    data = dat,
    trace = FALSE,
    model = TRUE
  )

  expected <- data.frame(
    treatment = c("A", "B", "C"),
    n = c(196L, 165L, 139L),
    df = rep(4L, 3),
    ppd = c(49, 41.25, 34.75)
  )

  expect_equal(calculate_ppd(model), expected)
})

test_that("PPD is correctly calculated for binary treatments", {
  d <- droplevels(
    subset(dat, treatment %in% c("A", "B"))
  )

  model <- nnet::multinom(
    treatment ~ age + comorbidity + L,
    data = d,
    trace = FALSE,
    model = TRUE
  )

  expected <- data.frame(
    treatment = c("A", "B"),
    n = c(196L, 165L),
    df = rep(4L, 2),
    ppd = c(49, 41.25)
  )

  expect_equal(calculate_ppd(model), expected)
})

test_that("PPD uses the actual analytical sample", {
  d <- dat

  rows_a <- which(d$treatment == "A")[1:5]
  rows_b <- which(d$treatment == "B")[1:3]

  d$age[rows_a] <- NA
  d$L[rows_b] <- NA

  model <- nnet::multinom(
    treatment ~ age + comorbidity + L,
    data = d,
    trace = FALSE,
    model = TRUE,
    na.action = stats::na.omit
  )

  expected <- data.frame(
    treatment = c("A", "B", "C"),
    n = c(191L, 162L, 139L),
    df = rep(4L, 3),
    ppd = c(47.75, 40.50, 34.75)
  )

  expect_equal(calculate_ppd(model), expected)
})

test_that("PPD respects treatment factor ordering", {
  d <- dat
  d$treatment <- stats::relevel(d$treatment, ref = "C")

  model <- nnet::multinom(
    treatment ~ age + comorbidity + L,
    data = d,
    trace = FALSE,
    model = TRUE
  )

  expected <- data.frame(
    treatment = c("C", "A", "B"),
    n = c(139L, 196L, 165L),
    df = rep(4L, 3),
    ppd = c(34.75, 49, 41.25)
  )

  expect_equal(calculate_ppd(model), expected)
})

test_that("PPD counts design matrix columns rather than formula terms", {
  d <- dat
  d$group <- factor(rep(1:3, length.out = nrow(d)))

  model <- nnet::multinom(
    treatment ~ age + group,
    data = d,
    trace = FALSE,
    model = TRUE
  )

  expected <- data.frame(
    treatment = c("A", "B", "C"),
    n = c(196L, 165L, 139L),
    df = rep(4L, 3),
    ppd = c(49, 41.25, 34.75)
  )

  expect_equal(calculate_ppd(model), expected)
})

test_that("PPD accommodates different design matrix dimensions", {
  model <- nnet::multinom(
    treatment ~ age,
    data = dat,
    trace = FALSE,
    model = TRUE
  )

  expected <- data.frame(
    treatment = c("A", "B", "C"),
    n = c(196L, 165L, 139L),
    df = rep(2L, 3),
    ppd = c(98, 82.5, 69.5)
  )

  expect_equal(calculate_ppd(model), expected)
})
